(* x ** n for an integer n, 1 <= |n| <= 64, x a normal double: binary
   exponentiation on 128-bit significands (each product's top 128 bits,
   built a 32-bit column at a time with one 32x32 multiplier), a 128-bit
   division for a negative n, then one rounding to nearest even. The
   error before rounding is around 2^-120 of the value: the result is the
   correctly rounded one except within that of a halfway point, as glibc's
   pow (within 0.52 units in the last place) is.

   [start] with [x] and [n]; [done_] for a cycle with [ok] and [result].
   Not ok (the host's): a result outside the normal range. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a
    ; x : 'a [@bits 64]
    ; n : 'a [@bits 8] (* signed *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { done_ : 'a
    ; ok : 'a
    ; result : 'a [@bits 64]
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Idle
    | Next_bit
    | Multiply
    | Normalise
    | Invert
    | Invert_normalise
    | Round
  [@@deriving compare, enumerate, sexp_of]
end

(* The products' schedule: for each column k (0 to 6) the pairs of limbs
   (i, j), i + j = k, then a shift of 32 bits out of the column sum. *)
let schedule =
  List.concat_map (List.init 7 ~f:Fn.id) ~f:(fun k ->
    List.filter_map (List.init 4 ~f:Fn.id) ~f:(fun i ->
      let j = k - i in
      if j >= 0 && j < 4 then Some (`Product (i, j)) else None)
    @ [ `Shift k ])
;;

let create (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let sm = State_machine.create (module State) spec in
  let reg w = Variable.reg spec ~width:w in
  (* The accumulated power: significand (bit 127 the integer bit) and
     unbiased exponent. *)
  let acc = reg 128 in
  let e = reg 16 in
  let sign = reg 1 in
  let x_m = reg 128 in
  let x_e = reg 16 in
  let n = reg 7 (* |n| *) in
  let negative = reg 1 in
  let bit = reg 3 (* the bit of |n| next *) in
  let squaring = reg 1 (* this product: acc * acc, else acc * x *) in
  let step = reg 5 in
  let column = reg 96 in
  let limbs = Array.init 5 ~f:(fun _ -> reg 32) (* the product's limbs 3 to 7 *) in
  let rem = reg 129 in
  let count = reg 8 in
  let quotient = reg 130 in
  let result = reg 64 in
  let done_ = reg 1 in
  let ok = reg 1 in
  let finish ok' r = [ ok <--. ok'; result <-- r; done_ <--. 1; sm.set_next Idle ] in
  let limb v k = v.:[(32 * k) + 31, 32 * k] in
  let other = mux2 squaring.value acc.value x_m.value in
  let schedule_rom f =
    mux step.value (List.map schedule ~f |> fun l -> l @ List.init (32 - List.length l) ~f:(fun _ -> List.hd_exn l))
  in
  let s_i =
    schedule_rom (function `Product (i, _) -> of_int ~width:2 i | `Shift _ -> zero 2)
  in
  let s_j =
    schedule_rom (function `Product (_, j) -> of_int ~width:2 j | `Shift _ -> zero 2)
  in
  let s_shift = schedule_rom (function `Shift _ -> vdd | `Product _ -> gnd) in
  let s_column =
    schedule_rom (function `Shift k -> of_int ~width:3 k | `Product (i, j) -> of_int ~width:3 (i + j))
  in
  let a_limb = mux s_i (List.init 4 ~f:(limb acc.value)) in
  let b_limb = mux s_j (List.init 4 ~f:(limb other)) in
  let product = a_limb *: b_limb in
  let last_step = List.length schedule - 1 in
  (* Is bit [b] of |n| set; the highest set bit. *)
  let n_bit b = mux b (List.init 8 ~f:(fun k -> if k < 7 then n.value.:(k) else gnd)) in
  compile
    [ done_ <--. 0
    ; sm.switch
        [ ( Idle
          , let ex = i.x.:[62, 52] in
            let magnitude = mux2 (msb i.n) (zero 8 -: i.n) i.n in
            let top =
              List.fold (List.init 7 ~f:Fn.id) ~init:(zero 3) ~f:(fun acc_ k ->
                mux2 magnitude.:(k) (of_int ~width:3 k) acc_)
            in
            [ when_
                i.start
                [ acc <-- (vdd @: i.x.:[51, 0] @: zero 75)
                ; x_m <-- (vdd @: i.x.:[51, 0] @: zero 75)
                ; e <-- uresize ex 16 -:. 1023
                ; x_e <-- uresize ex 16 -:. 1023
                ; (* negative to an odd power *)
                  sign <-- (msb i.x &: lsb i.n)
                ; n <-- sel_bottom magnitude 7
                ; negative <-- msb i.n
                ; bit <-- top
                ; if_
                    ((ex ==:. 0) |: (ex ==:. 2047) |: (magnitude ==:. 0) |: (magnitude >:. 64))
                    (finish 0 (zero 64))
                    [ sm.set_next Next_bit ]
                ]
            ] )
        ; ( Next_bit
          , (* Left to right: square, then multiply by x if the bit is set;
               the top bit is the initial acc = x. *)
            [ if_
                (bit.value ==:. 0)
                [ if_ negative.value [ sm.set_next Invert ] [ sm.set_next Round ] ]
                [ bit <-- bit.value -:. 1
                ; squaring <--. 1
                ; step <--. 0
                ; column <--. 0
                ; sm.set_next Multiply
                ]
            ] )
        ; ( Multiply
          , let sum = column.value +: uresize product 96 in
            [ if_
                s_shift
                [ (* limb k of the product: keep 3 to 7 *)
                  proc
                    (List.init 5 ~f:(fun m ->
                       when_ (s_column ==:. m + 3) [ limbs.(m) <-- sel_bottom column.value 32 ]))
                ; column <-- srl column.value 32
                ; when_
                    (step.value ==:. last_step)
                    [ (* the last column's carry is limb 7 *)
                      limbs.(4) <-- sel_bottom (srl column.value 32) 32
                    ; sm.set_next Normalise
                    ]
                ]
                [ column <-- sum ]
            ; step <-- step.value +:. 1
            ] )
        ; ( Normalise
          , (* The product in [1, 4) as 2^254 .. 2^256: its top 128 bits. *)
            let p = concat_msb (List.rev (List.map (Array.to_list limbs) ~f:(fun r -> r.value))) in
            let ex = mux2 squaring.value (e.value +: e.value) (e.value +: x_e.value) in
            [ if_
                (msb p)
                [ acc <-- p.:[159, 32]; e <-- ex +:. 1 ]
                [ acc <-- p.:[158, 31]; e <-- ex ]
            ; if_
                (squaring.value &: n_bit bit.value)
                [ squaring <--. 0; step <--. 0; column <--. 0; sm.set_next Multiply ]
                [ sm.set_next Next_bit ]
            ] )
        ; ( Invert
          , (* 1 / acc: 2^127 / acc's significand, 130 quotient bits. *)
            [ rem <-- uresize (vdd @: zero 127) 129
            ; quotient <--. 0
            ; count <--. 130
            ; sm.set_next Invert_normalise
            ] )
        ; ( Invert_normalise
          , let fits = rem.value >=: uresize acc.value 129 in
            [ if_
                (count.value ==:. 0)
                [ (* quotient in (2^128, 2^129]: the top 128 bits *)
                  if_
                    quotient.value.:(129)
                    [ acc <-- quotient.value.:[129, 2]; e <-- zero 16 -: e.value ]
                    [ acc <-- quotient.value.:[128, 1]; e <-- zero 16 -: e.value -:. 1 ]
                ; sm.set_next Round
                ]
                [ rem <-- sll (mux2 fits (rem.value -: uresize acc.value 129) rem.value) 1
                ; quotient <-- (sll quotient.value 1 |: uresize fits 130)
                ; count <-- count.value -:. 1
                ]
            ] )
        ; ( Round
          , let m = acc.value in
            let guard = m.:(74) in
            let sticky = m.:[73, 0] <>:. 0 in
            let up = guard &: (sticky |: m.:(75)) in
            let r = uresize m.:[127, 75] 54 +: uresize up 54 in
            let carry = r.:(53) in
            let r = mux2 carry (srl r 1) r in
            let biased = e.value +:. 1023 +: uresize carry 16 in
            [ if_
                ((biased <+. 1) |: (biased >+. 2046))
                (finish 0 (zero 64))
                (finish 1 (sign.value @: sel_bottom biased 11 @: r.:[51, 0]))
            ] )
        ]
    ];
  { O.done_ = done_.value; ok = ok.value; result = result.value }
;;
