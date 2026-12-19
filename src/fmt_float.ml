(* printf's "%.Ng" (N significant digits, 1 to 18), "%.Pe" and "%.Pf" (P
   decimals) of a double, exactly as C's: the value scaled by a power of
   ten and rounded to an integer of N digits (ties to even, on the exact
   value: for %e N = P + 1, for %f the digits before the point and P), then
   laid out (%g as %e or %f would, trailing zeros removed). At most 18
   digits; a %f whose value rounds within the last place (too small for
   one digit) is the host's.

   x = M 2^E; x 10^q as the fraction (M 5^q << a) / (5^r << b), with q the
   digits wanted less the decimal exponent (an estimate, then corrected),
   r = -q when negative; the numerator up to 128 bits, the denominator 64.
   Values that need more (very large or very small exponents), subnormals,
   infinities and NaNs answer [ok] low: the host's.

   [start] with [x], [style] (Style) and [precision]; [done_] for a cycle
   with [ok], the
   string's [length] and its characters ([chars], the first in the low
   byte). *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a
    ; x : 'a [@bits 64]
    ; style : 'a [@bits 2]
    ; precision : 'a [@bits 5]
    }
  [@@deriving hardcaml]
end

module Style = struct
  let g = 0
  let f = 1
  let e = 2
end

module O = struct
  type 'a t =
    { done_ : 'a
    ; ok : 'a
    ; length : 'a [@bits 6]
    ; chars : 'a [@bits 256]
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Idle
    | Prec
    | Top
    | Bounds
    | Setup
    | Mul
    | Shift
    | Div
    | Check
    | Round
    | Digits
    | Strip
    | Emit
  [@@deriving compare, enumerate, sexp_of]
end

let max_precision = 18
let max_q = 27

let create (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let sm = State_machine.create (module State) spec in
  let reg w = Variable.reg spec ~width:w in
  let sign = reg 1 in
  let mant = reg 53 in
  let e = reg 14 (* E: x = mant 2^E *) in
  let p = reg 14 (* the decimal exponent *) in
  let prec = reg 5 (* significant digits *) in
  let style = reg 2 in
  let decimals = reg 5 (* %e and %f's precision *) in
  (* %f of a value with no digit before its last decimal place (or perhaps
     one: the decimal exponent is an estimate): a digit is worked out, and
     the place rounds up only if the value exceeds half of it. *)
  let tiny = reg 1 in
  let num = reg 128 in
  let den = reg 64 in
  let mshift = reg 128 in
  let factor = reg 64 in
  let rem = reg 66 in
  let quotient = reg 64 in
  let overflow = reg 1 in
  let count = reg 8 in
  let shift_left = reg 8 in
  let digits = reg (4 * max_precision) in
  let digit = reg 4 in
  let k = reg 5 in
  let sd = reg 5 (* significant digits after stripping zeros *) in
  (* The string, a byte register each (written by index: cheaper than
     shifting 256 bits). *)
  let chars = Array.init 32 ~f:(fun _ -> reg 8) in
  let length = reg 6 in
  let done_ = reg 1 in
  let ok = reg 1 in
  (* Emitting: the stage, and a counter within it. *)
  let stage = reg 4 in
  let j = reg 6 in
  let rom width values = fun index -> mux index (List.map values ~f:(fun v -> of_int64 ~width v)) in
  (* One lookup in each table, its index chosen by the state. *)
  let five_index = Variable.wire ~default:(zero 5) in
  let ten_index = Variable.wire ~default:(zero 5) in
  let five =
    rom 64 (List.init 32 ~f:(fun n -> if n <= max_q then Int64.pow 5L (Int64.of_int n) else 0L))
      five_index.value
  in
  let top = reg 64 in
  let bottom = reg 64 in
  let bits5 = rom 8 (List.init 32 ~f:(fun n ->
    if n <= max_q then Int64.of_int (64 - Int64.clz (Int64.pow 5L (Int64.of_int n))) else 64L))
  in
  let ten =
    rom 64 (List.init 32 ~f:(fun n -> if n <= 18 then Int64.pow 10L (Int64.of_int n) else Int64.max_value))
      ten_index.value
  in
  let finish_fail = [ ok <--. 0; done_ <--. 1; sm.set_next Idle ] in
  (* The digit at index [d] (0, the first), of [prec]. *)
  let digit_at d =
    mux
      (uresize (prec.value -:. 1 -: uresize d 5) 5)
      (List.init 32 ~f:(fun n ->
         if n < max_precision then digits.value.:[(4 * n) + 3, 4 * n] else zero 4))
  in
  let char c = of_int ~width:8 (Char.to_int c) in
  let ascii d = uresize d 8 +: char '0' in
  let push c =
    [ proc (Array.to_list (Array.mapi chars ~f:(fun n r -> when_ (length.value ==:. n) [ r <-- c ])))
    ; length <-- length.value +:. 1
    ]
  in
  compile
    [ done_ <--. 0
    ; sm.switch
        [ ( Idle
          , let ex = i.x.:[62, 52]
            and frac = i.x.:[51, 0] in
            let e2 = uresize ex 14 -:. 1023 in
            [ when_
                i.start
                [ proc (Array.to_list (Array.map chars ~f:(fun r -> r <--. 0)))
                ; length <--. 0
                ; sign <-- msb i.x
                ; style <-- i.style
                ; decimals <-- i.precision
                ; prec
                  <-- mux2
                        (i.style ==:. Style.e)
                        (i.precision +:. 1)
                        (mux2 (i.precision ==:. 0) (one 5) i.precision)
                ; tiny <--. 0
                ; if_
                    (ex ==:. 2047)
                    (* inf, -inf, nan, -nan (glibc's, the sign of a NaN
                       too) *)
                    (let neg = msb i.x in
                     let word = if_ (frac ==:. 0) in
                     let name a b c = [ chars.(0) <-- char a; chars.(1) <-- char b; chars.(2) <-- char c ] in
                     let neg_name a b c = [ chars.(0) <-- char '-'; chars.(1) <-- char a; chars.(2) <-- char b; chars.(3) <-- char c ] in
                     [ if_
                         neg
                         ([ length <--. 4 ] @ [ word (neg_name 'i' 'n' 'f') (neg_name 'n' 'a' 'n') ])
                         ([ length <--. 3 ] @ [ word (name 'i' 'n' 'f') (name 'n' 'a' 'n') ])
                     ; ok <--. 1
                     ; done_ <--. 1
                     ])
                  @@ elif
                    (((ex ==:. 0) &: (frac <>:. 0))
                     |: ((i.style ==:. Style.g) &: (i.precision >:. max_precision))
                     |: ((i.style ==:. Style.e) &: (i.precision >:. max_precision - 1))
                     (* within the 32 characters *)
                     |: ((i.style ==:. Style.f) &: (i.precision >:. 26)))
                    finish_fail
                  @@ elif
                       ((ex ==:. 0) &: (i.style <>:. Style.g))
                       (* Zero in %e or %f: zeros, laid out. *)
                       [ digits <--. 0
                       ; p <--. 0
                       ; prec <-- mux2 (i.style ==:. Style.e) (i.precision +:. 1) (one 5)
                       ; sm.set_next Strip
                       ]
                  @@ elif
                       (ex ==:. 0)
                       (* Zero: "0" or "-0". *)
                       [ chars.(0) <-- mux2 (msb i.x) (char '-') (char '0')
                       ; chars.(1) <-- mux2 (msb i.x) (char '0') (zero 8)
                       ; length <-- mux2 (msb i.x) (of_int ~width:6 2) (of_int ~width:6 1)
                       ; ok <--. 1
                       ; done_ <--. 1
                       ]
                       [ mant <-- (vdd @: frac)
                       ; e <-- uresize ex 14 -:. 1075
                       ; (* floor(e2 log10 2), within one. *)
                         p <-- sel_bottom (sra (sresize e2 20 *+ of_int ~width:12 1233) 12) 14
                       ; sm.set_next Prec
                       ]
                ]
            ] )
        ; ( Prec
          , (* %f: as many digits as before the point, and the decimals. *)
            let digits_f = p.value +:. 1 +: uresize decimals.value 14 in
            [ if_
                (style.value ==:. Style.f)
                [ if_ (digits_f >+. max_precision) finish_fail
                  @@ elif (digits_f >=+. 1) [ prec <-- sel_bottom digits_f 5; tiny <--. 0; sm.set_next Top ]
                  @@ elif (digits_f >=+. -1) [ prec <--. 1; tiny <--. 1; sm.set_next Top ]
                       (* Below half the last place whatever the estimate. *)
                       [ digits <--. 0; p <--. 0; prec <--. 1; sm.set_next Strip ]
                ]
                [ sm.set_next Top ]
            ] )
        ; Top, [ ten_index <-- prec.value; top <-- ten; sm.set_next Bounds ]
        ; ( Bounds
          , [ ten_index <-- prec.value -:. 1; bottom <-- ten; sm.set_next Setup ] )
        ; ( Setup
          , (* q = prec - 1 - p. *)
            let q = uresize prec.value 14 -:. 1 -: p.value in
            let r = zero 14 -: q in
            let pow5 _ = five in
            [ five_index <-- sel_bottom (mux2 (msb q) r q) 5
            ; quotient <--. 0
            ; overflow <--. 0
            ; rem <--. 0
            ; if_
                (msb q)
                [ (* x / 10^r = (M 2^E) / (5^r 2^r) *)
                  if_
                    (r >:. max_q)
                    finish_fail
                    (let b' = e.value -: r in
                     [ if_
                         (msb b')
                         (* M over 5^r << -b' *)
                         (let shift = zero 14 -: b' in
                          [ if_
                              (uresize (bits5 (sel_bottom r 5)) 14 +: shift >:. 64)
                              finish_fail
                              [ num <-- uresize mant.value 128
                              ; den <-- log_shift sll (pow5 (sel_bottom r 5)) (sel_bottom shift 6)
                              ; factor <--. 1
                              ; shift_left <--. 0
                              ; mshift <-- uresize mant.value 128
                              ; count <--. 128
                              ; sm.set_next Div
                              ]
                          ])
                         [ if_
                             (b' >:. 75)
                             finish_fail
                             [ num <-- uresize mant.value 128
                             ; den <-- pow5 (sel_bottom r 5)
                             ; shift_left <-- sel_bottom b' 8
                             ; count <--. 0
                             ; sm.set_next Shift
                             ]
                         ]
                     ])
                ]
                [ (* x 10^q = M 5^q 2^(E + q) *)
                  if_
                    (q >:. max_q)
                    finish_fail
                    (let a = e.value +: q in
                     [ if_
                         ((~:(msb a)) &: (a >:. 12))
                         finish_fail
                         [ if_
                             (msb a &: ((zero 14 -: a) >:. 63))
                             finish_fail
                             [ num <--. 0
                             ; mshift <-- uresize mant.value 128
                             ; factor <-- pow5 (sel_bottom q 5)
                             ; den
                               <-- mux2
                                     (msb a)
                                     (log_shift sll (one 64) (sel_bottom (zero 14 -: a) 6))
                                     (one 64)
                             ; shift_left <-- mux2 (msb a) (zero 8) (sel_bottom a 8)
                             ; count <--. 64
                             ; sm.set_next Mul
                             ]
                         ]
                     ])
                ]
            ] )
        ; ( Mul
          , (* num = M 5^q, a bit of 5^q a step. *)
            [ when_ (lsb factor.value) [ num <-- num.value +: mshift.value ]
            ; mshift <-- sll mshift.value 1
            ; factor <-- srl factor.value 1
            ; count <-- count.value -:. 1
            ; when_ (count.value ==:. 1) [ count <--. 0; sm.set_next Shift ]
            ] )
        ; ( Shift
          , [ if_
                (count.value ==: shift_left.value)
                [ count <--. 128; sm.set_next Div ]
                [ num <-- sll num.value 1; count <-- count.value +:. 1 ]
            ] )
        ; ( Div
          , (* Restoring: num / den, a bit a step from the top. *)
            let r = sll rem.value 1 |: uresize (msb num.value) 66 in
            let fits = r >=: uresize den.value 66 in
            [ if_
                (count.value ==:. 0)
                [ sm.set_next Check ]
                [ rem <-- mux2 fits (r -: uresize den.value 66) r
                ; quotient <-- (sll quotient.value 1 |: uresize fits 64)
                ; overflow <-- (overflow.value |: msb quotient.value)
                ; num <-- sll num.value 1
                ; count <-- count.value -:. 1
                ]
            ] )
        ; ( Check
          , (* The integer part should have [prec] digits: else the decimal
               exponent was off by one. *)
            let top = top.value
            and bottom = bottom.value in
            [ if_
                (overflow.value |: (quotient.value >=: top))
                [ p <-- p.value +:. 1; sm.set_next Prec ]
              @@ elif
                   (quotient.value <: bottom)
                   [ p <-- p.value -:. 1; sm.set_next Prec ]
                   [ sm.set_next Round ]
            ] )
        ; ( Round
          , (* To nearest, ties to even: twice the remainder against the
               denominator. *)
            let twice = sll rem.value 1 in
            let d = uresize den.value 66 in
            let up = (twice >: d) |: ((twice ==: d) &: lsb quotient.value) in
            let q = quotient.value +: uresize up 64 in
            (* %f, tiny: the digit before the last place's (quotient, one
               digit, and the remainder): over 5, or 5 and more, rounds up
               to a 1 there; else 0. *)
            let places = p.value +:. 1 +: uresize decimals.value 14 in
            let tiny_up = (quotient.value >:. 5) |: ((quotient.value ==:. 5) &: (rem.value <>:. 0)) in
            [ if_
                (tiny.value &: (places <+. 1))
                [ if_
                    ((places ==:. 0) &: tiny_up)
                    [ digits <--. 1; p <-- zero 14 -: uresize decimals.value 14; prec <--. 1; sm.set_next Strip ]
                    [ digits <--. 0; p <--. 0; prec <--. 1; sm.set_next Strip ]
                ]
                [ if_
                    (q ==: top.value)
                    [ quotient <-- bottom.value; p <-- p.value +:. 1 ]
                    [ quotient <-- q ]
                ; k <--. 0
                ; digit <--. 0
                ; digits <--. 0
                ; sm.set_next Digits
                ]
            ] )
        ; ( Digits
          , (* Most significant first: subtract powers of ten. *)
            let power = ten in
            [ ten_index <-- prec.value -:. 1 -: k.value
            ; if_
                (quotient.value >=: power)
                [ quotient <-- quotient.value -: power; digit <-- digit.value +:. 1 ]
                [ digits <-- (sll digits.value 4 |: uresize digit.value (4 * max_precision))
                ; digit <--. 0
                ; k <-- k.value +:. 1
                ; when_ (k.value ==: prec.value -:. 1) [ sd <-- prec.value; sm.set_next Strip ]
                ]
            ] )
        ; ( Strip
          , (* The digits to show: %g without its trailing zeros; %e all;
               %f those before the point and the decimals (one more than
               computed if rounding carried into a new digit: a zero). *)
            [ if_
                (style.value ==:. Style.e)
                [ sd <-- prec.value; stage <--. 0; j <--. 0; sm.set_next Emit ]
              @@ elif
                   (style.value ==:. Style.f)
                   [ sd <-- sel_bottom (p.value +:. 1 +: uresize decimals.value 14) 5
                   ; stage <--. 0
                   ; j <--. 0
                   ; sm.set_next Emit
                   ]
              @@ elif
                   ((sd.value >:. 1) &: (digit_at (sd.value -:. 1) ==:. 0))
                   [ sd <-- sd.value -:. 1 ]
                   [ stage <--. 0; j <--. 0; sm.set_next Emit ]
            ] )
        ; ( Emit
          , (* %f style when -4 <= p < prec, else %e. Stages: 0 the sign;
               %f: 1 the integer digits (p >= 0) or "0" (p < 0), 2 the
               point, 3 zeros after it (p < 0), 4 the remaining digits;
               %e: 5 the first digit, 9 the point, 6 the rest, 7 'e' and
               the exponent's sign, 8 its digits; 15 done. *)
            let pv = p.value in
            let fixed =
              (style.value ==:. Style.f)
              |: ((style.value ==:. Style.g)
                  &: (pv <+ sresize (uresize prec.value 6) 14)
                  &: (pv >=+. -4))
            in
            let next s = [ stage <--. s; j <--. 0 ] in
            let jw = uresize j.value 14 in
            let ax = mux2 (msb pv) (zero 14 -: pv) pv in
            [ switch
                stage.value
                [ ( of_int ~width:4 0
                  , [ when_ sign.value (push (char '-'))
                    ; if_ fixed (next 1) (next 5)
                    ] )
                ; ( of_int ~width:4 1
                  , [ if_
                        (msb pv)
                        (push (char '0') @ next 2)
                        (push (ascii (digit_at (sel_bottom j.value 5)))
                         @ [ j <-- j.value +:. 1; when_ (jw ==: pv) (next 2) ])
                    ] )
                ; ( of_int ~width:4 2
                  , (* A point only if digits follow. *)
                    let after = mux2 (msb pv) (uresize sd.value 14) (uresize sd.value 14 -: pv -:. 1) in
                    [ if_
                        (after >+. 0)
                        (push (char '.') @ [ stage <--. 3; j <--. 0 ])
                        (next 15)
                    ] )
                ; ( of_int ~width:4 3
                  , let zeros = mux2 (msb pv) (zero 14 -: pv -:. 1) (zero 14) in
                    [ if_
                        (jw ==: zeros)
                        [ stage <--. 4; j <-- uresize (mux2 (msb pv) (zero 14) (pv +:. 1)) 6 ]
                        (push (char '0') @ [ j <-- j.value +:. 1 ])
                    ] )
                ; ( of_int ~width:4 4
                  , [ if_
                        (j.value >=: uresize sd.value 6)
                        (next 15)
                        (push (ascii (digit_at (sel_bottom j.value 5))) @ [ j <-- j.value +:. 1 ])
                    ] )
                ; ( of_int ~width:4 5
                  , push (ascii (digit_at (zero 5))) @ next 9 )
                ; ( of_int ~width:4 9
                  , [ if_ (sd.value >:. 1) (push (char '.') @ [ stage <--. 6; j <--. 1 ]) (next 7) ] )
                ; ( of_int ~width:4 6
                  , [ if_
                        (j.value >=: uresize sd.value 6)
                        (next 7)
                        (push (ascii (digit_at (sel_bottom j.value 5))) @ [ j <-- j.value +:. 1 ])
                    ] )
                ; ( of_int ~width:4 7
                  , [ if_
                        (j.value ==:. 0)
                        (push (char 'e') @ [ j <--. 1 ])
                        (push (mux2 (msb pv) (char '-') (char '+')) @ next 8)
                    ] )
                ; ( of_int ~width:4 8
                  , (* At least two digits. *)
                    let hundreds = mux2 (ax >=:. 300) (of_int ~width:14 3) (mux2 (ax >=:. 200) (of_int ~width:14 2) (mux2 (ax >=:. 100) (one 14) (zero 14))) in
                    let rest = ax -: (sll hundreds 6 +: sll hundreds 5 +: sll hundreds 2) in
                    let tens =
                      List.fold (List.init 9 ~f:(fun n -> n + 1)) ~init:(zero 14) ~f:(fun acc t ->
                        mux2 (rest >=:. 10 * t) (of_int ~width:14 t) acc)
                    in
                    let units = rest -: (sll tens 3 +: sll tens 1) in
                    [ if_
                        (j.value ==:. 0)
                        [ if_
                            (hundreds <>:. 0)
                            (push (ascii (sel_bottom hundreds 4)) @ [ j <--. 1 ])
                            [ j <--. 1 ]
                        ]
                      @@ elif (j.value ==:. 1) (push (ascii (sel_bottom tens 4)) @ [ j <--. 2 ])
                           (push (ascii (sel_bottom units 4)) @ next 15)
                    ] )
                ; of_int ~width:4 15, [ ok <--. 1; done_ <--. 1; sm.set_next Idle ]
                ]
            ] )
        ]
    ];
  { O.done_ = done_.value
  ; ok = ok.value
  ; length = length.value
  ; chars = concat_lsb (Array.to_list (Array.map chars ~f:(fun r -> r.value)))
  }
;;
