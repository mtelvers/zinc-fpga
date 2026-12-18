(* IEEE 754 doubles, a bit at a time: add, subtract, multiply, divide,
   square root, int to float and float to int, rounding to nearest even, with
   subnormals, infinities and NaNs as an x86 has them (a NaN operand comes
   back quieted, the first if both are; invalid operations give the
   default NaN, 0xFFF8000000000000; out-of-range conversions to int give
   0x80000000). Small rather than fast: one significand register shifted a
   bit per cycle, so an operation takes up to about 120 cycles.

   [start] with [op], [a] and [b] (for [of_int], [a]'s low 32 bits, signed);
   [done_] for a cycle with [result] (for [to_int], its low 32 bits). *)

open! Base
open Hardcaml
open Signal

module Op = struct
  let add = 0
  let sub = 1
  let mul = 2
  let div = 3
  let of_int = 4
  let to_int = 5
  let sqrt = 6

  (* [a] an unsigned integer below 2^53 (exact). *)
  let of_uint53 = 7
end

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a
    ; op : 'a [@bits 3]
    ; a : 'a [@bits 64]
    ; b : 'a [@bits 64]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { busy : 'a
    ; done_ : 'a
    ; result : 'a [@bits 64]
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Idle
    | Align
    | Add
    | Mul
    | Mul_done
    | Div_a
    | Div_b
    | Div
    | Div_done
    | Sqrt_setup
    | Sqrt
    | Sqrt_done
    | To_int
    | Normalize
    | Round
  [@@deriving compare, enumerate, sexp_of]
end

let default_nan = Int64.of_string "0xFFF8000000000000"

let create (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let sm = State_machine.create (module State) spec in
  let reg w = Variable.reg spec ~width:w in
  (* The significand being worked on: its integer bit at 55, then guard,
     round and sticky bits; above 55, a carry. [e] its biased exponent
     (signed: it can stray below 1 and above 2046 on the way). *)
  let n = reg 58 in
  let e = reg 14 in
  let s = reg 1 in
  let sticky = reg 1 in
  (* Add: the smaller operand's significand; multiply: the product's low
     half; divide: the divisor. *)
  let nb = reg 58 in
  let multiplicand = reg 53 in
  let quotient = reg 58 in
  let e2 = reg 14 in
  let count = reg 14 in
  let eff_sub = reg 1 in
  (* Normalising subnormal operands (Div_a, Div_b) for a multiply. *)
  let is_mul = reg 1 in
  let is_sqrt = reg 1 in
  (* Square root: the remainder. *)
  let rem = reg 62 in
  let result = reg 64 in
  let done_ = reg 1 in
  let unpack x =
    let ex = x.:[62, 52]
    and frac = x.:[51, 0] in
    let zero_exp = ex ==:. 0 in
    ( msb x
    , mux2 zero_exp (of_int ~width:14 1) (uresize ex 14)
    , mux2 zero_exp (gnd @: frac) (vdd @: frac)
    , (ex ==:. 2047) &: (frac <>:. 0)
    , (ex ==:. 2047) &: (frac ==:. 0)
    , zero_exp &: (frac ==:. 0) )
  in
  let sa, ea, ma, nan_a, inf_a, zero_a = unpack i.a in
  let sb', eb, mb, nan_b, inf_b, zero_b = unpack i.b in
  let quiet x = x |: of_int64 ~width:64 (Int64.shift_left 1L 51) in
  let nan_operand = mux2 nan_a (quiet i.a) (quiet i.b) in
  let finish r = [ result <-- r; done_ <--. 1; sm.set_next Idle ] in
  let infinity sign = sign @: of_int ~width:11 2047 @: zero 52 in
  let zero_of sign = sign @: zero 63 in
  let invalid = finish (of_int64 ~width:64 default_nan) in
  let op_is k = i.op ==:. k in
  compile
    [ done_ <--. 0
    ; sm.switch
        [ ( Idle
          , [ when_
                i.start
                [ if_
                    (op_is Op.add |: op_is Op.sub)
                    (let sb = sb' ^: op_is Op.sub in
                     let a_big = i.a.:[62, 0] >=: i.b.:[62, 0] in
                     [ if_ (nan_a |: nan_b) (finish nan_operand)
                       @@ elif (inf_a &: inf_b &: (sa <>: sb)) invalid
                       @@ elif inf_a (finish i.a)
                       @@ elif inf_b (finish (sb @: i.b.:[62, 0]))
                            [ s <-- mux2 a_big sa sb
                            ; e <-- mux2 a_big ea eb
                            ; n <-- uresize (mux2 a_big ma mb @: zero 3) 58
                            ; nb <-- uresize (mux2 a_big mb ma @: zero 3) 58
                            ; count <-- mux2 a_big (ea -: eb) (eb -: ea)
                            ; eff_sub <-- (sa ^: sb)
                            ; sticky <--. 0
                            ; sm.set_next Align
                            ]
                     ])
                  @@ elif
                       (op_is Op.mul)
                       [ if_ (nan_a |: nan_b) (finish nan_operand)
                         @@ elif ((inf_a &: zero_b) |: (zero_a &: inf_b)) invalid
                         @@ elif (inf_a |: inf_b) (finish (infinity (sa ^: sb')))
                         @@ elif (zero_a |: zero_b) (finish (zero_of (sa ^: sb')))
                              [ s <-- (sa ^: sb')
                              ; n <-- uresize ma 58
                              ; e <-- ea
                              ; nb <-- uresize mb 58
                              ; e2 <-- eb
                              ; sticky <--. 0
                              ; is_mul <--. 1
                              ; is_sqrt <--. 0
                              ; sm.set_next Div_a
                              ]
                       ]
                  @@ elif
                       (op_is Op.div)
                       [ if_ (nan_a |: nan_b) (finish nan_operand)
                         @@ elif ((inf_a &: inf_b) |: (zero_a &: zero_b)) invalid
                         @@ elif (inf_a |: zero_b) (finish (infinity (sa ^: sb')))
                         @@ elif (zero_a |: inf_b) (finish (zero_of (sa ^: sb')))
                              [ s <-- (sa ^: sb')
                              ; n <-- uresize ma 58
                              ; e <-- ea
                              ; nb <-- uresize mb 58
                              ; e2 <-- eb
                              ; sticky <--. 0
                              ; is_mul <--. 0
                              ; is_sqrt <--. 0
                              ; sm.set_next Div_a
                              ]
                       ]
                  @@ elif
                       (op_is Op.sqrt)
                       [ if_ nan_a (finish (quiet i.a))
                         @@ elif zero_a (finish i.a)
                         @@ elif sa invalid
                         @@ elif inf_a (finish i.a)
                              [ s <--. 0
                              ; n <-- uresize ma 58
                              ; e <-- ea
                              ; sticky <--. 0
                              ; is_sqrt <--. 1
                              ; sm.set_next Div_a
                              ]
                       ]
                  @@ elif
                       (op_is Op.of_int)
                       (let x = sel_bottom i.a 32 in
                        let magnitude = mux2 (msb x) (zero 32 -: x) x in
                        [ if_
                            (x ==:. 0)
                            (finish (zero 64))
                            [ s <-- msb x
                            ; n <-- uresize magnitude 58
                            ; e <--. 1023 + 55
                            ; sticky <--. 0
                            ; sm.set_next Normalize
                            ]
                        ])
                  @@ elif
                       (op_is Op.of_uint53)
                       [ if_
                           (i.a ==:. 0)
                           (finish (zero 64))
                           [ s <--. 0
                           ; n <-- uresize (sel_bottom i.a 53) 58
                           ; e <--. 1023 + 55
                           ; sticky <--. 0
                           ; sm.set_next Normalize
                           ]
                       ]
                  @@ elif
                       (op_is Op.to_int)
                       (let ex = i.a.:[62, 52] in
                        [ if_
                            (ex >=:. 1023 + 31)
                            (finish (of_int ~width:64 0x8000_0000))
                            [ if_
                                (ex <:. 1023)
                                (finish (zero 64))
                                [ s <-- sa
                                ; n <-- uresize ma 58
                                ; count <-- of_int ~width:14 (52 + 1023) -: uresize ex 14
                                ; sm.set_next To_int
                                ]
                            ]
                        ])
                    (finish (zero 64))
                ]
            ] )
        ; ( Align
          , (* The smaller operand shifted to the larger's exponent, what
               falls off kept in bit 0. *)
            [ if_ (count.value ==:. 0) [ sm.set_next Add ]
              @@ elif
                   (count.value >:. 60)
                   [ nb <-- uresize (nb.value <>:. 0) 58; count <--. 0; sm.set_next Add ]
                   [ nb <-- (srl nb.value 1 |: uresize (lsb nb.value) 58)
                   ; count <-- count.value -:. 1
                   ]
            ] )
        ; ( Add
          , let r = mux2 eff_sub.value (n.value -: nb.value) (n.value +: nb.value) in
            [ n <-- r
            ; (* An exact zero is +0, unless both were -0. *)
              when_ ((r ==:. 0) &: eff_sub.value) [ s <--. 0 ]
            ; sm.set_next Normalize
            ] )
        ; ( Mul
          , (* Shift and add: [n] the product's high half, [nb] its low. *)
            let sum = n.value +: mux2 (lsb nb.value) (uresize multiplicand.value 58) (zero 58) in
            [ n <-- srl sum 1
            ; nb <-- uresize (lsb sum @: nb.value.:[52, 1]) 58
            ; count <-- count.value -:. 1
            ; when_ (count.value ==:. 1) [ sm.set_next Mul_done ]
            ] )
        ; ( Mul_done
          , (* The 106-bit product with its integer bits at 105 and 104: to
               ours at 56 and 55, the rest sticky. *)
            [ n <-- (sll n.value 4 |: uresize nb.value.:[52, 49] 58)
            ; sticky <-- (nb.value.:[48, 0] <>:. 0)
            ; sm.set_next Normalize
            ] )
        ; ( Div_a
          , (* Subnormals normalised first, so that the product or quotient
               has all its bits. *)
            [ if_
                n.value.:(52)
                [ if_ is_sqrt.value [ sm.set_next Sqrt_setup ] [ sm.set_next Div_b ] ]
                [ n <-- sll n.value 1; e <-- e.value -:. 1 ]
            ] )
        ; ( Sqrt_setup
          , (* An even exponent: the significand doubled if it's odd. The
               root of significand << 58: 56 bits, its integer bit at 55. *)
            let unbiased = e.value -:. 1023 in
            let odd = lsb unbiased in
            [ nb <-- uresize (mux2 odd (sll (sel_bottom n.value 54) 1) (sel_bottom n.value 54)) 58
            ; e <-- sra (unbiased -: uresize odd 14) 1 +:. 1023
            ; quotient <--. 0
            ; rem <--. 0
            ; count <--. 56
            ; sm.set_next Sqrt
            ] )
        ; ( Sqrt
          , (* Restoring: two bits of the radicand a step, from the top. *)
            let pair = nb.value.:[53, 52] in
            let r = sll rem.value 2 |: uresize pair 62 in
            let trial = uresize (sll quotient.value 2 |: of_int ~width:58 1) 62 in
            let fits = r >=: trial in
            [ rem <-- mux2 fits (r -: trial) r
            ; quotient <-- (sll quotient.value 1 |: uresize fits 58)
            ; nb <-- sll nb.value 2
            ; count <-- count.value -:. 1
            ; when_ (count.value ==:. 1) [ sm.set_next Sqrt_done ]
            ] )
        ; ( Sqrt_done
          , [ n <-- quotient.value
            ; sticky <-- (rem.value <>:. 0)
            ; sm.set_next Normalize
            ] )
        ; ( Div_b
          , [ if_
                nb.value.:(52)
                [ if_
                    is_mul.value
                    [ e <-- e.value +: e2.value -:. 1023
                    ; multiplicand <-- sel_bottom n.value 53
                    ; n <--. 0
                    ; count <--. 53
                    ; sm.set_next Mul
                    ]
                    [ e <-- e.value -: e2.value +:. (1023 - 1)
                    ; quotient <--. 0
                    ; count <--. 57
                    ; sm.set_next Div
                    ]
                ]
                [ nb <-- sll nb.value 1; e2 <-- e2.value -:. 1 ]
            ] )
        ; ( Div
          , (* Restoring division, 57 quotient bits (integer bit at 56). *)
            let fits = n.value >=: nb.value in
            [ quotient <-- (sll quotient.value 1 |: uresize fits 58)
            ; n <-- sll (mux2 fits (n.value -: nb.value) n.value) 1
            ; count <-- count.value -:. 1
            ; when_ (count.value ==:. 1) [ sm.set_next Div_done ]
            ] )
        ; ( Div_done
          , [ n <-- quotient.value
            ; sticky <-- (n.value <>:. 0)
            ; sm.set_next Normalize
            ] )
        ; ( To_int
          , (* Truncation: shift the significand down to its integer part. *)
            [ if_
                (count.value ==:. 0)
                (let r = sel_bottom n.value 32 in
                 finish (uresize (mux2 s.value (zero 32 -: r) r) 64))
                [ n <-- srl n.value 1; count <-- count.value -:. 1 ]
            ] )
        ; ( Normalize
          , let shift_right =
              [ sticky <-- (sticky.value |: lsb n.value)
              ; n <-- srl n.value 1
              ; e <-- e.value +:. 1
              ]
            in
            [ if_ (n.value.:[57, 56] <>:. 0) shift_right
              @@ elif
                   (e.value <+. 1)
                   (* Below the normal range: towards a subnormal. *)
                   [ if_
                       (n.value ==:. 0)
                       [ e <--. 1 ]
                       shift_right
                   ]
              @@ elif
                   ((~:(n.value.:(55))) &: (n.value <>:. 0) &: (e.value >+. 1))
                   [ n <-- sll n.value 1; e <-- e.value -:. 1 ]
                   [ sm.set_next Round ]
            ] )
        ; ( Round
          , (* To nearest, ties to even. *)
            let lsb_ = n.value.:(3)
            and guard = n.value.:(2)
            and round = n.value.:(1)
            and sticky_ = n.value.:(0) |: sticky.value in
            let up = guard &: (round |: sticky_ |: lsb_) in
            let m = uresize n.value.:[55, 3] 54 +: uresize up 54 in
            let carry = m.:(53) in
            let m = mux2 carry (srl m 1) m in
            let e = mux2 carry (e.value +:. 1) e.value in
            [ if_
                (e >=+. 2047)
                (finish (infinity s.value))
                (finish
                   (s.value
                    @: mux2 m.:(52) (sel_bottom e 11) (zero 11)
                    @: m.:[51, 0]))
            ] )
        ]
    ];
  { O.busy = ~:(sm.is Idle); done_ = done_.value; result = result.value }
;;
