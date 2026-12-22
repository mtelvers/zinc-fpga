(* The C library's elementary functions, for a core without a host
   (Zinc_isa.Primitive.fallbacks): exp, log and their kin, the circular and
   hyperbolic functions and their inverses, pow, hypot, cbrt.

   From fdlibm's algorithms and constants (Sun Microsystems, 1993), with
   float comparisons in place of its tests on a double's high word (which
   needs 32 bits; ZINC's ints have 31). log, log2, log10 and pow go through
   a double-double logarithm, and huge arguments of sin, cos and tan through
   Payne and Hanek's reduction with 1280 bits of 2/pi (computed exactly):
   errors are within about an ulp, not always the correctly rounded result
   glibc mostly gives. *)

let is_nan x = x <> x
let is_inf x = x = infinity || x = neg_infinity
let exponent x = Fw_misc.exponent (Fw_misc.bits x)

(* {1 Double-double arithmetic} *)

let two_sum a b =
  let s = a +. b in
  let bb = s -. a in
  s, (a -. (s -. bb)) +. (b -. bb)
;;

let split a =
  let c = 134217729.0 *. a in
  let hi = c -. (c -. a) in
  hi, a -. hi
;;

let two_prod a b =
  let p = a *. b in
  let ah, al = split a
  and bh, bl = split b in
  p, ((ah *. bh) -. p +. (ah *. bl) +. (al *. bh)) +. (al *. bl)
;;

(* (h, l) * (ch + cl), rounded *)
let dd_mul_round h l ch cl =
  let p, e = two_prod h ch in
  p +. (e +. (h *. cl) +. (l *. ch))
;;

let ivln10_hi = 0.4342944819032518
let ivln10_lo = 1.098319650216765e-17
let ivln2_hi = 1.4426950408889634
let ivln2_lo = 2.0355273740931033e-17
let ln2d_hi = 0.6931471805599453
let ln2d_lo = 2.3190468138462996e-17
let pio2d_hi = 1.5707963267948966
let pio2d_lo = 6.123233995736766e-17

(* fdlibm's ln2 split: hi with its low bits zero, so k * hi is exact *)
let ln2_hi = 6.93147180369123816490e-01
let ln2_lo = 1.90821492927058770002e-10

(* {1 Logarithms} *)

(* x = m * 2^k, m in [sqrt 1/2, sqrt 2). *)
let reduce x =
  let m, e = Fw_misc.frexp x in
  if m < 0.70710678118654752 then m *. 2.0, e - 1 else m, e
;;

(* log m, m in [sqrt 1/2, sqrt 2), as a double-double: 2 atanh s, s = (m -
   1) / (m + 1): 2s exactly (a double-double quotient), the rest of the
   series in doubles. *)
let log_m m =
  let num = m -. 1.0 in
  let dh, dl = two_sum m 1.0 in
  let q1 = num /. dh in
  let p, pe = two_prod q1 dh in
  let r = num -. p -. pe -. (q1 *. dl) in
  let q2 = r /. dh in
  let s, sl = two_sum q1 q2 in
  (* s^3 as a double-double; its term 2/3 s^3 too (the largest after 2s,
     up to 1% of it); the rest of the series in doubles *)
  let t, te = two_prod s s in
  let u, ue = two_prod s t in
  let ue = ue +. (s *. te) in
  let c3_hi = 0.6666666666666666
  and c3_lo = 3.700743415417188e-17 in
  let v, ve = two_prod u c3_hi in
  let ve = ve +. (u *. c3_lo) +. (ue *. c3_hi) in
  (* 2/5 + t (2/7 + ... + t 2/25) *)
  let rest = ref 0.0 in
  for k = 12 downto 2 do
    rest := (2.0 /. float_of_int ((2 * k) + 1)) +. (t *. !rest)
  done;
  let rest = u *. t *. !rest in
  let a, ae = two_sum (2.0 *. s) v in
  (* sl, s's low part, through d/ds 2 atanh s = 2 / (1 - s^2) *)
  two_sum a (ae +. ve +. (2.0 *. sl /. (1.0 -. t)) +. rest)
;;

(* log x, x > 0 finite, as a double-double. *)
let log_dd x =
  let m, k = reduce x in
  let lh, ll = log_m m in
  let k = float_of_int k in
  let a, ae = two_sum (k *. ln2_hi) lh in
  two_sum a (ae +. ll +. (k *. ln2_lo))
;;

let log (x : float) : float =
  if is_nan x || x < 0.0
  then nan
  else if x = 0.0
  then neg_infinity
  else if x = infinity
  then x
  else (
    let h, l = log_dd x in
    h +. l)
;;

let log10 (x : float) : float =
  if is_nan x || x < 0.0
  then nan
  else if x = 0.0
  then neg_infinity
  else if x = infinity
  then x
  else (
    let h, l = log_dd x in
    dd_mul_round h l ivln10_hi ivln10_lo)
;;

let log2 (x : float) : float =
  if is_nan x || x < 0.0
  then nan
  else if x = 0.0
  then neg_infinity
  else if x = infinity
  then x
  else (
    let m, k = reduce x in
    let lh, ll = log_m m in
    let p, e = two_prod lh ivln2_hi in
    let e = e +. (lh *. ivln2_lo) +. (ll *. ivln2_hi) in
    let s, se = two_sum (float_of_int k) p in
    s +. (se +. e))
;;

(* {1 exp} *)

let o_threshold = 7.09782712893383973096e+02
let u_threshold = -7.45133219101941108420e+02
let invln2 = 1.44269504088896338700e+00
let p1 = 1.66666666666666019037e-01
let p2 = -2.77777777770155933842e-03
let p3 = 6.61375632143793436117e-05
let p4 = -1.65339022054652515390e-06
let p5 = 4.13813679705723846039e-08

(* expm1 (r + c), |r| <= ln2/2, c tiny, as a double-double: r + r^2 (1/2!
   + r (1/3! + ... + r/17!)), the series in doubles, its sum with r exact. *)
let expm1_dd r c =
  let p = ref (1.0 /. 355687428096000.0) in
  let fact = ref 355687428096000.0 in
  for n = 16 downto 2 do
    fact := !fact /. float_of_int (n + 1);
    p := (1.0 /. !fact) +. (r *. !p)
  done;
  let eh, el = two_sum r (r *. r *. !p) in
  eh, el +. (c *. (1.0 +. eh))
;;

(* x = k ln2 + r + c, |r| <= ln2/2 (as fdlibm's reduction: k ln2_hi exact). *)
let reduce_ln2 x tl =
  let k = if abs_float x > 0.5 *. ln2_hi then truncate ((invln2 *. x) +. if x < 0.0 then -0.5 else 0.5) else 0 in
  let fk = float_of_int k in
  let hi = x -. (fk *. ln2_hi) in
  let lo = (fk *. ln2_lo) -. tl in
  let r = hi -. lo in
  k, r, hi -. r -. lo
;;

(* exp (x + tl), |tl| tiny: 2^k (1 + expm1 (r + c)), rounded once. *)
let exp_tail x tl =
  if is_nan x
  then x
  else if x > o_threshold
  then infinity
  else if x < u_threshold
  then 0.0
  else (
    let k, r, c = reduce_ln2 x tl in
    let eh, el = expm1_dd r c in
    let s, se = two_sum 1.0 eh in
    let y = s +. (se +. el) in
    if k >= -1021 then Fw_float.scale y k else Fw_misc.ldexp y k)
;;
let exp (x : float) : float = exp_tail x 0.0

let exp2 (x : float) : float =
  if is_nan x
  then x
  else if x > 1024.0
  then infinity
  else if x < -1080.0
  then 0.0
  else (
    let p, e = two_prod x ln2d_hi in
    exp_tail p (e +. (x *. ln2d_lo)))
;;

(* exp x - 1: x = k ln2 + r, |r| <= ln2/2; expm1 r by its series; then
   2^k (1 + expm1 r) - 1 = (2^k - 1) + 2^k expm1 r, one rounding (as
   fdlibm's, its rational approximation replaced by the series). *)
let expm1 (x : float) : float =
  if is_nan x
  then x
  else if x > o_threshold
  then infinity
  else if x < -38.0
  then -1.0
  else if abs_float x < 5.55e-17
  then x
  else (
    let k, r, c = reduce_ln2 x 0.0 in
    let eh, el = expm1_dd r c in
    if k = 0
    then eh +. el
    else if k > 53
    then Fw_float.scale (1.0 +. (eh +. el)) k -. 1.0
    else if k < -53
    then -1.0
    else (
      let t = Fw_float.scale 1.0 k in
      let a, ae = two_sum (t -. 1.0) (t *. eh) in
      a +. (ae +. (t *. el))))
;;

(* log (1 + x): 1 + x as a double-double u + ul, then log u + ul / u. *)
let log1p (x : float) : float =
  if is_nan x || x < -1.0
  then nan
  else if x = -1.0
  then neg_infinity
  else if x = infinity
  then x
  else (
    let u, ul = two_sum 1.0 x in
    let h, l = log_dd u in
    h +. (l +. (ul /. u)))
;;
(* {1 pow} *)

let is_integer y = Fw_misc.trunc y = y
let is_odd y = is_integer y && abs_float y < 9007199254740992.0 && Fw_misc.trunc (y /. 2.0) *. 2.0 <> y

let pow (x : float) (y : float) : float =
  if y = 0.0 || x = 1.0
  then 1.0
  else if is_nan x || is_nan y
  then nan
  else if is_inf y
  then (
    let ax = abs_float x in
    if ax = 1.0 then 1.0 else if ax < 1.0 = (y > 0.0) then 0.0 else infinity)
  else if x = 0.0
  then
    if y < 0.0
    then if is_odd y then Fw_misc.copysign infinity x else infinity
    else if is_odd y
    then x
    else 0.0
  else if is_inf x
  then
    if x > 0.0
    then if y < 0.0 then 0.0 else infinity
    else if y < 0.0
    then if is_odd y then -0.0 else 0.0
    else if is_odd y
    then neg_infinity
    else infinity
  else if x < 0.0 && not (is_integer y)
  then nan
  else (
    let negative = x < 0.0 && is_odd y in
    let h, l = log_dd (abs_float x) in
    let z = y *. h in
    let r =
      if h = 0.0
      then 1.0
      else if z > 710.0
      then infinity
      else if z < -746.0
      then 0.0
      else if abs_float y > 1e295
      then exp_tail z 0.0 (* Dekker's split of y would overflow *)
      else (
        let p, e = two_prod y h in
        exp_tail p (e +. (y *. l)))
    in
    if negative then -.r else r)
;;

(* {1 sin, cos, tan} *)

let s1 = -1.66666666666666324348e-01
let s2 = 8.33333333332248946124e-03
let s3 = -1.98412698298579493134e-04
let s4 = 2.75573137070700676789e-06
let s5 = -2.50507602534068634195e-08
let s6 = 1.58969099521155010221e-10

(* sin (x + y), |x| <= pi/4, y the tail *)
let k_sin x y =
  let z = x *. x in
  let w = z *. z in
  let r = s2 +. (z *. (s3 +. (z *. s4))) +. (z *. w *. (s5 +. (z *. s6))) in
  let v = z *. x in
  if y = 0.0
  then x +. (v *. (s1 +. (z *. r)))
  else x -. ((z *. ((0.5 *. y) -. (v *. r))) -. y -. (v *. s1))
;;

let c1 = 4.16666666666666019037e-02
let c2 = -1.38888888888741095749e-03
let c3 = 2.48015872894767294178e-05
let c4 = -2.75573143513906633035e-07
let c5 = 2.08757232129817482790e-09
let c6 = -1.13596475577881948265e-11

let k_cos x y =
  let z = x *. x in
  let w = z *. z in
  let r = (z *. (c1 +. (z *. (c2 +. (z *. c3))))) +. (w *. w *. (c4 +. (z *. (c5 +. (z *. c6))))) in
  let hz = 0.5 *. z in
  let w = 1.0 -. hz in
  w +. (1.0 -. w -. hz +. ((z *. r) -. (x *. y)))
;;

let invpio2 = 6.36619772367581382433e-01
let pio2_1 = 1.57079632673412561417e+00
let pio2_1t = 6.07710050650619224932e-11
let pio2_2 = 6.07710050630396597660e-11
let pio2_2t = 2.02226624879595063154e-21
let pio2_3 = 2.02226624871116645580e-21
let pio2_3t = 8.47842766036889956997e-32

(* 2/pi to 1280 bits: floor (2/pi * 2^1280), as a big number (Fw_float's) *)
let two_over_pi_hex =
  "a2f9836e4e441529fc2757d1f534ddc0db6295993c439041fe5163abdebbc561b7246e3a424dd2e006492eea09d1921cfe1deb1cb129a73ee88235f52ebb4484e99c7026b45f7e413991d639835339f49c845f8bbdf9283b1ff897ffde05980fef2f118b5a0a6d1f6d367ecf27cb09b74f463f669e5fea2d7527bac7ebe5f17b3d0739f78a5292ea6bfb5fb11f8d5d0856033046fc7b6babf0cfbc209af4361d"
;;

let two_over_pi =
  lazy
    (let big = ref [||] in
     String.iter
       (fun c ->
         let d = if c <= '9' then Char.code c - 48 else Char.code c - 87 in
         big := Fw_float.mul_add !big 16 d)
       two_over_pi_hex;
     !big)
;;

let two_over_pi_bits = 4 * String.length two_over_pi_hex

let add a b =
  let n = max (Array.length a) (Array.length b) + 1 in
  let r = Array.make n 0 in
  let carry = ref 0 in
  for i = 0 to n - 1 do
    let v =
      (if i < Array.length a then a.(i) else 0) + (if i < Array.length b then b.(i) else 0) + !carry
    in
    r.(i) <- v land Fw_float.mask;
    carry := v lsr Fw_float.bits
  done;
  Fw_float.normalise r
;;

(* Bits [from - 1] down to [from - n] of a big number, as an integer float
   (n <= 53). *)
let bits_below big from n =
  let v = ref 0.0 in
  for i = from - 1 downto from - n do
    v := (2.0 *. !v) +. if i >= 0 && Fw_float.bit big i then 1.0 else 0.0
  done;
  !v
;;

(* x >= 2^19 pi/2: x * 2/pi exactly enough (Payne-Hanek). *)
let reduce_huge x =
  let m, e = Fw_misc.mantissa x in
  let p = Lazy.force two_over_pi in
  let q = ref [||] in
  Array.iteri (fun i limb -> q := add !q (Fw_float.shift_left (Fw_float.mul_add p limb 0) (Fw_float.bits * i))) m;
  let q = !q in
  (* x * 2/pi = q * 2^(e - 1280): the point is at bit s *)
  let s = two_over_pi_bits - e in
  let n = (if Fw_float.bit q s then 1 else 0) + if Fw_float.bit q (s + 1) then 2 else 0 in
  let fa = bits_below q s 53 /. 9007199254740992.0 in
  let fb = bits_below q (s - 53) 53 /. 9007199254740992.0 /. 9007199254740992.0 in
  let n, fa = if fa >= 0.5 then n + 1, fa -. 1.0 else n, fa in
  let f, fl = two_sum fa fb in
  let p, pe = two_prod f pio2d_hi in
  let pe = pe +. (f *. pio2d_lo) +. (fl *. pio2d_hi) in
  let r, rl = two_sum p pe in
  n, r, rl
;;

(* x as n * pi/2 + (y0 + y1), |y0 + y1| <= pi/4 *)
let rem_pio2 x =
  let t = abs_float x in
  let n, y0, y1 =
    if t <= 0.78539816339744830962
    then 0, t, 0.0
    else if t < 823550.0
    then (
      let n = truncate ((t *. invpio2) +. 0.5) in
      let fn = float_of_int n in
      let r = t -. (fn *. pio2_1) in
      let w = fn *. pio2_1t in
      let j = exponent t in
      let y0 = r -. w in
      let r, w, y0 =
        if j - exponent y0 > 16
        then (
          let t = r in
          let w = fn *. pio2_2 in
          let r = t -. w in
          let w = (fn *. pio2_2t) -. (t -. r -. w) in
          let y0 = r -. w in
          if j - exponent y0 > 49
          then (
            let t = r in
            let w = fn *. pio2_3 in
            let r = t -. w in
            let w = (fn *. pio2_3t) -. (t -. r -. w) in
            r, w, r -. w)
          else r, w, y0)
        else r, w, y0
      in
      n, y0, r -. y0 -. w)
    else reduce_huge t
  in
  if x < 0.0 then -n, -.y0, -.y1 else n, y0, y1
;;

let sin (x : float) : float =
  if is_nan x || is_inf x
  then nan
  else if abs_float x < 7.450580596923828e-09
  then x
  else (
    let n, y0, y1 = rem_pio2 x in
    match n land 3 with
    | 0 -> k_sin y0 y1
    | 1 -> k_cos y0 y1
    | 2 -> -.k_sin y0 y1
    | _ -> -.k_cos y0 y1)
;;

let cos (x : float) : float =
  if is_nan x || is_inf x
  then nan
  else if abs_float x < 7.450580596923828e-09
  then 1.0
  else (
    let n, y0, y1 = rem_pio2 x in
    match n land 3 with
    | 0 -> k_cos y0 y1
    | 1 -> -.k_sin y0 y1
    | 2 -> -.k_cos y0 y1
    | _ -> k_sin y0 y1)
;;

let tan (x : float) : float =
  if is_nan x || is_inf x
  then nan
  else if abs_float x < 7.450580596923828e-09
  then x
  else (
    let n, y0, y1 = rem_pio2 x in
    if n land 1 = 0 then k_sin y0 y1 /. k_cos y0 y1 else -.(k_cos y0 y1 /. k_sin y0 y1))
;;

(* {1 Inverse circular functions} *)

let atanhi = [| 4.63647609000806093515e-01; 7.85398163397448278999e-01; 9.82793723247329054082e-01; 1.57079632679489655800e+00 |]
let atanlo = [| 2.26987774529616870924e-17; 3.06161699786838301793e-17; 1.39033110312309984516e-17; 6.12323399573676603587e-17 |]

let at =
  [| 3.33333333333329318027e-01; -1.99999999998764832476e-01; 1.42857142725034663711e-01
   ; -1.11111104054623557880e-01; 9.09088713343650656196e-02; -7.69187620504482999495e-02
   ; 6.66107313738753120669e-02; -5.83357013379057348645e-02; 4.97687799461593236017e-02
   ; -3.65315727442169155270e-02; 1.62858201153657823623e-02
  |]
;;

let atan (x : float) : float =
  if is_nan x
  then x
  else (
    let ax = abs_float x in
    if ax >= 7.378697629483821e+19
    then if x > 0.0 then atanhi.(3) +. atanlo.(3) else -.atanhi.(3) -. atanlo.(3)
    else if ax < 1.862645149230957e-09
    then x
    else (
      let id, t =
        if ax < 0.4375
        then -1, x
        else if ax < 1.1875
        then if ax < 0.6875 then 0, ((2.0 *. ax) -. 1.0) /. (2.0 +. ax) else 1, (ax -. 1.0) /. (ax +. 1.0)
        else if ax < 2.4375
        then 2, (ax -. 1.5) /. (1.0 +. (1.5 *. ax))
        else 3, -1.0 /. ax
      in
      let z = t *. t in
      let w = z *. z in
      let s1 =
        z *. (at.(0) +. (w *. (at.(2) +. (w *. (at.(4) +. (w *. (at.(6) +. (w *. (at.(8) +. (w *. at.(10)))))))))))
      in
      let s2 = w *. (at.(1) +. (w *. (at.(3) +. (w *. (at.(5) +. (w *. (at.(7) +. (w *. at.(9))))))))) in
      if id < 0
      then t -. (t *. (s1 +. s2))
      else (
        let z = atanhi.(id) -. ((t *. (s1 +. s2)) -. atanlo.(id) -. t) in
        if x < 0.0 then -.z else z)))
;;

let pi = 3.1415926535897931160E+00
let pi_lo = 1.2246467991473531772E-16

let atan2 (y : float) (x : float) : float =
  if is_nan x || is_nan y
  then x +. y
  else if x = 1.0
  then atan y
  else (
    let m = (if Fw_misc.signbit y then 1 else 0) lor if Fw_misc.signbit x then 2 else 0 in
    if y = 0.0
    then (
      match m with
      | 0 | 1 -> y
      | 2 -> pi
      | _ -> -.pi)
    else if x = 0.0
    then if y < 0.0 then -.pio2d_hi else pio2d_hi
    else if is_inf x
    then
      if is_inf y
      then (
        match m with
        | 0 -> pi /. 4.0
        | 1 -> -.pi /. 4.0
        | 2 -> 3.0 *. pi /. 4.0
        | _ -> -3.0 *. pi /. 4.0)
      else (
        match m with
        | 0 -> 0.0
        | 1 -> -0.0
        | 2 -> pi
        | _ -> -.pi)
    else if is_inf y
    then if y < 0.0 then -.pio2d_hi else pio2d_hi
    else (
      let k = exponent y - exponent x in
      let z =
        if k > 60
        then pio2d_hi +. (0.5 *. pi_lo)
        else if x < 0.0 && k < -60
        then 0.0
        else atan (abs_float (y /. x))
      in
      match m with
      | 0 -> z
      | 1 -> -.z
      | 2 -> pi -. (z -. pi_lo)
      | _ -> z -. pi_lo -. pi))
;;

let asin (x : float) : float =
  if is_nan x || abs_float x > 1.0 then nan else atan2 x (sqrt ((1.0 -. x) *. (1.0 +. x)))
;;

let acos (x : float) : float =
  if is_nan x || abs_float x > 1.0 then nan else atan2 (sqrt ((1.0 -. x) *. (1.0 +. x))) x
;;

(* {1 Hyperbolic functions} *)

let ln_max = 7.09782712893383973096e+02

let sinh (x : float) : float =
  if is_nan x || is_inf x
  then x
  else (
    let h = if x < 0.0 then -0.5 else 0.5 in
    let ax = abs_float x in
    if ax < 22.0
    then
      if ax < 3.725290298461914e-09
      then x
      else (
        let t = expm1 ax in
        if ax < 1.0 then h *. ((2.0 *. t) -. (t *. t /. (t +. 1.0))) else h *. (t +. (t /. (t +. 1.0))))
    else if ax < ln_max
    then h *. exp ax
    else (
      let w = exp (0.5 *. ax) in
      h *. w *. w))
;;

let cosh (x : float) : float =
  if is_nan x
  then x
  else (
    let ax = abs_float x in
    if is_inf x
    then infinity
    else if ax < 0.34657359027997264
    then (
      let t = expm1 ax in
      let w = 1.0 +. t in
      if ax < 5.551115123125783e-17 then w else 1.0 +. (t *. t /. (w +. w)))
    else if ax < 22.0
    then (
      let t = exp ax in
      (0.5 *. t) +. (0.5 /. t))
    else if ax < ln_max
    then 0.5 *. exp ax
    else (
      let w = exp (0.5 *. ax) in
      0.5 *. w *. w))
;;

let tanh (x : float) : float =
  if is_nan x
  then x
  else if is_inf x
  then if x > 0.0 then 1.0 else -1.0
  else (
    let ax = abs_float x in
    let z =
      if ax < 22.0
      then
        if ax < 2.7755575615628914e-17
        then ax
        else if ax >= 1.0
        then 1.0 -. (2.0 /. (expm1 (2.0 *. ax) +. 2.0))
        else (
          let t = expm1 (-2.0 *. ax) in
          -.t /. (t +. 2.0))
      else 1.0
    in
    if x < 0.0 then -.z else z)
;;

let ln2 = ln2d_hi

let asinh (x : float) : float =
  if is_nan x || is_inf x
  then x
  else (
    let ax = abs_float x in
    let w =
      if ax < 3.725290298461914e-09
      then ax
      else if ax > 268435456.0
      then log ax +. ln2
      else if ax > 2.0
      then log ((2.0 *. ax) +. (1.0 /. (sqrt ((x *. x) +. 1.0) +. ax)))
      else (
        let t = x *. x in
        log1p (ax +. (t /. (1.0 +. sqrt (1.0 +. t)))))
    in
    if x < 0.0 then -.w else w)
;;

let acosh (x : float) : float =
  if is_nan x || x < 1.0
  then nan
  else if is_inf x
  then x
  else if x > 268435456.0
  then log x +. ln2
  else if x = 1.0
  then 0.0
  else if x > 2.0
  then log ((2.0 *. x) -. (1.0 /. (x +. sqrt ((x *. x) -. 1.0))))
  else (
    let t = x -. 1.0 in
    log1p (t +. sqrt ((2.0 *. t) +. (t *. t))))
;;

let atanh (x : float) : float =
  let ax = abs_float x in
  if is_nan x || ax > 1.0
  then nan
  else if ax = 1.0
  then x /. 0.0
  else (
    let t =
      if ax < 0.5
      then (
        let t = ax +. ax in
        0.5 *. log1p (t +. (t *. ax /. (1.0 -. ax))))
      else 0.5 *. log1p ((ax +. ax) /. (1.0 -. ax))
    in
    if x < 0.0 then -.t else t)
;;

(* {1 hypot, cbrt} *)

(* sqrt (a^2 + b^2): scaled to [1, 2), the squares' sum a double-double,
   its square root corrected once. *)
let hypot (x : float) (y : float) : float =
  let a = abs_float x
  and b = abs_float y in
  if is_inf x || is_inf y
  then infinity
  else if is_nan x || is_nan y
  then nan
  else (
    let a, b = if a < b then b, a else a, b in
    if b = 0.0
    then a
    else (
      let k = exponent a - 1023 in
      let a = Fw_float.scale a (-k)
      and b = Fw_float.scale b (-k) in
      let p1, e1 = two_prod a a
      and p2, e2 = two_prod b b in
      let s, se = two_sum p1 p2 in
      let se = se +. e1 +. e2 in
      let r = sqrt s in
      let rr, rre = two_prod r r in
      let r = r +. ((s -. rr -. rre +. se) /. (2.0 *. r)) in
      Fw_float.scale r k))
;;

let cbrt (x : float) : float =
  if is_nan x || is_inf x || x = 0.0
  then x
  else (
    (* a = a' 2^3j, a' in [1, 8): cbrt a = cbrt a' 2^j *)
    let j = (exponent x - 1023 - if exponent x < 1023 then 2 else 0) / 3 in
    let j = if exponent x = 0 then (-1074 / 3) else j in
    let a = Fw_float.scale (abs_float x) (-3 * j) in
    let a, j = if a < 1.0 then Fw_float.scale a 3 *. 1.0, j - 1 else a, j in
    let y = exp (log a /. 3.0) in
    (* y + (a - y^3) / 3y^2, y^3 a double-double *)
    let newton y =
      let y2, y2e = two_prod y y in
      let y3, y3e = two_prod y2 y in
      let y3e = y3e +. (y2e *. y) in
      y +. ((a -. y3 -. y3e) /. (3.0 *. y2))
    in
    let y = Fw_float.scale (newton (newton y)) j in
    if x < 0.0 then -.y else y)
;;
