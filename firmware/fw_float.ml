(* caml_format_float and caml_float_of_string: C's printf %e %f %g (and
   their upper-case forms) of a double, exactly as glibc; and OCaml's
   float_of_string (underscores dropped, its own hexadecimal parser, else
   strtod's grammar, correctly rounded).

   The firmware runs with 31-bit ints: every intermediate here stays below
   2^30. Big numbers are arrays of limbs, least significant first, in base
   2^14 (binary) or 10^4 (decimal), with no zero limbs at the top. *)

(* {1 Binary big numbers, base 2^14} *)

let bits = 14
let radix = 1 lsl bits
let mask = radix - 1

let normalise a =
  let n = ref (Array.length a) in
  while !n > 0 && a.(!n - 1) = 0 do
    decr n
  done;
  if !n = Array.length a then a else Array.sub a 0 !n
;;

let of_int n =
  (* n >= 0 *)
  let rec limbs n = if n = 0 then [] else (n land mask) :: limbs (n lsr bits) in
  Array.of_list (limbs n)
;;

(* a * k + c, for k, c < 2^15 *)
let mul_add a k c =
  let n = Array.length a in
  let r = Array.make (n + 2) 0 in
  let carry = ref c in
  for i = 0 to n - 1 do
    let v = (a.(i) * k) + !carry in
    r.(i) <- v land mask;
    carry := v lsr bits
  done;
  r.(n) <- !carry land mask;
  r.(n + 1) <- !carry lsr bits;
  normalise r
;;

let bit_length a =
  let n = Array.length a in
  if n = 0
  then 0
  else (
    let top = a.(n - 1) in
    let b = ref 0 in
    while top lsr !b <> 0 do
      incr b
    done;
    ((n - 1) * bits) + !b)
;;

let bit a i =
  let l = i / bits in
  l < Array.length a && (a.(l) lsr (i mod bits)) land 1 = 1
;;

(* Any of the bits below [i]? *)
let any_below a i =
  let l = i / bits in
  let r = ref false in
  for k = 0 to min l (Array.length a) - 1 do
    if a.(k) <> 0 then r := true
  done;
  if l < Array.length a && a.(l) land ((1 lsl (i mod bits)) - 1) <> 0 then r := true;
  !r
;;

let shift_left a s =
  if Array.length a = 0
  then a
  else (
    let limbs = s / bits
    and s = s mod bits in
    let n = Array.length a in
    let r = Array.make (n + limbs + 1) 0 in
    for i = 0 to n - 1 do
      let v = a.(i) lsl s in
      r.(i + limbs) <- r.(i + limbs) lor (v land mask);
      r.(i + limbs + 1) <- v lsr bits
    done;
    normalise r)
;;

let shift_right a s =
  let limbs = s / bits
  and s = s mod bits in
  let n = Array.length a - limbs in
  if n <= 0
  then [||]
  else (
    let r = Array.make n 0 in
    for i = 0 to n - 1 do
      let lo = a.(i + limbs) lsr s in
      let hi = if i + limbs + 1 < Array.length a then (a.(i + limbs + 1) lsl (bits - s)) land mask else 0 in
      r.(i) <- lo lor hi
    done;
    normalise r)
;;

let compare_big a b =
  let na = Array.length a
  and nb = Array.length b in
  if na <> nb
  then compare na nb
  else (
    let i = ref (na - 1) in
    while !i >= 0 && a.(!i) = b.(!i) do
      decr i
    done;
    if !i < 0 then 0 else compare a.(!i) b.(!i))
;;

(* a - b, a >= b *)
let sub a b =
  let n = Array.length a in
  let r = Array.make n 0 in
  let borrow = ref 0 in
  for i = 0 to n - 1 do
    let v = a.(i) - (if i < Array.length b then b.(i) else 0) - !borrow in
    if v < 0
    then (
      r.(i) <- v + radix;
      borrow := 1)
    else (
      r.(i) <- v;
      borrow := 0)
  done;
  normalise r
;;

let pow10 n =
  let r = ref (of_int 1) in
  for _ = 1 to n / 4 do
    r := mul_add !r 10000 0
  done;
  for _ = 1 to n mod 4 do
    r := mul_add !r 10 0
  done;
  !r
;;

(* {1 Floats from and to their parts} *)

let two30 = 1073741824.0
let two_minus30 = 1. /. two30

(* x * 2^e, exact when the result is representable. *)
let scale x e =
  let x = ref x
  and e = ref e in
  while !e >= 30 do
    x := !x *. two30;
    e := !e - 30
  done;
  while !e <= -30 do
    x := !x *. two_minus30;
    e := !e + 30
  done;
  if !e >= 0 then !x *. float_of_int (1 lsl !e) else !x /. float_of_int (1 lsl - !e)
;;

(* A big number below 2^54, exactly. *)
let to_float a =
  let r = ref 0. in
  for i = Array.length a - 1 downto 0 do
    r := (!r *. float_of_int radix) +. float_of_int a.(i)
  done;
  !r
;;

(* (q + f) * 2^-t, 0 <= f < 1 and f > 0 iff [sticky], rounded to the nearest
   double, ties to even; positive. *)
let round_to_float q ~t ~sticky =
  let nb = bit_length q in
  if nb = 0
  then 0.
  else (
    (* The value's binary exponent, and the precision there. *)
    let e2 = nb - 1 - t in
    if e2 > 1023
    then infinity
    else (
      let p = if e2 >= -1022 then 53 else e2 + 1075 in
      if p < 0
      then 0.
      else (
        let drop = nb - p in
        if drop <= 0
        then scale (to_float q) (-t)
        else (
          let m = shift_right q drop in
          let half = bit q (drop - 1) in
          let below = sticky || any_below q (drop - 1) in
          let odd = bit m 0 in
          let m = if half && (below || odd) then mul_add m 1 1 else m in
          let r = scale (to_float m) (drop - t) in
          r))))
;;

(* The parts of a double, from its bytes (little-endian): sign, biased
   exponent, and the fraction's top 27 bits (with the implicit bit) and
   bottom 26. *)
let byte (x : float) i = Char.code (String.unsafe_get (Obj.magic x : string) i)

let parts x =
  let b i = byte x i in
  let negative = b 7 land 0x80 <> 0 in
  let exponent = ((b 7 land 0x7f) lsl 4) lor (b 6 lsr 4) in
  let lo = b 0 lor (b 1 lsl 8) lor (b 2 lsl 16) lor ((b 3 land 3) lsl 24) in
  let hi = (b 3 lsr 2) lor (b 4 lsl 6) lor (b 5 lsl 14) lor ((b 6 land 15) lsl 22) in
  negative, exponent, hi, lo
;;

(* Decimal digits of n >= 0, and back: not string_of_int and int_of_string,
   which are the firmware's own (its C_CALLs to them would go to the host). *)
let digits_of n =
  if n = 0
  then "0"
  else (
    let b = Bytes.create 10 in
    let k = ref 10
    and n = ref n in
    while !n > 0 do
      decr k;
      Bytes.set b !k (Char.chr (48 + (!n mod 10)));
      n := !n / 10
    done;
    Bytes.sub_string b !k (10 - !k))
;;

let int_of_digits s =
  let v = ref 0 in
  String.iter (fun c -> v := (!v * 10) + Char.code c - 48) s;
  !v
;;

(* {1 Decimal digits of a double} *)

(* Decimal big numbers, base 10^4: a * k + c, for k, c < 2^15. *)
let dec_mul_add a k c =
  let n = Array.length a in
  let r = Array.make (n + 2) 0 in
  let carry = ref c in
  for i = 0 to n - 1 do
    let v = (a.(i) * k) + !carry in
    r.(i) <- v mod 10000;
    carry := v / 10000
  done;
  r.(n) <- !carry mod 10000;
  r.(n + 1) <- !carry / 10000;
  normalise r
;;

(* A finite positive double's exact decimal expansion: its digits (no
   leading zeros) and the exponent of the first, d1.d2... * 10^exp. *)
let decimal ~exponent ~hi ~lo =
  let m_hi, e = if exponent = 0 then hi, -1074 else hi lor (1 lsl 26), exponent - 1075 in
  (* m = m_hi * 2^26 + lo, in base 10^4 *)
  let n =
    let a = ref (normalise [| m_hi mod 10000; m_hi / 10000 mod 10000; m_hi / 100000000 |]) in
    a := dec_mul_add !a 8192 0;
    a := dec_mul_add !a 8192 0;
    (* + lo, lo < 2^26: in two parts below 2^15 *)
    let add a v =
      let r = Array.make (Array.length a + 3) 0 in
      Array.blit a 0 r 0 (Array.length a);
      let carry = ref v in
      let i = ref 0 in
      while !carry > 0 do
        let s = r.(!i) + !carry in
        r.(!i) <- s mod 10000;
        carry := s / 10000;
        incr i
      done;
      normalise r
    in
    a := add !a lo;
    if e >= 0
    then (
      for _ = 1 to e / 14 do
        a := dec_mul_add !a 16384 0
      done;
      a := dec_mul_add !a (1 lsl (e mod 14)) 0)
    else (
      let f = -e in
      for _ = 1 to f / 6 do
        a := dec_mul_add !a 15625 0
      done;
      let r = ref 1 in
      for _ = 1 to f mod 6 do
        r := !r * 5
      done;
      a := dec_mul_add !a !r 0);
    !a
  in
  let k = Array.length n in
  let buf = Buffer.create (4 * k) in
  Buffer.add_string buf (digits_of n.(k - 1));
  for i = k - 2 downto 0 do
    let s = digits_of n.(i) in
    Buffer.add_string buf (String.make (4 - String.length s) '0');
    Buffer.add_string buf s
  done;
  let digits = Buffer.contents buf in
  let ten_e = if e < 0 then e else 0 in
  digits, String.length digits - 1 + ten_e
;;

(* Round the digits d1 d2 ... to [keep] of them (keep may be 0 or below:
   then all are dropped), ties to even. The result's digits (no leading
   zeros; "" for zero) and whether a carry made one more. *)
let round_digits digits keep =
  let n = String.length digits in
  if keep >= n
  then digits ^ String.make (keep - n) '0', false
  else if keep < 0
  then "", false
  else (
    let first_dropped = Char.code digits.[keep] - 48 in
    let rest_nonzero =
      let r = ref false in
      for i = keep + 1 to n - 1 do
        if digits.[i] <> '0' then r := true
      done;
      !r
    in
    let last_odd = keep > 0 && (Char.code digits.[keep - 1] - 48) land 1 = 1 in
    let up = first_dropped > 5 || (first_dropped = 5 && (rest_nonzero || last_odd)) in
    let kept = Bytes.of_string (String.sub digits 0 keep) in
    if not up
    then Bytes.to_string kept, false
    else (
      let i = ref (keep - 1) in
      while !i >= 0 && Bytes.get kept !i = '9' do
        Bytes.set kept !i '0';
        decr i
      done;
      if !i >= 0
      then (
        Bytes.set kept !i (Char.chr (Char.code (Bytes.get kept !i) + 1));
        Bytes.to_string kept, false)
      else "1" ^ Bytes.to_string kept, true))
;;

(* {1 caml_format_float} *)

type spec =
  { minus : bool
  ; plus : bool
  ; space : bool
  ; alt : bool
  ; zero : bool
  ; width : int
  ; precision : int option
  ; conv : char
  }

let parse_format fmt =
  let n = String.length fmt in
  let i = ref 1 in
  let minus = ref false
  and plus = ref false
  and space = ref false
  and alt = ref false
  and zero = ref false in
  let continue = ref true in
  while !continue && !i < n do
    (match fmt.[!i] with
     | '-' -> minus := true
     | '+' -> plus := true
     | ' ' -> space := true
     | '#' -> alt := true
     | '0' -> zero := true
     | _ -> continue := false);
    if !continue then incr i
  done;
  let number () =
    let v = ref 0 in
    while !i < n && fmt.[!i] >= '0' && fmt.[!i] <= '9' do
      v := (!v * 10) + Char.code fmt.[!i] - 48;
      incr i
    done;
    !v
  in
  let width = number () in
  let precision =
    if !i < n && fmt.[!i] = '.'
    then (
      incr i;
      Some (number ()))
    else None
  in
  { minus = !minus
  ; plus = !plus
  ; space = !space
  ; alt = !alt
  ; zero = !zero
  ; width
  ; precision
  ; conv = fmt.[n - 1]
  }
;;

(* The digits [d] of an integer (no leading zeros) with [frac] of them after
   the point. *)
let fixed d ~frac ~alt =
  let d = if String.length d <= frac then String.make (frac + 1 - String.length d) '0' ^ d else d in
  let ip = String.length d - frac in
  let int_part = String.sub d 0 ip in
  if frac = 0
  then if alt then int_part ^ "." else int_part
  else int_part ^ "." ^ String.sub d ip frac
;;

let exponent_part ~upper e =
  let s = digits_of (abs e) in
  let s = if String.length s < 2 then "0" ^ s else s in
  (if upper then "E" else "e") ^ (if e < 0 then "-" else "+") ^ s
;;

(* d1.d2... * 10^exp (digits "" for zero) as %e with [p] places. *)
let as_e digits exp ~p ~alt ~upper =
  if digits = ""
  then fixed (String.make (p + 1) '0') ~frac:p ~alt ^ exponent_part ~upper 0
  else (
    let r, carry = round_digits digits (p + 1) in
    let r, exp = if carry then String.sub r 0 (p + 1), exp + 1 else r, exp in
    fixed r ~frac:p ~alt ^ exponent_part ~upper exp)
;;

(* As %f with [p] places. *)
let as_f digits exp ~p ~alt =
  if digits = ""
  then fixed "0" ~frac:p ~alt
  else (
    (* keep the digits down to 10^-p: exp + 1 + p of them *)
    let r, _ = round_digits digits (exp + 1 + p) in
    fixed (if r = "" then "0" else r) ~frac:p ~alt)
;;

let strip_zeros s =
  (* Trailing zeros of the fraction, then the point; not in an exponent. *)
  let mantissa, exponent =
    match String.index_opt s 'e', String.index_opt s 'E' with
    | Some i, _ | None, Some i -> String.sub s 0 i, String.sub s i (String.length s - i)
    | None, None -> s, ""
  in
  if not (String.contains mantissa '.')
  then s
  else (
    let n = ref (String.length mantissa) in
    while mantissa.[!n - 1] = '0' do
      decr n
    done;
    if mantissa.[!n - 1] = '.' then decr n;
    String.sub mantissa 0 !n ^ exponent)
;;

let format fmt x =
  let s = parse_format fmt in
  let upper = s.conv = 'E' || s.conv = 'G' || s.conv = 'F' in
  let negative, exponent, hi, lo = parts x in
  let finite = exponent <> 0x7ff in
  let body =
    if not finite
    then
      if hi land 0x3ffffff = 0 && lo = 0
      then if upper then "INF" else "inf"
      else if upper
      then "NAN"
      else "nan"
    else (
      let digits, exp =
        if exponent = 0 && hi = 0 && lo = 0 then "", 0 else decimal ~exponent ~hi ~lo
      in
      let p = Option.value s.precision ~default:6 in
      match s.conv with
      | 'e' | 'E' -> as_e digits exp ~p ~alt:s.alt ~upper
      | 'f' | 'F' -> as_f digits exp ~p ~alt:s.alt
      | _ ->
        (* g, G *)
        let p = if p = 0 then 1 else p in
        let x =
          if digits = ""
          then 0
          else (
            let _, carry = round_digits digits p in
            if carry then exp + 1 else exp)
        in
        let r =
          if p > x && x >= -4
          then as_f digits exp ~p:(p - 1 - x) ~alt:s.alt
          else if x = p && exp = p - 1
          then
            (* glibc: rounding carried a %f-style number to p + 1 digits;
               it prints %e with the %f-style's places, none. *)
            as_e digits exp ~p:0 ~alt:s.alt ~upper
          else as_e digits exp ~p:(p - 1) ~alt:s.alt ~upper
        in
        if s.alt then r else strip_zeros r)
  in
  let sign = if negative then "-" else if s.plus then "+" else if s.space then " " else "" in
  let len = String.length sign + String.length body in
  if len >= s.width
  then sign ^ body
  else if s.minus
  then sign ^ body ^ String.make (s.width - len) ' '
  else if s.zero && finite
  then sign ^ String.make (s.width - len) '0' ^ body
  else String.make (s.width - len) ' ' ^ sign ^ body
;;

(* {1 caml_float_of_string} *)

let fail () = failwith "float_of_string"
let quiet_nan = Int64.float_of_bits 0x7ff8_0000_0000_0000L
let negative_nan = Int64.float_of_bits 0xfff8_0000_0000_0000L

let hex_digit c =
  match c with
  | '0' .. '9' -> Char.code c - 48
  | 'a' .. 'f' -> Char.code c - 87
  | 'A' .. 'F' -> Char.code c - 55
  | _ -> -1
;;

(* A decimal exponent's digits from [i]: saturating, and where they end
   (None without any). *)
let exponent_digits s i =
  let n = String.length s in
  let j = ref i
  and v = ref 0 in
  while !j < n && s.[!j] >= '0' && s.[!j] <= '9' do
    if !v < 100_000_000 then v := (!v * 10) + Char.code s.[!j] - 48;
    incr j
  done;
  if !j = i then None else Some (!v, !j)
;;

(* runtime/floats.c's caml_float_of_hex, from [i] (after "0x") to the end:
   at most 60 significant bits kept, rounded to odd, converted to a double
   (rounded), then scaled by ldexp (rounded again). *)
let ocaml_hex s i =
  let n = String.length s in
  let m = ref [||]
  and n_bits = ref 0
  and m_bits = ref 0
  and x_bits = ref 0
  and dec_point = ref (-1)
  and exp = ref 0
  and j = ref i in
  while !j < n do
    let c = s.[!j] in
    incr j;
    match c with
    | '.' ->
      if !dec_point >= 0 then fail ();
      dec_point := !n_bits
    | 'p' | 'P' ->
      if !j >= n then fail ();
      (* strtol: spaces, a sign, digits, to the end *)
      let k = ref !j in
      while !k < n && (s.[!k] = ' ' || (s.[!k] >= '\t' && s.[!k] <= '\r')) do
        incr k
      done;
      let negative = !k < n && s.[!k] = '-' in
      if !k < n && (s.[!k] = '-' || s.[!k] = '+') then incr k;
      (match exponent_digits s !k with
       | Some (v, e) when e = n -> exp := if negative then -v else v
       | _ -> fail ());
      j := n
    | c ->
      let d = hex_digit c in
      if d < 0 then fail ();
      n_bits := !n_bits + 4;
      if d = 0 && Array.length !m = 0
      then ()
      else if !m_bits < 60
      then (
        m := mul_add !m 16 d;
        m_bits := !m_bits + 4)
      else (
        if d <> 0 && not (bit !m 0) then m := mul_add !m 1 1;
        x_bits := !x_bits + 4)
  done;
  if !n_bits = 0 then fail ();
  let adj = !x_bits + if !dec_point >= 0 then !dec_point - !n_bits else 0 in
  let exp = !exp + adj in
  (* (double) m: to 53 bits *)
  let m = !m in
  let nb = bit_length m in
  let m, shift =
    if nb <= 53
    then m, 0
    else (
      let drop = nb - 53 in
      let r = shift_right m drop in
      let half = bit m (drop - 1)
      and below = any_below m (drop - 1) in
      (if half && (below || bit r 0) then mul_add r 1 1 else r), drop)
  in
  round_to_float m ~t:(-(shift + exp)) ~sticky:false
;;

(* Decimal digits [d] (a string, leading zeros allowed) * 10^k, rounded. *)
let decimal_value d k =
  (* without leading zeros *)
  let n = String.length d in
  let i = ref 0 in
  while !i < n && d.[!i] = '0' do
    incr i
  done;
  let d = String.sub d !i (n - !i) in
  let n = String.length d in
  if n = 0
  then 0.
  else if n + k > 310
  then infinity
  else if n + k < -325
  then 0.
  else (
    let big = ref [||] in
    let j = ref 0 in
    while !j < n do
      let len = min 4 (n - !j) in
      let chunk = int_of_digits (String.sub d !j len) in
      let p = if len = 4 then 10000 else if len = 3 then 1000 else if len = 2 then 100 else 10 in
      big := mul_add !big p chunk;
      j := !j + len
    done;
    let num = if k >= 0 then (
      let r = ref !big in
      for _ = 1 to k / 4 do r := mul_add !r 10000 0 done;
      for _ = 1 to k mod 4 do r := mul_add !r 10 0 done;
      !r) else !big in
    let den = if k < 0 then pow10 (-k) else of_int 1 in
    (* q = floor(num * 2^t / den) in [2^54, 2^56) *)
    let t = 56 + bit_length den - bit_length num - 1 in
    let num, den = if t >= 0 then shift_left num t, den else num, shift_left den (-t) in
    let rem = ref (shift_right num 56) in
    let q = Array.make 5 0 in
    for b = 55 downto 0 do
      rem := shift_left !rem 1;
      if bit num b then rem := mul_add !rem 1 1;
      if compare_big !rem den >= 0
      then (
        rem := sub !rem den;
        q.(b / bits) <- q.(b / bits) lor (1 lsl (b mod bits)))
    done;
    round_to_float (normalise q) ~t ~sticky:(Array.length !rem > 0))
;;

let lower c = if c >= 'A' && c <= 'Z' then Char.chr (Char.code c + 32) else c

(* strtod's grammar, over all of [s] from [i]: Some value, or None if any
   of it is left. *)
let rec strtod s i =
  let n = String.length s in
  let i = ref i in
  while !i < n && (s.[!i] = ' ' || (s.[!i] >= '\t' && s.[!i] <= '\r')) do
    incr i
  done;
  let negative = !i < n && s.[!i] = '-' in
  if !i < n && (s.[!i] = '-' || s.[!i] = '+') then incr i;
  let rest = String.sub s !i (n - !i) in
  let lrest = String.map lower rest in
  let signed v = if negative then -.v else v in
  if lrest = "inf" || lrest = "infinity"
  then Some (signed infinity)
  else if lrest = "nan"
          || String.length lrest > 4
             && String.sub lrest 0 4 = "nan("
             && lrest.[String.length lrest - 1] = ')'
             && String.for_all
                  (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || c = '_')
                  (String.sub lrest 4 (String.length lrest - 5))
  then Some (if negative then negative_nan else quiet_nan)
  else if String.length lrest >= 3 && lrest.[0] = '0' && lrest.[1] = 'x' && hex_digit lrest.[2] >= 0
          || String.length lrest >= 4 && lrest.[0] = '0' && lrest.[1] = 'x' && lrest.[2] = '.' && hex_digit lrest.[3] >= 0
  then (
    (* glibc's hexadecimal: correctly rounded *)
    match ocaml_hex_exact rest with
    | v -> Some (signed v)
    | exception Failure _ -> None)
  else (
    let digits = Buffer.create 32 in
    let k = ref 0 in
    let j = ref 0 in
    let m = String.length rest in
    let seen = ref false in
    while !j < m && rest.[!j] >= '0' && rest.[!j] <= '9' do
      Buffer.add_char digits rest.[!j];
      seen := true;
      incr j
    done;
    if !j < m && rest.[!j] = '.'
    then (
      incr j;
      while !j < m && rest.[!j] >= '0' && rest.[!j] <= '9' do
        Buffer.add_char digits rest.[!j];
        decr k;
        seen := true;
        incr j
      done);
    if not !seen
    then None
    else (
      if !j < m && (rest.[!j] = 'e' || rest.[!j] = 'E')
      then (
        let e = !j + 1 in
        let neg = e < m && rest.[e] = '-' in
        let e = if e < m && (rest.[e] = '-' || rest.[e] = '+') then e + 1 else e in
        match exponent_digits rest e with
        | Some (v, stop) ->
          k := !k + if neg then -v else v;
          j := stop
        | None -> ());
      if !j <> m then None else Some (signed (decimal_value (Buffer.contents digits) !k))))

(* glibc's strtod for "0x...": the exact value, rounded once. *)
and ocaml_hex_exact rest =
  let n = String.length rest in
  let m = ref [||]
  and frac = ref 0
  and point = ref false
  and j = ref 2 in
  while !j < n && (hex_digit rest.[!j] >= 0 || (rest.[!j] = '.' && not !point)) do
    if rest.[!j] = '.'
    then point := true
    else (
      m := mul_add !m 16 (hex_digit rest.[!j]);
      if !point then frac := !frac + 4);
    incr j
  done;
  let exp =
    if !j < n && (rest.[!j] = 'p' || rest.[!j] = 'P')
    then (
      let e = !j + 1 in
      let neg = e < n && rest.[e] = '-' in
      let e = if e < n && (rest.[e] = '-' || rest.[e] = '+') then e + 1 else e in
      match exponent_digits rest e with
      | Some (v, stop) ->
        j := stop;
        if neg then -v else v
      | None -> 0)
    else 0
  in
  if !j <> n then fail ();
  round_to_float !m ~t:(!frac - exp) ~sticky:false
;;

let of_string s =
  let b = Buffer.create (String.length s) in
  String.iter (fun c -> if c <> '_' then Buffer.add_char b c) s;
  let s = Buffer.contents b in
  if s = "" then fail ();
  let negative = s.[0] = '-' in
  let i = if s.[0] = '-' || s.[0] = '+' then 1 else 0 in
  if String.length s >= i + 2 && s.[i] = '0' && (s.[i + 1] = 'x' || s.[i + 1] = 'X')
  then (
    let v = ocaml_hex s (i + 2) in
    if negative then -.v else v)
  else
    match strtod s 0 with
    | Some v -> v
    | None -> fail ()
;;
