(* Integers to and from strings: caml_format_int, caml_int32_format,
   caml_nativeint_format (by Fw_int64.format, the value widened as C's
   printf sees it), and caml_int_of_string, caml_int32_of_string,
   caml_int64_of_string, caml_nativeint_of_string (runtime/ints.c's
   parse_intnat: a sign, a base prefix 0x 0o 0b or 0u (unsigned), digits
   with underscores, and its overflow checks, in a machine word of
   Sys.word_size bits). Arithmetic in Int64, a word's bits of it. *)

let word = Sys.word_size
let word_mask = if word = 64 then -1L else 0xFFFF_FFFFL
let unsigned_ge a b = Int64.unsigned_compare a b >= 0
let unsigned_gt a b = Int64.unsigned_compare a b > 0

let digit c =
  match c with
  | '0' .. '9' -> Char.code c - 48
  | 'a' .. 'z' -> Char.code c - 87
  | 'A' .. 'Z' -> Char.code c - 55
  | _ -> -1
;;

(* parse_intnat (and caml_int64_of_string's, the same with 64 bits): [width]
   the machine word's bits, [nbits] the result's. *)
let parse ~width ~nbits ~error s =
  let fail () = failwith error in
  let mask = if width = 64 then -1L else Int64.pred (Int64.shift_left 1L width) in
  let n = String.length s in
  let p = ref 0 in
  let sign = if n > 0 && s.[0] = '-' then -1 else 1 in
  if n > 0 && (s.[0] = '-' || s.[0] = '+') then incr p;
  let base = ref 10
  and signed = ref true in
  if !p + 1 < n && s.[!p] = '0'
  then (
    match s.[!p + 1] with
    | 'x' | 'X' ->
      base := 16;
      signed := false;
      p := !p + 2
    | 'o' | 'O' ->
      base := 8;
      signed := false;
      p := !p + 2
    | 'b' | 'B' ->
      base := 2;
      signed := false;
      p := !p + 2
    | 'u' | 'U' ->
      signed := false;
      p := !p + 2
    | _ -> ());
  let base64 = Int64.of_int !base in
  let threshold = Int64.unsigned_div mask base64 in
  let d = if !p < n then digit s.[!p] else -1 in
  if d < 0 || d >= !base then fail ();
  let res = ref (Int64.of_int d) in
  incr p;
  let stop = ref false in
  while (not !stop) && !p < n do
    let c = s.[!p] in
    if c = '_'
    then incr p
    else (
      let d = digit c in
      if d < 0 || d >= !base
      then stop := true
      else (
        if unsigned_gt !res threshold then fail ();
        res := Int64.logand (Int64.add (Int64.mul base64 !res) (Int64.of_int d)) mask;
        if Int64.unsigned_compare !res (Int64.of_int d) < 0 then fail ();
        incr p))
  done;
  if !p <> n then fail ();
  let limit = Int64.shift_left 1L (nbits - 1) in
  if !signed
  then (
    if sign >= 0
    then (if unsigned_ge !res limit then fail ())
    else if unsigned_gt !res limit
    then fail ())
  else if nbits < width && unsigned_ge !res (Int64.shift_left 1L nbits)
  then fail ();
  let r = if sign < 0 then Int64.logand (Int64.neg !res) mask else !res in
  (* sign-extended from the word *)
  if width = 64
  then r
  else Int64.shift_right (Int64.shift_left r (64 - width)) (64 - width)
;;

let int_of_string s =
  Int64.to_int (parse ~width:word ~nbits:(Sys.int_size) ~error:"int_of_string" s)
;;

let int32_of_string s =
  Int64.to_int32 (parse ~width:word ~nbits:32 ~error:"Int32.of_string" s)
;;

let int64_of_string s = parse ~width:64 ~nbits:64 ~error:"Int64.of_string" s

let nativeint_of_string s =
  Int64.to_nativeint (parse ~width:word ~nbits:word ~error:"Nativeint.of_string" s)
;;

(* As C's printf sees a word: unsigned conversions the word's bits. *)
let widen fmt v =
  match fmt.[String.length fmt - 1] with
  | 'u' | 'x' | 'X' | 'o' -> Int64.logand v word_mask
  | _ -> v
;;

(* An int's unsigned conversions see its own bits (Unsigned_long_val: the
   tagged value shifted right), Sys.int_size of them. *)
let int_mask = Int64.pred (Int64.shift_left 1L Sys.int_size)

let format_int fmt (n : int) =
  let v = Int64.of_int n in
  let v =
    match fmt.[String.length fmt - 1] with
    | 'u' | 'x' | 'X' | 'o' -> Int64.logand v int_mask
    | _ -> v
  in
  Fw_int64.format fmt v
;;

let int32_format fmt (n : int32) =
  let v = Int64.of_int32 n in
  let v =
    match fmt.[String.length fmt - 1] with
    | 'u' | 'x' | 'X' | 'o' -> Int64.logand v 0xFFFF_FFFFL
    | _ -> v
  in
  Fw_int64.format fmt v
;;

let nativeint_format fmt (n : nativeint) = Fw_int64.format fmt (widen fmt (Int64.of_nativeint n))
