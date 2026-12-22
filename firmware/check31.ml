(* The firmware under a 32-bit runtime (31-bit ints, as on the core),
   against that runtime's C primitives. *)
external c_format_float : string -> float -> string = "caml_format_float"
external c_float_of_string : string -> float = "caml_float_of_string"
external c_int64_format : string -> int64 -> string = "caml_int64_format"
external c_format_int : string -> int -> string = "caml_format_int"
external c_int32_format : string -> int32 -> string = "caml_int32_format"
external c_nativeint_format : string -> nativeint -> string = "caml_nativeint_format"
external c_int_of_string : string -> int = "caml_int_of_string"
external c_int32_of_string : string -> int32 = "caml_int32_of_string"
external c_int64_of_string : string -> int64 = "caml_int64_of_string"
external c_nativeint_of_string : string -> nativeint = "caml_nativeint_of_string"
external c_floor : float -> float = "caml_floor_float"
external c_round : float -> float = "caml_round_float"
external c_nextafter : float -> float -> float = "caml_nextafter_float"
external c_frexp : float -> float * int = "caml_frexp_float"
external c_ldexp : float -> int -> float = "caml_ldexp_float"
external c_fmod : float -> float -> float = "caml_fmod_float"
external c_int64_of_float : float -> int64 = "caml_int64_of_float"
external c_int64_to_float : int64 -> float = "caml_int64_to_float"
external c_int32_of_float : float -> int32 = "caml_int32_of_float"
external c_bytes_get64 : Bytes.t -> int -> int64 = "caml_bytes_get64"
external c_bytes_get32 : Bytes.t -> int -> int32 = "caml_bytes_get32"
external c_int64_bswap : int64 -> int64 = "caml_int64_bswap"



let st = Random.State.make [| 13 |]
let pick l = List.nth l (Random.State.int st (List.length l))

(* A random integer's string, often near a limit, often malformed. *)
let random_int_string () =
  let digits base n =
    let set = match base with 16 -> "0123456789abcdefABCDEF_" | 8 -> "01234567_" | 2 -> "01_" | _ -> "0123456789_" in
    let set = if Random.State.int st 10 = 0 then "0123456789abcdefgxz_" else set in
    String.init n (fun _ -> set.[Random.State.int st (String.length set)]) in
  let sign = pick [ ""; ""; "-"; "+" ] in
  let prefix, base = pick [ "", 10; "", 10; "0x", 16; "0X", 16; "0o", 8; "0b", 2; "0u", 10 ] in
  let body = match Random.State.int st 4 with
    | 0 -> pick [ "2147483647"; "2147483648"; "4294967295"; "4294967296"; "1073741823"; "1073741824"; "9223372036854775807"; "9223372036854775808"; "18446744073709551615"; "18446744073709551616"; "ffffffff"; "7fffffff"; "80000000"; "3fffffff"; "40000000"; "ffffffffffffffff"; "8000000000000000" ]
    | 1 -> digits base (1 + Random.State.int st 25)
    | 2 -> pick [ ""; "_"; "1_"; "_1"; "1x"; " 1"; "1 "; "z" ]
    | _ -> string_of_int (Random.State.int st 1_000_000) in
  sign ^ prefix ^ body

let random_float () =
  match Random.State.int st 6 with
  | 0 -> Int64.float_of_bits (Random.State.int64 st Int64.max_int)
  | 1 -> -.Int64.float_of_bits (Random.State.int64 st Int64.max_int)
  | 2 -> float (Random.State.int st 2_000_000 - 1_000_000) /. (10. ** float (Random.State.int st 8))
  | 3 -> Int64.float_of_bits (Random.State.int64 st 0x0010_0000_0000_0000L)
  | 4 -> pick [ 0.; -0.; infinity; neg_infinity; nan; -.nan; 0.5; 2.5; 999999.5; 1e21; max_float; min_float; 5e-324; 0.1 ]
  | _ -> float_of_string (Printf.sprintf "%de%d" (Random.State.int st 1000) (Random.State.int st 60 - 30))

let () =
  let wrong = ref 0 and total = ref 0 in
  for _ = 1 to 20_000 do
    let x = random_float () in
    let flags = String.concat "" (List.filter (fun _ -> Random.State.int st 5 = 0) [ "-"; "+"; " "; "#"; "0" ]) in
    let width = if Random.State.bool st then "" else string_of_int (Random.State.int st 30) in
    let prec = pick [ ""; "." ^ string_of_int (Random.State.int st 20); "." ^ string_of_int (Random.State.int st 70) ] in
    let fmt = "%" ^ flags ^ width ^ prec ^ String.make 1 "eEfFgG".[Random.State.int st 6] in
    incr total;
    let want = c_format_float fmt x and got = Fw_float.format fmt x in
    if want <> got then (incr wrong; if !wrong <= 10 then Printf.printf "format %s %h: %S vs C %S\n" fmt x got want)
  done;
  for _ = 1 to 10_000 do
    let x = random_float () in
    let s = match Random.State.int st 4 with
      | 0 -> Printf.sprintf "%.17g" x | 1 -> Printf.sprintf "%h" x
      | 2 -> Printf.sprintf "%.*e" (Random.State.int st 25) x
      | _ -> String.init (1 + Random.State.int st 30) (fun _ -> "0123456789".[Random.State.int st 10]) ^ "e" ^ string_of_int (Random.State.int st 700 - 350) in
    incr total;
    let run f = match f s with v -> Ok (Int64.bits_of_float v) | exception Failure m -> Error m in
    if run c_float_of_string <> run Fw_float.of_string then (incr wrong; if !wrong <= 10 then Printf.printf "of_string %S\n" s)
  done;
  for _ = 1 to 10_000 do
    let v = Random.State.int64 st Int64.max_int in
    let v = if Random.State.bool st then Int64.neg v else v in
    let fmt = "%" ^ pick [ ""; "+"; "-8"; "08"; "#"; ".3" ] ^ pick [ "d"; "u"; "x"; "X"; "o" ] in
    incr total;
    if c_int64_format fmt v <> Fw_int64.format fmt v then (incr wrong; if !wrong <= 10 then Printf.printf "int64 %s %Ld\n" fmt v)
  done;
  for _ = 1 to 20_000 do
    let s = random_int_string () in
    let run f = match f s with v -> Ok v | exception Failure m -> Error m in
    let check name a b = incr total; if a <> b then (incr wrong; if !wrong <= 10 then Printf.printf "%s %S\n" name s) in
    check "int_of_string" (run c_int_of_string) (run Fw_ints.int_of_string);
    check "int32_of_string" (run (fun s -> Int32.to_int (c_int32_of_string s))) (run (fun s -> Int32.to_int (Fw_ints.int32_of_string s)));
    check "int64_of_string" (run (fun s -> Int64.to_string (c_int64_of_string s))) (run (fun s -> Int64.to_string (Fw_ints.int64_of_string s)));
    check "nativeint_of_string" (run (fun s -> Nativeint.to_string (c_nativeint_of_string s))) (run (fun s -> Nativeint.to_string (Fw_ints.nativeint_of_string s)))
  done;
  for _ = 1 to 10_000 do
    let n = pick [ Random.State.bits st; - (Random.State.bits st); max_int; min_int; 0; -1; Random.State.int st 100 - 50 ] in
    let fmt = "%" ^ pick [ ""; "+"; "-8"; "08"; "#"; ".3"; " "; "#12" ] ^ pick [ "d"; "i"; "u"; "x"; "X"; "o" ] in
    let check name a b = incr total; if a <> b then (incr wrong; if !wrong <= 10 then Printf.printf "%s %s %d: %S vs C %S\n" name fmt n b a) in
    check "format_int" (c_format_int fmt n) (Fw_ints.format_int fmt n);
    let i32 = Int32.of_int n in
    check "int32_format" (c_int32_format fmt i32) (Fw_ints.int32_format fmt i32);
    let ni = Nativeint.of_int n in
    check "nativeint_format" (c_nativeint_format fmt ni) (Fw_ints.nativeint_format fmt ni)
  done;
  let same a b = Int64.bits_of_float a = Int64.bits_of_float b || (a <> a && b <> b) in
  for _ = 1 to 10_000 do
    let x = random_float () and y = random_float () in
    let check name ok = incr total; if not ok then (incr wrong; if !wrong <= 10 then Printf.printf "%s %h %h\n" name x y) in
    check "floor" (same (c_floor x) (Fw_misc.floor x));
    check "round" (same (c_round x) (Fw_misc.round x));
    check "nextafter" (same (c_nextafter x y) (Fw_misc.nextafter x y));
    check "frexp" (c_frexp x = Fw_misc.frexp x || x <> x);
    let n = Random.State.int st 2200 - 1100 in
    check "ldexp" (same (c_ldexp x n) (Fw_misc.ldexp x n));
    let y' = if Random.State.bool st then y else Random.State.float st 10. +. 0.001 in
    check "fmod" (same (c_fmod x y') (Fw_misc.fmod x y'));
    if x = x && abs_float x < 9.2e18 then check "int64_of_float" (c_int64_of_float x = Fw_misc.int64_of_float x);
    if x = x && abs_float x < 2.1e9 then check "int32_of_float" (c_int32_of_float x = Fw_misc.int32_of_float x);
    let v = Random.State.int64 st Int64.max_int in
    let v = if Random.State.bool st then Int64.neg v else Int64.shift_right v (Random.State.int st 63) in
    check "int64_to_float" (same (c_int64_to_float v) (Fw_misc.int64_to_float v));
    check "bswap" (c_int64_bswap v = Fw_misc.int64_bswap v);
    let b = Bytes.init 12 (fun _ -> Char.chr (Random.State.int st 256)) in
    let i = Random.State.int st 5 in
    check "bytes" (c_bytes_get64 b i = Fw_misc.b64 b i && c_bytes_get32 b i = Fw_misc.b32 b i)
  done;
  (* Fw_libm: within 2 ulps of this runtime's C library *)
  let ulps a b =
    if a <> a && b <> b then 0. else if a = b then 0. else
    abs_float (a -. b) /. abs_float (Float.succ (abs_float b) -. abs_float b) in
  let libm = [ Fw_libm.sin, sin; Fw_libm.cos, cos; Fw_libm.tan, tan; Fw_libm.exp, exp; Fw_libm.log, log;
               Fw_libm.atan, atan; Fw_libm.log10, log10; Fw_libm.expm1, expm1; Fw_libm.log1p, log1p; Fw_libm.cbrt, Float.cbrt ] in
  for _ = 1 to 5_000 do
    let x = random_float () in
    List.iteri (fun k (f, g) ->
      incr total;
      if ulps (f x) (g x) > 2.0 then (incr wrong; if !wrong <= 10 then Printf.printf "libm %d %h: %h vs C %h\n" k x (f x) (g x))) libm;
    let y = Random.State.float st 20. -. 10. in
    incr total;
    if ulps (Fw_libm.pow (abs_float x) y) (abs_float x ** y) > 2.0 then (incr wrong; if !wrong <= 10 then Printf.printf "pow %h %h\n" x y)
  done;
  let fa = Obj.repr [| 1.5; 2.5; 3.5 |] in
  incr total;
  if (Obj.obj (Fw_misc.append fa fa) : float array) <> [| 1.5; 2.5; 3.5; 1.5; 2.5; 3.5 |] then incr wrong;
  Printf.printf "%d checked, %d wrong\n" !total !wrong
