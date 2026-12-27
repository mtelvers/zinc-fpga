(* The firmware's functions natively, against the C runtime's. *)

open! Base

external c_int64_format : string -> int64 -> string = "caml_int64_format"

let%expect_test "caml_int64_format" =
  let st = Random.State.make [| 3 |] in
  let formats =
    List.concat_map [ "d"; "i"; "u"; "x"; "X"; "o" ] ~f:(fun c ->
      List.map
        [ ""; "5"; "-5"; "05"; "+"; " "; "#"; ".3"; "8.3"; "-12.0"; "#08"; "+ 7"; ".0"; "020" ]
        ~f:(fun m -> "%" ^ m ^ c))
  in
  let values =
    [ 0L; 1L; -1L; 42L; -42L; Int64.max_value; Int64.min_value; 255L; 0x7FFF_FFFFL; -0x8000_0000L ]
    @ List.init 300 ~f:(fun _ -> Random.State.int64 st Int64.max_value |> fun x ->
      if Random.State.bool st then x else Int64.neg x)
  in
  let wrong = ref 0
  and total = ref 0 in
  List.iter formats ~f:(fun f ->
    List.iter values ~f:(fun v ->
      Int.incr total;
      let want = c_int64_format f v
      and got = Zinc_firmware.Fw_int64.format f v in
      if not (String.equal want got)
      then (
        Int.incr wrong;
        if !wrong <= 10 then Stdio.printf "%s %Ld: firmware %S, C %S\n" f v got want)));
  Stdio.printf "%d checked, %d wrong\n" !total !wrong;
  [%expect {| 26040 checked, 0 wrong |}]
;;

external c_lex_engine : Lexing.lex_tables -> int -> Lexing.lexbuf -> int = "caml_lex_engine"
external c_new_lex_engine : Lexing.lex_tables -> int -> Lexing.lexbuf -> int
  = "caml_new_lex_engine"

let%expect_test "caml_lex_engine, caml_new_lex_engine" =
  let tables = Lexer_fixture.__ocaml_lex_tables in
  let states = String.length tables.lex_base / 2 in
  let st = Random.State.make [| 5 |] in
  let alphabet = "ab_z09.\"\\(*<-:>\n \t#" in
  let random_input () =
    String.init (Random.State.int st 12) ~f:(fun _ ->
      alphabet.[Random.State.int st (String.length alphabet)])
  in
  (* A lexbuf on [s], its end the end of input or not (a refill due). *)
  let lexbuf s ~eof =
    let b = Lexing.from_string s in
    b.lex_eof_reached <- eof;
    b.lex_mem <- Array.create ~len:16 (-1);
    b
  in
  let snapshot (b : Lexing.lexbuf) result =
    ( result
    , b.lex_curr_pos
    , b.lex_start_pos
    , b.lex_last_pos
    , b.lex_last_action
    , b.lex_eof_reached
    , Array.to_list b.lex_mem )
  in
  let run engine tables state b =
    match engine tables state b with
    | r -> Ok (snapshot b r)
    | exception Failure m -> Error m
  in
  let total = ref 0
  and wrong = ref 0 in
  for _ = 1 to 3000 do
    let s = random_input () in
    let eof = Random.State.bool st in
    let state = Random.State.int st states in
    let state = if Random.State.int st 4 = 0 then -state - 1 else state in
    List.iter
      [ c_lex_engine, Zinc_firmware.Fw_lexing.lex_engine
      ; c_new_lex_engine, Zinc_firmware.Fw_lexing.new_lex_engine
      ]
      ~f:(fun (c, fw) ->
        Int.incr total;
        let want = run c tables state (lexbuf s ~eof)
        and got = run fw tables state (lexbuf s ~eof) in
        if not (Poly.equal want got)
        then (
          Int.incr wrong;
          if !wrong <= 5 then Stdio.printf "%S eof %b state %d differs\n" s eof state))
  done;
  Stdio.printf "%d checked, %d wrong\n" !total !wrong;
  [%expect {| 6000 checked, 0 wrong |}]
;;

external c_format_float : string -> float -> string = "caml_format_float"
external c_float_of_string : string -> float = "caml_float_of_string"

let random_float st =
  match Random.State.int st 6 with
  | 0 -> Int64.float_of_bits (Random.State.int64 st Int64.max_value)
  | 1 -> -.Int64.float_of_bits (Random.State.int64 st Int64.max_value)
  | 2 ->
    Float.of_int (Random.State.int st 2_000_000 - 1_000_000)
    /. Float.of_int (Int.pow 10 (Random.State.int st 8))
  | 3 -> Int64.float_of_bits (Random.State.int64 st 0x0010_0000_0000_0000L) (* subnormal *)
  | 4 ->
    List.nth_exn
      [ 0.; -0.; Float.infinity; Float.neg_infinity; Float.nan; -.Float.nan; 0.5; 1.5; 2.5
      ; 0.125; 9.5; 99.5; 999999.5; 1e21; 1e-5; 0.0001; 123456789.; Float.max_value
      ; Float.min_value; 5e-324; 0.1; 1e100
      ]
      (Random.State.int st 22)
  | _ -> Float.of_string (Printf.sprintf "%de%d" (Random.State.int st 1000) (Random.State.int st 60 - 30))
;;

let%expect_test "caml_format_float" =
  let st = Random.State.make [| 7 |] in
  let total = ref 0
  and wrong = ref 0 in
  for _ = 1 to 60_000 do
    let x = random_float st in
    let flags =
      String.concat
        (List.filter [ "-"; "+"; " "; "#"; "0" ] ~f:(fun _ -> Random.State.int st 5 = 0))
    in
    let width = if Random.State.bool st then "" else Int.to_string (Random.State.int st 30) in
    let precision =
      match Random.State.int st 4 with
      | 0 -> ""
      | 1 -> "." ^ Int.to_string (Random.State.int st 20)
      | 2 -> "." ^ Int.to_string (Random.State.int st 4)
      | _ -> "." ^ Int.to_string (Random.State.int st 70)
    in
    let conv = String.of_char "eEfFgG".[Random.State.int st 6] in
    let fmt = "%" ^ flags ^ width ^ precision ^ conv in
    Int.incr total;
    let want = c_format_float fmt x
    and got = Zinc_firmware.Fw_float.format fmt x in
    if not (String.equal want got)
    then (
      Int.incr wrong;
      if !wrong <= 10 then Stdio.printf "%s %h: firmware %S, C %S\n" fmt x got want)
  done;
  Stdio.printf "%d checked, %d wrong\n" !total !wrong;
  [%expect {| 60000 checked, 0 wrong |}]
;;

let%expect_test "caml_float_of_string" =
  let st = Random.State.make [| 11 |] in
  let fixed =
    [ ""; "_"; "1"; "-1"; "+1"; "1."; ".5"; "."; "e5"; "1e"; "1e+"; "1e5"; "1E-5"; "1_000.5"
    ; "  1.5"; "1.5 "; "--1"; "0x"; "0x1"; "0x1p"; "0x1p3"; "0x1.8p-3"; "-0x.8"; "0X1P+2"
    ; " 0x1p3"; "0x1g"; "0x1.fffffffffffff8p0"; "0x1.fffffffffffff7ffp0"; "0x1p-1074"
    ; "0x1p-1075"; "0x1.8p-1074"; "0x1p1024"; "inf"; "-Infinity"; "infin"; "nan"; "-nan"
    ; "NaN(abc_1)"; "nan("; "1e400"; "1e-400"; "2.4703282292062327e-324"
    ; "2.4703282292062328e-324"; "4.9406564584124654e-324"; "1.7976931348623157e308"
    ; "1.7976931348623158e308"; "1.7976931348623159e308"; "0.1"; "123456789012345678901234567890"
    ; "9007199254740993"; "9007199254740992.5"; "-0"; "-0.0e10"; "0e999999999999"
    ; "1e-999999999999"; "00000.00001"
    ]
  in
  let random () =
    let x = random_float st in
    let s =
      match Random.State.int st 5 with
      | 0 -> Printf.sprintf "%.17g" x
      | 1 -> Printf.sprintf "%.*e" (Random.State.int st 25) x
      | 2 -> Printf.sprintf "%h" x
      | 3 -> Printf.sprintf "%.*f" (Random.State.int st 30) x
      | _ ->
        String.init (1 + Random.State.int st 30) ~f:(fun _ -> "0123456789".[Random.State.int st 10])
        ^ (if Random.State.bool st then "." ^ Int.to_string (Random.State.int st 100000) else "")
        ^ if Random.State.bool st then "e" ^ Int.to_string (Random.State.int st 700 - 350) else ""
    in
    if Random.State.int st 8 = 0
    then (
      let i = Random.State.int st (String.length s + 1) in
      String.sub s ~pos:0 ~len:i ^ "_" ^ String.sub s ~pos:i ~len:(String.length s - i))
    else s
  in
  let total = ref 0
  and wrong = ref 0 in
  let check s =
    Int.incr total;
    let run f =
      match f s with
      | v -> Ok (Int64.bits_of_float v)
      | exception Failure m -> Error m
    in
    let want = run c_float_of_string
    and got = run Zinc_firmware.Fw_float.of_string in
    if not ([%equal: (Int64.t, string) Result.t] want got)
    then (
      Int.incr wrong;
      if !wrong <= 10
      then
        Stdio.printf
          "%S: firmware %s, C %s\n"
          s
          (Sexp.to_string ([%sexp_of: (Int64.Hex.t, string) Result.t] got))
          (Sexp.to_string ([%sexp_of: (Int64.Hex.t, string) Result.t] want)))
  in
  List.iter fixed ~f:check;
  for _ = 1 to 30_000 do
    check (random ())
  done;
  Stdio.printf "%d checked, %d wrong\n" !total !wrong;
  [%expect {| 30056 checked, 0 wrong |}]
;;

(* Fw_files and Fw_fat on a FAT32 image (made by mkfs.vfat: test/fixtures),
   through the primitives as the core calls them. The image afterwards is
   left in fat32-after.img, for fsck.vfat. *)
let%expect_test "files on FAT32" =
  let image = Stdio.In_channel.read_all "fat32.img" |> Bytes.of_string in
  let dev =
    { Zinc_firmware.Fw_fat.read =
        (fun blk b -> Bytes.blit ~src:image ~src_pos:(blk * 512) ~dst:b ~dst_pos:0 ~len:512)
    ; write = (fun blk b -> Bytes.blit ~src:b ~src_pos:0 ~dst:image ~dst_pos:(blk * 512) ~len:512)
    }
  in
  let module F = Zinc_firmware.Fw_files in
  F.use_device dev;
  (* Open_rdonly 0, Open_wronly 1, Open_append 2, Open_creat 3, Open_trunc 4 *)
  let chan fd = Stdlib.Obj.repr (0, fd, true) in
  let try_ f = try f () with Sys_error m -> Stdio.printf "Sys_error %S\n" m in
  let write path ?(flags = [ 1; 3; 4 ]) s =
    let fd = F.sys_open path flags 0o644 in
    F.output (chan fd) (Bytes.of_string s) 0 (String.length s);
    F.close_channel (chan fd)
  in
  let read path =
    let fd = F.sys_open path [ 0 ] 0 in
    let c = chan fd in
    let n = F.size c in
    let b = Bytes.create n in
    let got = F.input c b 0 n in
    F.close_channel c;
    assert (got = n);
    Bytes.to_string b
  in
  let ls path = Stdio.printf "%s: %s\n" path (String.concat ~sep:" " (Array.to_list (F.read_directory path))) in
  write "HELLO.TXT" "hello\n";
  write "a_long_file_name.ml" "let x = 1\nlet y = 2\n";
  let big = String.init 70_000 ~f:(fun i -> Char.of_int_exn (Char.to_int 'a' + (i % 26))) in
  write "big.dat" big;
  write "big.dat" ~flags:[ 1; 2 ] "TAIL";
  F.mkdir "dir" 0o755;
  F.mkdir "dir/sub" 0o755;
  write "dir/sub/inner file.txt" "inner\n";
  for k = 0 to 39 do
    write (Printf.sprintf "dir/file-number-%d.txt" k) (Printf.sprintf "%d\n" k)
  done;
  ls "/";
  Stdio.printf "%S %S %b\n" (read "hello.txt") (read "/a_long_file_name.ml") (String.equal (read "big.dat") (big ^ "TAIL"));
  Stdio.printf "%S %S %d\n" (read "dir/sub/inner file.txt") (read "dir/file-number-39.txt") (Array.length (F.read_directory "dir"));
  (* input_line by scan_line *)
  let fd = F.sys_open "a_long_file_name.ml" [ 0 ] 0 in
  let c = chan fd in
  let line () =
    let n = F.input_scan_line c in
    if n <= 0
    then None
    else (
      let b = Bytes.create n in
      ignore (F.input c b 0 n);
      Some (Bytes.To_string.sub b ~pos:0 ~len:(n - 1)))
  in
  let l1 = line () in
  let l2 = line () in
  let l3 = line () in
  Stdio.print_s [%sexp (l1 : string option), (l2 : string option), (l3 : string option)];
  F.seek c 4;
  Stdio.printf "after seek: %c %d\n" (Char.of_int_exn (F.input_char c)) (F.pos c);
  F.close_channel c;
  F.chdir "dir/sub";
  Stdio.printf "cwd %s, %b %b\n" (F.getcwd ()) (F.file_exists "inner file.txt") (F.file_exists "../file-number-0.txt");
  F.rename "inner file.txt" "../../moved.txt";
  F.chdir "/";
  ls "dir/sub";
  Stdio.printf "%S\n" (read "moved.txt");
  F.remove "moved.txt";
  F.rmdir "dir/sub";
  try_ (fun () -> F.rmdir "dir");
  try_ (fun () -> ignore (F.sys_open "nothing" [ 0 ] 0));
  try_ (fun () -> F.remove "dir");
  try_ (fun () -> F.mkdir "dir" 0);
  Stdio.printf "%b %b %b\n" (F.file_exists "moved.txt") (F.is_directory "dir") (F.is_regular_file "big.dat");
  ls "/";
  Stdio.Out_channel.write_all "fat32-after.img" ~data:(Bytes.to_string image);
  [%expect {|
    /: HELLO.TXT a_long_file_name.ml big.dat dir
    "hello\n" "let x = 1\nlet y = 2\n" true
    "inner\n" "39\n" 41
    (("let x = 1") ("let y = 2") ())
    after seek: x 4
    cwd /dir/sub, true true
    dir/sub:
    "inner\n"
    Sys_error "dir: Directory not empty"
    Sys_error "nothing: No such file or directory"
    Sys_error "dir: Is a directory"
    Sys_error "dir: File exists"
    false true true
    /: HELLO.TXT a_long_file_name.ml big.dat dir
    |}]
;;

(* Fw_misc against the C runtime. *)
external c_floor : float -> float = "caml_floor_float"
external c_ceil : float -> float = "caml_ceil_float"
external c_trunc : float -> float = "caml_trunc_float"
external c_round : float -> float = "caml_round_float"
external c_copysign : float -> float -> float = "caml_copysign_float"
external c_nextafter : float -> float -> float = "caml_nextafter_float"
external c_signbit : float -> bool = "caml_signbit_float"
external c_frexp : float -> float * int = "caml_frexp_float"
external c_ldexp : float -> int -> float = "caml_ldexp_float"
external c_fmod : float -> float -> float = "caml_fmod_float"
external c_modf : float -> float * float = "caml_modf_float"
external c_int64_of_float : float -> int64 = "caml_int64_of_float"
external c_int64_to_float : int64 -> float = "caml_int64_to_float"
external c_int32_to_float : int32 -> float = "caml_int32_to_float"
external c_bytes_get32 : Bytes.t -> int -> int32 = "caml_bytes_get32"
external c_bytes_get64 : Bytes.t -> int -> int64 = "caml_bytes_get64"
external c_bytes_get16 : Bytes.t -> int -> int = "caml_bytes_get16"
external c_int64_bswap : int64 -> int64 = "caml_int64_bswap"
external c_int32_bswap : int32 -> int32 = "caml_int32_bswap"

let%expect_test "Fw_misc" =
  let module M = Zinc_firmware.Fw_misc in
  let st = Random.State.make [| 17 |] in
  let same a b =
    Int64.equal (Int64.bits_of_float a) (Int64.bits_of_float b) || (Float.is_nan a && Float.is_nan b)
  in
  let wrong = ref 0
  and total = ref 0 in
  let check name ok =
    Int.incr total;
    if not ok
    then (
      Int.incr wrong;
      if !wrong <= 12 then Stdio.printf "%s\n" name)
  in
  let specials =
    [ 0.; -0.; 0.5; -0.5; 1.5; -2.5; 0.49999999999999994; 4503599627370495.5; 4503599627370496.;
      Float.infinity; Float.neg_infinity; Float.nan; Float.max_value; Float.min_value; 5e-324;
      -5e-324; 1e300; 9.2e18; -9.3e18; 2147483647.9; -2147483648.5 ]
  in
  let random_float () =
    match Random.State.int st 4 with
    | 0 -> List.nth_exn specials (Random.State.int st (List.length specials))
    | 1 -> Int64.float_of_bits (Random.State.int64 st Int64.max_value) *. (if Random.State.bool st then 1. else -1.)
    | 2 -> Random.State.float st 2000. -. 1000.
    | _ -> Int64.float_of_bits (Random.State.int64 st 0x0010_0000_0000_0000L)
  in
  for _ = 1 to 20_000 do
    let x = random_float ()
    and y = random_float () in
    let f1 name c m = check (Printf.sprintf "%s %h" name x) (same (c x) (m x)) in
    f1 "floor" c_floor M.floor;
    f1 "ceil" c_ceil M.ceil;
    f1 "trunc" c_trunc M.trunc;
    f1 "round" c_round M.round;
    check (Printf.sprintf "copysign %h %h" x y) (same (c_copysign x y) (M.copysign x y));
    check (Printf.sprintf "nextafter %h %h" x y) (same (c_nextafter x y) (M.nextafter x y));
    check (Printf.sprintf "signbit %h" x) (Bool.equal (c_signbit x) (M.signbit x));
    (let a, b = c_frexp x
     and a', b' = M.frexp x in
     check (Printf.sprintf "frexp %h" x) (same a a' && b = b'));
    let n = Random.State.int st 2200 - 1100 in
    check (Printf.sprintf "ldexp %h %d" x n) (same (c_ldexp x n) (M.ldexp x n));
    let y' = if Random.State.bool st then y else Random.State.float st 10. +. 0.001 in
    check (Printf.sprintf "fmod %h %h" x y') (same (c_fmod x y') (M.fmod x y'));
    (let a, b = c_modf x
     and a', b' = M.modf x in
     check (Printf.sprintf "modf %h" x) (same a a' && same b b'));
    if Float.is_finite x && Float.(abs x < 9.2e18)
    then check (Printf.sprintf "int64_of_float %h" x) (Int64.equal (c_int64_of_float x) (M.int64_of_float x));
    let v = Random.State.int64 st Int64.max_value in
    let v = if Random.State.bool st then Int64.neg v else Int64.shift_right v (Random.State.int st 63) in
    check (Printf.sprintf "int64_to_float %Ld" v) (same (c_int64_to_float v) (M.int64_to_float v));
    let i32 = Random.State.int32 st Int32.max_value in
    check "int32_to_float" (same (c_int32_to_float i32) (M.int32_to_float i32));
    check "bswap" (Int64.equal (c_int64_bswap v) (M.int64_bswap v) && Int32.equal (c_int32_bswap i32) (M.int32_bswap i32));
    let b = Bytes.init 12 ~f:(fun _ -> Char.of_int_exn (Random.State.int st 256)) in
    let i = Random.State.int st 5 in
    check "bytes get" (c_bytes_get16 b i = M.b16 b i && Int32.equal (c_bytes_get32 b i) (M.b32 b i) && Int64.equal (c_bytes_get64 b i) (M.b64 b i))
  done;
  (* Arrays of floats and others *)
  let fa = Stdlib.Obj.repr [| 1.5; 2.5; 3.5 |] in
  let ia = Stdlib.Obj.repr [| 1; 2; 3 |] in
  let floats (a : Stdlib.Obj.t) : float array = Stdlib.Obj.obj a in
  let ints (a : Stdlib.Obj.t) : int array = Stdlib.Obj.obj a in
  Stdio.print_s
    [%sexp
      (floats (M.append fa fa) : float array)
    , (ints (M.append ia ia) : int array)
    , (floats (M.concat [ fa; M.sub fa 1 2 ]) : float array)
    , (floats (M.make 2 (Stdlib.Obj.repr 7.25)) : float array)
    , (Stdlib.Obj.obj (M.get fa 2) : float)
    , (floats (M.of_uniform_array (Stdlib.Obj.repr [| Stdlib.Obj.repr 1.0; Stdlib.Obj.repr 2.0 |])) : float array)];
  M.set fa 0 (Stdlib.Obj.repr 9.75);
  M.blit fa 0 fa 1 2;
  Stdio.print_s [%sexp (floats fa : float array)];
  Stdio.printf "%d checked, %d wrong\n" !total !wrong;
  [%expect {|
    ((1.5 2.5 3.5 1.5 2.5 3.5) (1 2 3 1 2 3) (1.5 2.5 3.5 2.5 3.5) (7.25 7.25)
     3.5 (1 2))
    (9.75 9.75 2.5)
    315611 checked, 0 wrong
    |}]
;;

let%expect_test "the firmware's table: as many entries as Primitive.Firmware's" =
  let text = Stdio.In_channel.read_all "../firmware/fw_entries.ml" in
  let n =
    List.length (String.substr_index_all text ~may_overlap:false ~pattern:"Obj.repr Fw_")
    + List.length (String.substr_index_all text ~may_overlap:false ~pattern:"Obj.repr random_seed")
  in
  Stdio.printf "%d %d\n" n Zinc_isa.Primitive.Firmware.count;
  [%expect {| 204 204 |}]
;;

(* Fw_libm against glibc: the worst error in ulps of each function. *)
let%expect_test "Fw_libm" =
  let module L = Zinc_firmware.Fw_libm in
  let st = Random.State.make [| 23 |] in
  let ulps a b =
    if Float.is_nan a && Float.is_nan b
    then 0.
    else if Float.is_nan a || Float.is_nan b
    then Float.infinity
    else if Float.equal a b
    then 0.
    else (
      let u = Float.abs (Float.one_ulp `Up (Float.abs b) -. Float.abs b) in
      Float.abs (a -. b) /. u)
  in
  let arg kind =
    match Random.State.int st 5 with
    | 0 -> Random.State.float st 2. -. 1.
    | 1 -> (Random.State.float st 20. -. 10.) *. kind
    | 2 -> Float.of_string (Printf.sprintf "%de%d" (Random.State.int st 1000) (Random.State.int st 40 - 20))
    | 3 -> Int64.float_of_bits (Random.State.int64 st Int64.max_value) *. (if Random.State.bool st then 1. else -1.)
    | _ -> List.nth_exn [ 0.; -0.; 1.; -1.; 0.5; 2.; 10.; 1000.; 1e-300; 1e300; Float.infinity; Float.neg_infinity; Float.nan; 1e22; 3.14159; 710.; -745. ] (Random.State.int st 17)
  in
  let report name f g ?(kind = 1.) () =
    let worst = ref 0.
    and at = ref 0. in
    for _ = 1 to 20_000 do
      let x = arg kind in
      let e = ulps (f x) (g x) in
      if Float.(e > !worst)
      then (
        worst := e;
        at := x)
    done;
    Stdio.printf "%-6s %.2f ulps (at %h)\n" name !worst !at
  in
  report "exp" L.exp Stdlib.Float.exp ~kind:70. ();
  report "log" L.log Stdlib.Float.log ();
  report "log10" L.log10 Stdlib.Float.log10 ();
  report "log2" L.log2 Stdlib.Float.log2 ();
  report "log1p" L.log1p Stdlib.Float.log1p ();
  report "expm1" L.expm1 Stdlib.Float.expm1 ~kind:70. ();
  report "exp2" L.exp2 Stdlib.Float.exp2 ~kind:100. ();
  report "sin" L.sin Stdlib.Float.sin ~kind:1e8 ();
  report "cos" L.cos Stdlib.Float.cos ~kind:1e8 ();
  report "tan" L.tan Stdlib.Float.tan ~kind:1e8 ();
  report "asin" L.asin Stdlib.Float.asin ();
  report "acos" L.acos Stdlib.Float.acos ();
  report "atan" L.atan Stdlib.Float.atan ();
  report "sinh" L.sinh Stdlib.Float.sinh ~kind:70. ();
  report "cosh" L.cosh Stdlib.Float.cosh ~kind:70. ();
  report "tanh" L.tanh Stdlib.Float.tanh ();
  report "asinh" L.asinh Stdlib.Float.asinh ();
  report "acosh" L.acosh Stdlib.Float.acosh ();
  report "atanh" L.atanh Stdlib.Float.atanh ();
  report "cbrt" L.cbrt Stdlib.Float.cbrt ();
  let worst2 name f g =
    let worst = ref 0.
    and at = ref (0., 0.) in
    for _ = 1 to 20_000 do
      let x = arg 1.
      and y = arg 1. in
      let e = ulps (f x y) (g x y) in
      if Float.(e > !worst)
      then (
        worst := e;
        at := x, y)
    done;
    Stdio.printf "%-6s %.2f ulps (at %h, %h)\n" name !worst (fst !at) (snd !at)
  in
  worst2 "atan2" L.atan2 Stdlib.Float.atan2;
  worst2 "hypot" L.hypot Stdlib.Float.hypot;
  worst2 "pow" L.pow Stdlib.Float.pow;
  Stdio.print_s
    [%sexp
      (L.log10 1000. : float)
    , (L.log2 8. : float)
    , (L.exp 1. : float)
    , (L.sin 1e22 : float)
    , (L.pow (-8.) (1. /. 3.) : float)
    , (L.pow 2. 0.5 : float)
    , (L.cbrt 27. : float)];
  [%expect {|
    exp    1.00 ulps (at 0x1.2f0fd0e275432p+9)
    log    1.00 ulps (at 0x1.72157d063cc74p-1)
    log10  2.00 ulps (at 0x1.286179a9b5544p-1)
    log2   1.00 ulps (at 0x1.b120f64c3f91p-1)
    log1p  1.00 ulps (at 0x1.b5cb8bc8babc6p-1)
    expm1  1.00 ulps (at 0x1p+0)
    exp2   1.00 ulps (at -0x1.9f71187a8acfp+8)
    sin    1.00 ulps (at -0x1.33e07e379132p+28)
    cos    1.00 ulps (at -0x1.f216499a29a22p+28)
    tan    2.00 ulps (at 0x1.7e54dd0e45578p-1)
    asin   2.00 ulps (at -0x1.d4aecd472757ap-2)
    acos   1.00 ulps (at -0x1.37e49d80baae7p-997)
    atan   1.00 ulps (at -0x1.c274818e5310fp+2)
    sinh   2.00 ulps (at 0x1.d95fe08d0608cp-2)
    cosh   1.00 ulps (at -0x1.0a95e017dccf7p+8)
    tanh   3.00 ulps (at 0x1.09ba5e353f7cfp-1)
    asinh  1.00 ulps (at 0x1.560085e9b11fp+0)
    acosh  1.00 ulps (at 0x1.77d65f19c8e18p+0)
    atanh  1.00 ulps (at 0x1p-1)
    cbrt   3.00 ulps (at 0x1.4e04e194935c1p-974)
    atan2  1.00 ulps (at -0x1.634a2fefed84p-7, 0x1.2bcep+18)
    hypot  1.00 ulps (at 0x1.0681e36e0a03ep+3, 0x1.921f9f01b866ep+1)
    pow    1.00 ulps (at 0x1.1b6e1c6a4acap-2, 0x1.4aa893cc52e2p-3)
    (3 3 2.7182818284590451 -0.85220084976718879 NAN 1.4142135623730951 3)
    |}]
;;

external c_hexstring : float -> int -> char -> string = "caml_hexstring_of_float"

let%expect_test "Fw_extra: MD5 and %h against C" =
  let module E = Zinc_firmware.Fw_extra in
  let st = Random.State.make [| 29 |] in
  let wrong = ref 0
  and total = ref 0 in
  for n = 0 to 300 do
    let s = String.init n ~f:(fun _ -> Char.of_int_exn (Random.State.int st 256)) in
    Int.incr total;
    if not (String.equal (Stdlib.Digest.string s) (E.md5_string s 0 n))
    then (
      Int.incr wrong;
      if !wrong <= 3 then Stdio.printf "md5 of %d bytes\n" n)
  done;
  for _ = 1 to 20_000 do
    let x =
      match Random.State.int st 3 with
      | 0 -> Int64.float_of_bits (Random.State.int64 st Int64.max_value)
      | 1 -> Int64.float_of_bits (Random.State.int64 st 0x0010_0000_0000_0000L)
      | _ -> List.nth_exn [ 0.; -0.; 1.; -1.5; Float.infinity; Float.neg_infinity; Float.nan; 0.1; 1e300 ] (Random.State.int st 9)
    in
    let prec = Random.State.int st 16 - 2 in
    let style = List.nth_exn [ '-'; '+'; ' ' ] (Random.State.int st 3) in
    Int.incr total;
    let want = c_hexstring x prec style
    and got = E.hexstring_of_float x prec (Char.to_int style) in
    if not (String.equal want got)
    then (
      Int.incr wrong;
      if !wrong <= 5 then Stdio.printf "%h %d %c: %S vs C %S\n" x prec style got want)
  done;
  Stdio.printf "%d checked, %d wrong\n" !total !wrong;
  [%expect {| 20301 checked, 0 wrong |}]
;;

external c_compare : Stdlib.Obj.t -> Stdlib.Obj.t -> int = "caml_compare"
external c_equal : Stdlib.Obj.t -> Stdlib.Obj.t -> bool = "caml_equal"
external c_lessthan : Stdlib.Obj.t -> Stdlib.Obj.t -> bool = "caml_lessthan"

let%expect_test "Fw_compare against C" =
  let module C = Zinc_firmware.Fw_compare in
  let st = Random.State.make [| 31 |] in
  let rec value depth : Stdlib.Obj.t =
    match Random.State.int st (if depth > 3 then 4 else 8) with
    | 0 -> Stdlib.Obj.repr (Random.State.int st 5 - 2)
    | 1 -> Stdlib.Obj.repr (List.nth_exn [ 0.; -0.; 1.5; Float.nan; Float.infinity ] (Random.State.int st 5))
    | 2 -> Stdlib.Obj.repr (List.nth_exn [ ""; "a"; "ab"; "b" ] (Random.State.int st 4))
    | 3 -> Stdlib.Obj.repr (List.nth_exn [ Stdlib.Not_found; Stdlib.Exit; Stdlib.Not_found; Failure "x" ] (Random.State.int st 4))
    | 4 -> Stdlib.Obj.repr (value (depth + 1), value (depth + 1))
    | 5 -> Stdlib.Obj.repr [| 1.5; Float.nan |]
    | 6 -> Stdlib.Obj.repr (List.init (Random.State.int st 100) ~f:(fun i -> i % 3))
    | _ -> Stdlib.Obj.repr (Some (value (depth + 1)))
  in
  let wrong = ref 0
  and total = ref 0 in
  for _ = 1 to 20_000 do
    let a = value 0 in
    let b = if Random.State.int st 4 = 0 then a else value 0 in
    Int.incr total;
    if not
         (Int.equal (Int.compare (c_compare a b) 0) (Int.compare (C.compare a b) 0)
          && Bool.equal (c_equal a b) (C.equal a b)
          && Bool.equal (c_lessthan a b) (C.lessthan a b))
    then Int.incr wrong
  done;
  let raises f = match f () with _ -> "no" | exception Invalid_argument m -> m in
  Stdio.printf
    "%d checked, %d wrong; %s; %s\n"
    !total
    !wrong
    (raises (fun () -> C.compare (Stdlib.Obj.repr (fun x -> x + 1)) (Stdlib.Obj.repr (fun x -> x + 2))))
    (raises (fun () -> C.equal (Stdlib.Obj.repr (lazy 1)) (Stdlib.Obj.repr (lazy 1))));
  [%expect {| 20000 checked, 0 wrong; compare: functional value; no |}]
;;

let%expect_test "Fw_intern: input_value against Marshal" =
  let st = Random.State.make [| 7 |] in
  let shared = "shared" in
  let rec value depth : Stdlib.Obj.t =
    match Random.State.int st (if depth > 3 then 6 else 11) with
    | 0 -> Stdlib.Obj.repr (List.nth_exn [ 0; 63; 64; -1; 1000; -70000; 1_000_000_000 ] (Random.State.int st 7))
    | 1 -> Stdlib.Obj.repr (List.nth_exn [ 0.; -0.; 1.5; 1e100; Float.infinity ] (Random.State.int st 5))
    | 2 -> Stdlib.Obj.repr (List.nth_exn [ ""; "a"; String.make 40 'x'; String.make 300 'y' ] (Random.State.int st 4))
    | 3 -> Stdlib.Obj.repr (List.nth_exn [ -1L; 0xFFFF_FFFF_FFFF_FFFEL; Stdlib.Int64.max_int ] (Random.State.int st 3))
    | 4 -> Stdlib.Obj.repr (List.nth_exn [ -2l; Stdlib.Int32.min_int; 123l ] (Random.State.int st 3))
    | 5 -> Stdlib.Obj.repr [| 1.5; -2.0 |]
    | 6 -> Stdlib.Obj.repr (value (depth + 1), value (depth + 1))
    | 7 -> Stdlib.Obj.repr (shared, [ shared ])
    | 8 -> Stdlib.Obj.repr (List.init (Random.State.int st 300) ~f:(fun i -> i))
    | 9 -> Stdlib.Obj.repr (Array.init (Random.State.int st 20) ~f:(fun _ -> Some (value (depth + 1))))
    | _ -> Stdlib.Obj.repr (Some (value (depth + 1)))
  in
  let same = ref 0 in
  for _ = 1 to 2000 do
    let v = value 0 in
    let w =
      Zinc_firmware.Fw_intern.input_value_from_bytes
        (Bytes.of_string (Stdlib.Marshal.to_string v []))
        0
    in
    if Stdlib.compare v w = 0 then Int.incr same
  done;
  Stdio.printf "%d of 2000 the same\n" !same;
  [%expect {| 2000 of 2000 the same |}]
;;

let%expect_test "Fw_extern: output_value against Marshal, byte for byte" =
  let module Native_raw = struct
    (* A real int (not the pointer itself, which the collector would
       follow from the table). *)
    let address (v : Stdlib.Obj.t) : int = (Stdlib.Obj.magic v : int) lsr 1
    let blit v ofs dst at n = Stdlib.Bytes.unsafe_blit (Stdlib.Obj.obj v : Bytes.t) ofs dst at n
    let ops x = Stdlib.Obj.field (Stdlib.Obj.repr x) 0

    let custom_kind v =
      let o = Stdlib.Obj.field v 0 in
      if phys_equal o (ops 0L)
      then `Int64
      else if phys_equal o (ops 0l)
      then `Int32
      else if phys_equal o (ops 0n)
      then `Nativeint
      else `Other
    ;;

    let custom_data = 8
  end
  in
  let module E = Zinc_firmware.Fw_extern.Make (Native_raw) in
  let st = Random.State.make [| 11 |] in
  let shared = "shared" in
  let rec value depth : Stdlib.Obj.t =
    match Random.State.int st (if depth > 3 then 7 else 12) with
    | 0 -> Stdlib.Obj.repr (List.nth_exn [ 0; 63; 64; -1; -129; 1000; -70000; 1_000_000_000; 1 lsl 40 ] (Random.State.int st 9))
    | 1 -> Stdlib.Obj.repr (List.nth_exn [ 0.; -0.; 1.5; 1e100; Float.infinity ] (Random.State.int st 5))
    | 2 -> Stdlib.Obj.repr (List.nth_exn [ ""; "a"; String.make 40 'x'; String.make 300 'y' ] (Random.State.int st 4))
    | 3 -> Stdlib.Obj.repr (List.nth_exn [ -1L; 0xFFFF_FFFF_FFFF_FFFEL; Stdlib.Int64.max_int ] (Random.State.int st 3))
    | 4 -> Stdlib.Obj.repr (List.nth_exn [ -2l; Stdlib.Int32.min_int; 123l ] (Random.State.int st 3))
    | 5 -> Stdlib.Obj.repr [| 1.5; -2.0 |]
    | 6 -> Stdlib.Obj.repr (List.nth_exn [ 7n; -1n ] (Random.State.int st 2))
    | 7 -> Stdlib.Obj.repr (value (depth + 1), value (depth + 1))
    | 8 -> Stdlib.Obj.repr (shared, [ shared ], shared)
    | 9 -> Stdlib.Obj.repr (List.init (Random.State.int st 3000) ~f:(fun i -> i))
    | 10 -> Stdlib.Obj.repr (Array.init (Random.State.int st 30) ~f:(fun _ -> Some (value (depth + 1))))
    | _ -> Stdlib.Obj.repr (Some (value (depth + 1)), `Tag 3)
  in
  let same = ref 0
  and same_unshared = ref 0 in
  for _ = 1 to 1000 do
    let v = value 0 in
    Stdlib.Gc.full_major ();
    let ours = Bytes.to_string (E.marshal v) in
    if String.equal ours (Stdlib.Marshal.to_string v []) then Int.incr same;
    let ours = Bytes.to_string (E.marshal ~sharing:false v) in
    if String.equal ours (Stdlib.Marshal.to_string v [ No_sharing ]) then Int.incr same_unshared
  done;
  Stdio.printf "%d and %d of 1000 the same\n" !same !same_unshared;
  [%expect {| 1000 and 1000 of 1000 the same |}]
;;
