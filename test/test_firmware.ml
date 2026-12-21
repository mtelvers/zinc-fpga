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
  [%expect {| |}]
;;
