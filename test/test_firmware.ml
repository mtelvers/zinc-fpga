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
