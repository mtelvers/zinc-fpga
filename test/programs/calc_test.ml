(* The parser and lexer engines (caml_parse_engine, caml_new_lex_engine),
   which the toplevel's own parser and lexer use. *)
let run s =
  match Calc_parser.main Calc_lexer.token (Lexing.from_string s) with
  | results -> List.iter (fun n -> print_int n; print_char ' ') results; print_newline ()
  | exception Parsing.Parse_error -> print_endline "parse error"

let () =
  run "1 + 2 * 3; (1 + 2) * 3; -4 / 2;";
  run "x= 6 * 7; x; y= x - 2; y * 2; z;";
  run "1 + ; 2;";
  run "((((5))));"
