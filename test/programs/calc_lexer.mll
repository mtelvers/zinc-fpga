(* For calc_test: ocamllex output drives caml_new_lex_engine (the [as]
   bindings need its memory of positions). *)
{ open Calc_parser }
rule token = parse
  | [' ' '\t' '\n'] { token lexbuf }
  | (['0'-'9']+ as n) { INT (int_of_string n) }
  | (['a'-'z']+ as id) '=' { LET id }
  | ['a'-'z']+ as id { VAR id }
  | '+' { PLUS } | '-' { MINUS } | '*' { TIMES } | '/' { DIV }
  | '(' { LPAREN } | ')' { RPAREN } | ';' { SEMI }
  | eof { EOF }
