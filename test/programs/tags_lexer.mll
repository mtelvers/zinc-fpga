(* For tags_test: bindings whose positions vary, so ocamllex needs memory of
   positions (caml_new_lex_engine). No catch-all: anything else is an empty
   token. *)
rule token = parse
  | [' ' ';']+ { token lexbuf }
  | (['a'-'z']+ as key) ' '* '=' ' '* (['0'-'9']+ as value) { `Pair (key, int_of_string value) }
  | (['a'-'z']+ as word) { `Word word }
  | eof { `Eof }
