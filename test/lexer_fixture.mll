(* Tables for test_firmware: both lexer engines, against the C runtime's. *)
rule token = parse
  | [' ' '\t' '\n']+ { 0 }
  | ['a'-'z' '_']+ as id { ignore id; 1 }
  | (['0'-'9']+ as i) ('.' (['0'-'9']* as frac))? { ignore (i, frac); 2 }
  | "(*" { 3 }
  | '"' ([^ '"' '\\']* as s) ('\\' (_ as e))? '"' { ignore (s, e); 4 }
  | "<-" | "->" | ":=" | "::" { 7 }
  | eof { 5 }
  | _ { 6 }
