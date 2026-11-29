/* For calc_test: ocamlyacc output drives caml_parse_engine. */
%{
let env = Hashtbl.create 8
%}
%token <int> INT
%token <string> VAR LET
%token PLUS MINUS TIMES DIV LPAREN RPAREN SEMI EOF
%left PLUS MINUS
%left TIMES DIV
%nonassoc UMINUS
%start main
%type <int list> main
%%
main:
  | stmts EOF { List.rev $1 }
;
stmts:
  | /* empty */ { [] }
  | stmts stmt SEMI { match $2 with Some v -> v :: $1 | None -> $1 }
;
stmt:
  | LET expr { Hashtbl.replace env $1 $2; None }
  | expr { Some $1 }
;
expr:
  | INT { $1 }
  | VAR { try Hashtbl.find env $1 with Not_found -> 0 }
  | expr PLUS expr { $1 + $3 }
  | expr MINUS expr { $1 - $3 }
  | expr TIMES expr { $1 * $3 }
  | expr DIV expr { $1 / $3 }
  | MINUS expr %prec UMINUS { - $2 }
  | LPAREN expr RPAREN { $2 }
;
