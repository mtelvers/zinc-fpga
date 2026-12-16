(* ocamllex with position memory (caml_new_lex_engine), and the empty token
   it can't match. *)
let rec tokens lb acc =
  match Tags_lexer.token lb with
  | `Eof -> List.rev acc
  | t -> tokens lb (t :: acc)
;;

let pairs = tokens (Lexing.from_string "ab = 12  x=3 ;cd   =  456 word ef=7") []
let empty = try ignore (tokens (Lexing.from_string "ok # no") []); "none" with Failure m -> m

let () =
  List.iter
    (function
      | `Pair (k, v) -> Printf.printf "%s=%d " k v
      | `Word w -> Printf.printf "%s " w
      | `Eof -> ())
    pairs;
  Printf.printf "\nempty: %s\n" empty
;;
