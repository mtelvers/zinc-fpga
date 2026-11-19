(* An exception with no handler stops the program. *)
external raise : exn -> 'a = "%raise"

exception Boom of int

let x = 42
let () = raise (Boom x)
let never = 1
