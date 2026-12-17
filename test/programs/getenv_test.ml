(* The environment from the image's table: found, not found (None, and
   Not_found raised by the core). *)
let a = Sys.getenv "OCAMLRUNPARAM"
let b = Sys.getenv_opt "ZINC_NOT_SET"
let c = Sys.getenv_opt "OCAMLRUNPARAM"
let d = try Sys.getenv "ZINC_MISSING" with Not_found -> "Not_found"

let () =
  Printf.printf
    "%s %s %s %s\n"
    a
    (match b with None -> "None" | Some s -> s)
    (match c with None -> "None" | Some s -> "Some " ^ s)
    d
;;
