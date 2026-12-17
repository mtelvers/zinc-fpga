(* caml_realloc_global (the toplevel's, for each phrase's globals), in
   the core: smaller (nothing), then bigger, the program carrying on with
   its globals moved. *)
external realloc_global : int -> unit = "caml_realloc_global"

let () =
  realloc_global 10;
  realloc_global 1000;
  let l = List.init 5 (fun i -> i * 3) in
  Printf.printf "%s\n" (String.concat "," (List.map string_of_int l));
  Gc.full_major ();
  print_endline (String.uppercase_ascii "still here")
;;
