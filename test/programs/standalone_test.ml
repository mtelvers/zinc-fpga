(* Without a host: a primitive only the host has raises Failure, which a
   handler catches; output on the console. *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  (match Sys.opaque_identity (sin 1.0) with
   | _ -> print_endline "sin returned"
   | exception Failure m -> print_endline ("Failure: " ^ m));
  (match Sys.getcwd () with
   | _ -> print_endline "getcwd returned"
   | exception e -> print_endline (Printexc.to_string e));
  (try raise Not_found with Not_found -> print_endline "Not_found still matches");
  print_endline "done"
;;
