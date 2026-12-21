(* Ctrl-C (the core's interrupt input) with Sys.catch_break: Sys.Break out
   of a loop, then out of a recursion; output on the console. *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  Sys.catch_break true;
  (try
     while true do
       ()
     done
   with
   | Sys.Break -> print_endline "Break out of a loop");
  (try
     let rec f n = if n < 0 then n else f (n + 1) in
     ignore (Sys.opaque_identity (f 0))
   with
   | Sys.Break -> print_endline "Break out of a recursion");
  print_endline "done"
;;
