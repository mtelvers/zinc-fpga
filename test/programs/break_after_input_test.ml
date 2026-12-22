(* Ctrl-C after a line has been read from the console, as the toplevel
   reads (input_char to the newline), then a loop. *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  Sys.catch_break true;
  let rec read () = if input_char stdin <> '\n' then read () in
  read ();
  print_endline "read";
  (try
     while true do
       ()
     done
   with
   | Sys.Break -> print_endline "Break");
  print_endline "done"
;;
