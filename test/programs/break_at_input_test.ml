(* Ctrl-C while waiting for a line on the console: Sys.Break at once, no
   Return needed; then the read works again. *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  Sys.catch_break true;
  (try ignore (input_char stdin) with
   | Sys.Break -> print_endline "Break while reading");
  print_endline (read_line ())
;;
