(* The standard library's output on the board's console: the stdio register
   set, then print_string, Printf, stderr and flush, which the core does
   instead of the host. *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  print_string "Hello from the console\n";
  Printf.printf "%d %s\n" 42 "ok";
  prerr_endline "to stderr";
  print_char '!';
  flush stdout
;;
