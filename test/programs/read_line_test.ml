(* read_line on the console without a host: the firmware's
   caml_ml_input_scan_line for fd 0 (Io_map.tty_line). *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  let a = read_line () in
  let b = read_line () in
  print_endline ("got [" ^ a ^ "] [" ^ b ^ "]")
;;
