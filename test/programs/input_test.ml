(* The console's keyboard as stdin: a line read with input_char (edited
   with Backspace), and the next with input, which returns what's there. *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  let rec line acc = match input_char stdin with '\n' -> acc | c -> line (acc ^ String.make 1 c) in
  let first = line "" in
  let buf = Bytes.create 10 in
  let n = input stdin buf 0 10 in
  Printf.printf "first %S; then %d bytes %S\n" first n (Bytes.sub_string buf 0 n)
;;
