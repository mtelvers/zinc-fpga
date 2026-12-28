(* Graphics's keyboard events on a board alone: the console is stdio (as
   after the boot), key_pressed takes the keyboard raw; a key typed later
   is read; then the keyboard goes back to the line editor. *)
external io_write : int -> int -> unit = "zinc_io_write"
external io_read : int -> int = "zinc_io_read"

let () =
  io_write 0x0103 1;
  let n = ref 0 in
  while not (Graphics.key_pressed ()) do
    incr n
  done;
  let c = Graphics.read_key () in
  Printf.printf "stdio %d, raw %b, key %C, polled %b\n" (io_read 0x0103) !Zinc_keys.raw_for_graphics c (!n > 0)
;;
