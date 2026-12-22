(* The toplevel's editor (toplevel/zinc.ml), without a host: a file typed,
   edited, saved to the SD card, then shown. *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  (* the keyboard raw from the start: keys typed early wait for the editor *)
  io_write 0x0103 0;
  Zinc.edit "hello.ml";
  io_write 0x0103 1;
  Zinc.cat "hello.ml";
  Zinc.ls ()
;;
