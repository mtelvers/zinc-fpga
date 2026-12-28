(* The console's bitmap (Io_map's gfx registers): the mode, a fill of the
   whole screen, plots, a rectangle given corners the wrong way round, a
   plot outside (ignored), a fill clipped at the edges; points read back. *)
external io_read : int -> int = "zinc_io_read"
external io_write : int -> int -> unit = "zinc_io_write"

let () = io_write 0x0103 1
let p c x y = (c lsl 17) lor (y lsl 9) lor x
let at x y = (y lsl 9) lor x

let wait () =
  while io_read 0x0114 <> 0 do
    ()
  done
;;

let point x y =
  io_write 0x0112 (at x y);
  io_read 0x0112
;;

let () =
  io_write 0x0110 1;
  Printf.printf "mode %d\n" (io_read 0x0110);
  io_write 0x0113 (at 0 0);
  io_write 0x0114 (p 1 319 199);
  Printf.printf "busy %d\n" (io_read 0x0114);
  wait ();
  Printf.printf "filled %d %d %d\n" (point 0 0) (point 319 199) (point 100 50);
  io_write 0x0111 (p 4 10 20);
  Printf.printf "plot %d %d\n" (point 10 20) (point 11 20);
  io_write 0x0113 (at 7 6);
  io_write 0x0114 (p 9 5 5);
  wait ();
  Printf.printf "rect %d %d %d %d %d\n" (point 5 5) (point 7 6) (point 8 6) (point 7 7) (point 4 5);
  io_write 0x0111 (p 2 400 10);
  Printf.printf "outside %d\n" (point 80 11);
  io_write 0x0113 (at 300 150);
  io_write 0x0114 (p 3 500 255);
  wait ();
  Printf.printf "clipped %d %d %d %d\n" (point 300 150) (point 319 199) (point 299 150) (point 300 149);
  print_endline "done"
;;
