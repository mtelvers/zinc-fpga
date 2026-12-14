(* A check of the board's devices that reports to the host: the id
   register, console cells read back, the frame counter moving (the video
   timing runs), and the keyboard FIFO. It leaves a banner on the screen. *)

open Zinc_board

let () =
  Printf.printf "id: %#x\n%!" (Io.read Io.id);
  Console.clear ();
  Console.set_colour Console.yellow;
  Console.output_string "ZINC: OCaml bytecode in hardware\n";
  Console.set_colour Console.light_grey;
  Console.output_string "The console works if you can read this.\n";
  let cells = List.init 4 (fun n -> Io.read (Io.console_cells + n) land 0xFFFF) in
  Printf.printf
    "first cells: %s\n%!"
    (String.concat " " (List.map (Printf.sprintf "%#06x") cells));
  let f0 = Io.read Io.console_frame in
  let t0 = Sys.time () in
  while Sys.time () -. t0 < 1.0 do
    ()
  done;
  let f1 = Io.read Io.console_frame in
  Printf.printf "frames in about a second: %d\n%!" (f1 - f0);
  let rec drain n = if Io.read Io.keyboard <> 0 then drain (n + 1) else n in
  Printf.printf "keyboard bytes waiting: %d\n%!" (drain 0)
;;
