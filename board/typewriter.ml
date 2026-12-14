(* The console and keyboard on the board: a banner, then what's typed is
   shown, Enter starting a new line and Backspace erasing. *)

open Zinc_board

let () =
  Console.clear ();
  Console.set_colour Console.yellow;
  Console.output_string "ZINC: OCaml bytecode in hardware\n";
  Console.set_colour Console.light_grey;
  Console.output_string
    (Printf.sprintf "id register %#x; type something.\n\n" (Io.read Io.id));
  let rec loop () =
    (match Keyboard.read_char () with
     | '\b' -> Console.erase ()
     | c -> Console.output_char c);
    loop ()
  in
  loop ()
;;
