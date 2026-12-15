(* Print the keyboard bytes waiting in the board's FIFO, as hex, and what
   they decode to: for checking the keyboard from the host. *)

open Zinc_board

let () =
  let rec drain acc =
    match Keyboard.byte () with
    | Some b -> drain (b :: acc)
    | None -> List.rev acc
  in
  let bytes = drain [] in
  Printf.printf "%d bytes:" (List.length bytes);
  List.iter (Printf.printf " %02x") bytes;
  print_newline ();
  let chars = List.filter_map Keyboard.decode bytes in
  Printf.printf "decoded: %S\n" (String.of_seq (List.to_seq chars))
;;
