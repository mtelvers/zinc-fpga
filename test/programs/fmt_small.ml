(* Float strings by the firmware, a few. *)
let () =
  print_string (string_of_float 1.5);
  print_newline ();
  print_string (string_of_float (float_of_string "2.5e-3"));
  print_newline ()
;;
