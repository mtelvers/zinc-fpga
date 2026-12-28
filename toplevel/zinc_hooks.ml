(* The toplevel's own: before it reads the next phrase, the keyboard goes
   back to the console's line editor if Graphics took it raw (key_pressed,
   read_key, wait_next_event), and what was typed meanwhile is dropped. *)

let () =
  let read = !Toploop.read_interactive_input in
  Toploop.read_interactive_input
  := fun prompt buffer len ->
       if !Zinc_keys.raw_for_graphics
       then (
         Zinc_keys.drop ();
         Zinc_keys.raw_for_graphics := false;
         Zinc_keys.io_write Zinc_keys.stdio 1);
       read prompt buffer len
;;
