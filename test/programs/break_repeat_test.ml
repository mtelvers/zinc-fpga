(* Ctrl-C held down (a key's repeats): a loop broken, then reads broken,
   while the last Break is still being handled, as the toplevel does. *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  Sys.catch_break true;
  for i = 1 to 5 do
    try
      if i = 1
      then
        while true do
          ()
        done
      else ignore (input_char stdin)
    with
    | Sys.Break -> Printf.printf "Interrupted %d\n%!" i
  done;
  print_endline "done"
;;
