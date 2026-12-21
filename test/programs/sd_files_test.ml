(* Files on the SD card without a host (firmware/fw_files.ml): written,
   read back by lines, listed, renamed and removed; output on the console. *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  let oc = open_out "notes.txt" in
  output_string oc "first line\nsecond line\n";
  Printf.fprintf oc "%d squared is %d\n" 7 49;
  close_out oc;
  let ic = open_in "notes.txt" in
  let l1 = input_line ic in
  let l2 = input_line ic in
  let l3 = input_line ic in
  (match input_line ic with
   | _ -> print_endline "a fourth line?"
   | exception End_of_file -> ());
  close_in ic;
  List.iter print_endline [ l1; l2; l3 ];
  print_endline (String.concat " " (Array.to_list (Sys.readdir ".")));
  Printf.printf "%b %b\n" (Sys.file_exists "notes.txt") (Sys.file_exists "nope");
  Sys.rename "notes.txt" "renamed.txt";
  Sys.remove "renamed.txt";
  Printf.printf "[%s]\n" (String.concat " " (Array.to_list (Sys.readdir "/")));
  (try ignore (open_in "missing") with
   | Sys_error m -> print_endline m);
  print_endline "done"
;;
