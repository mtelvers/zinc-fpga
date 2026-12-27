(* The SD card's FAT32 partition: list the root directory, and the
   directories in it, with the files' times; and show the start of a file
   (config.txt unless another is named). *)

open Zinc_board

let () =
  ignore (Sd.init ());
  let fs = Fat.mount () in
  let entries = Fat.list fs in
  Printf.printf "%d entries in /\n" (List.length entries);
  let show indent (e : Fat.entry) =
    Printf.printf
      "%s%-40s %8s  %s\n"
      indent
      (if e.directory then e.name ^ "/" else e.name)
      (if e.directory then "<dir>" else string_of_int e.size)
      (Fat.string_of_written e.written)
  in
  List.iter
    (fun (e : Fat.entry) ->
      show "  " e;
      if e.directory then List.iter (show "    ") (Fat.list ~cluster:e.cluster fs))
    entries;
  let name = if Array.length Sys.argv > 1 then Sys.argv.(1) else "config.txt" in
  let t0 = Sys.time () in
  match Fat.read_file fs name with
  | None -> Printf.printf "%s: not found\n" name
  | Some s ->
    let t = Sys.time () -. t0 in
    Printf.printf "\n%s: %d bytes, read in %.2f s; it starts:\n" name (String.length s) t;
    print_string (String.sub s 0 (min 400 (String.length s)));
    print_newline ()
;;
