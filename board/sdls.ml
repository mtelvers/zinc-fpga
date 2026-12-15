(* The SD card's FAT32 partition: list the root directory and show the
   start of a file (config.txt unless another is named). *)

open Zinc_board

let () =
  ignore (Sd.init ());
  let fs = Fat.mount () in
  let entries = Fat.list fs in
  Printf.printf "%d entries in /\n" (List.length entries);
  List.iter
    (fun (e : Fat.entry) ->
      if e.directory
      then Printf.printf "  %-40s <dir>\n" (e.name ^ "/")
      else Printf.printf "  %-40s %d\n" e.name e.size)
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
