(* The image's files: exists, readdir, open, read and close, in the core. *)
let exists = List.map Sys.file_exists [ "files/a.txt"; "files"; "files/nope" ]
let names = Sys.readdir "files"
let () = Array.sort compare names
let ic = open_in "files/b.txt"
let first = really_input_string ic 4
let rec rest acc = match input_char ic with c -> rest (acc ^ String.make 1 c) | exception End_of_file -> acc
let tail = rest ""
let () = close_in ic
let again = In_channel.with_open_bin "files/b.txt" (fun ic -> really_input_string ic 3)
let a = In_channel.with_open_bin "files/a.txt" (fun ic -> really_input_string ic 6)

let () =
  Printf.printf
    "%s | %s | %S %S %S %S\n"
    (String.concat " " (List.map string_of_bool exists))
    (String.concat " " (Array.to_list names))
    first
    tail
    again
    a
;;
