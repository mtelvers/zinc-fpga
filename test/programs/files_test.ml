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

(* The image's files and the host's share Unix's numbering: the lowest
   free fd, whoever opened it. *)
external descriptor : in_channel -> int = "caml_channel_descriptor"

let fds =
  let core = open_in "files/b.txt" in
  let host = open_in "files_test.ml" in
  let line = input_line host in
  let core2 = open_in "files/a.txt" in
  let before = [ descriptor core; descriptor host; descriptor core2 ] in
  close_in host;
  let core3 = open_in "files/a.txt" in
  let after = descriptor core3 in
  let s = input_line core3 in
  List.iter close_in [ core; core2; core3 ];
  Printf.sprintf "%s %d %S %S" (String.concat "," (List.map string_of_int before)) after s line
;;

let () =
  Printf.printf
    "%s | %s | %S %S %S %S | %s\n"
    (String.concat " " (List.map string_of_bool exists))
    (String.concat " " (Array.to_list names))
    first
    tail
    again
    a
    fds
;;
