(* caml_int64_format, by the firmware (images with firmware). *)
let () =
  List.iter
    (fun x -> Printf.printf "%Ld %Lx %Lu %Lo %08Ld %-6Ld| %s\n" x x x x x x (Int64.to_string x))
    [ 0L; 1L; -1L; 42L; Int64.max_int; Int64.min_int; 123456789012345L; -9876543210L ]
;;
