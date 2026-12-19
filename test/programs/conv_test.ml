(* format_int "%d", int_of_string (decimal), Bigarray creation in the
   core; other formats, prefixes and errors from the host. *)
let ints = [ 0; 7; -42; 1000000000; max_int; min_int; 123456 ]
let shown = String.concat " " (List.map string_of_int ints)
let printed =
  Printf.sprintf "%d|%5d|%x|%i|%X|%o|%u|%x|%o|%u|%x" (-17) 42 255 (-1234) 48879 8 (-1) (-1) (-1) 7 0

let parsed =
  List.map
    (fun s -> match int_of_string s with n -> string_of_int n | exception Failure _ -> "F")
    [ "123"; "-45"; "+6"; "1_000"; "1073741823"; "-1073741824"; "1073741824"; "0x1F"; "abc"; ""; "-" ]

let chars = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 5
let () = Bigarray.Array1.fill chars 'z'
let words = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout 3
let () = words.{2} <- 77l
let doubles = Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout 2
let empty = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 0

let () =
  Printf.printf
    "%s\n%s\n%s\n%d %c %d %ld %d %d\n"
    shown
    printed
    (String.concat " " parsed)
    (Bigarray.Array1.dim chars)
    chars.{4}
    (Bigarray.Array1.dim words)
    words.{2}
    (Bigarray.Array1.dim doubles)
    (Bigarray.Array1.dim empty)
;;
