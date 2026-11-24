let h = Hashtbl.create 16
let () = for i = 1 to 100 do Hashtbl.replace h (string_of_int i) i done
let b = Buffer.create 16
let () = Hashtbl.iter (fun k v -> if v mod 25 = 0 then Buffer.add_string b k) h
let () = print_endline (Buffer.contents b)
