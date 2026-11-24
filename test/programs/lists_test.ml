let l = List.init 100 (fun i -> i * i)
let () = print_int (List.fold_left ( + ) 0 (List.filter (fun x -> x mod 2 = 0) l))
let a = Array.of_list (List.rev l)
let () = Array.sort compare a
let s = String.concat "," (List.map string_of_int [1; 2; 3])
let () = print_endline (String.uppercase_ascii s ^ string_of_int a.(99))
