(* The hardware primitives and their host fallbacks. *)
let a = Array.init 10 (fun i -> i * i)
let () = a.(3) <- 100
let total = ref 0
let () = for i = 0 to 9 do total := !total + a.(i) done
let out_of_bounds = try a.(10) with Invalid_argument m -> String.length m
let floats = Array.make 3 1.5
let () = floats.(1) <- 2.5
let float_sum = floats.(0) +. floats.(1) +. floats.(2)
let sorted = List.sort compare [ 5; 3; 9; 1; 7 ]
let comparisons = compare 3 7 + compare 7 3 + compare 4 4
let lengths = String.length "hello" + Bytes.length (Bytes.create 7) + String.length ""

let () =
  Printf.printf
    "%d %d %g %s %d %d\n"
    !total
    out_of_bounds
    float_sum
    (String.concat "," (List.map string_of_int sorted))
    comparisons
    lengths
;;
