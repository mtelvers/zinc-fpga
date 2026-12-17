(* Float arithmetic, conversions and comparisons in the core (printing is
   the host's). *)
let xs = [ 0.; -0.; 1.5; -2.25; 1e300; 1e-310; Float.infinity; Float.nan; 3. ]

let () =
  let sum = ref 0. in
  List.iter
    (fun a ->
      List.iter
        (fun b ->
          let r = [ a +. b; a -. b; a *. b; a /. b ] in
          List.iter (fun r -> sum := !sum +. (if Float.is_nan r then 0. else r)) r;
          Printf.printf "%b%b%b%b%b%b %d|"
            (a = b) (a <> b) (a < b) (a <= b) (a > b) (a >= b) (compare a b))
        xs;
      print_newline ())
    xs;
  Printf.printf "%h\n" !sum;
  Printf.printf "%h %h %h\n" (-. 2.5) (Float.abs (-3.)) (float_of_int (-123456789));
  Printf.printf "%d %d %d %d\n" (int_of_float 3.99) (int_of_float (-3.99)) (truncate 1e9)
    (int_of_float 0.5);
  let rec loop k acc = if k = 0 then acc else loop (k - 1) (acc *. 1.0001 +. 0.5) in
  Printf.printf "%h\n" (loop 1000 1.);
  Printf.printf "%h %h\n" (1. /. 3.) (2. ** 0.5 *. 2. ** 0.5);
  List.iter (fun x -> Printf.printf "%d " (Obj.magic (classify_float x) : int)) xs;
  List.iter (fun x -> Printf.printf "%h " (sqrt x)) (2. :: -1. :: 1e-310 :: xs);
  print_newline ()
;;
