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
  print_newline ();
  List.iter
    (fun s ->
      match float_of_string s with
      | x -> Printf.printf "%s=%h " s x
      | exception Failure _ -> Printf.printf "%s=! " s)
    [ "1.5"; "-0.0"; "+2.25"; "1e10"; "2.5e-3"; "1_000.25"; "0.1"; "123456789012345"
    ; "0.000123456789012345"; "1234567890123456"; "1e23"; "1e22"; "1e-22"; "3."; ".5"; "0e500"
    ; "1e"; "abc"; "-"; "."; "nan"; "0x1p3"; "4.9e-324"; "1E+2"; "00012.50" ];
  print_newline ();
  List.iter
    (fun x ->
      Printf.printf "%s %s %s %s %g|" (string_of_float x) (Printf.sprintf "%.15g" x)
        (Printf.sprintf "%.17g" x) (Printf.sprintf "%.1g" x) x)
    (0.1 :: 3.70833333333333348 :: 1e15 :: 1e-5 :: 123.456 :: -2.5 :: 1e22 :: xs);
  print_newline ();
  Printf.printf "%.3f %5.2g %e\n" 3.14159 2.5 1234.5;
  List.iter
    (fun (x, y) -> Printf.printf "%h " (x ** y))
    [ 2., 10.; 1.5, 3.; -2., 3.; -2., 4.; 10., -2.; 0.1, 5.; 3., 0.; Float.nan, 0.; 1.0001, 64.
    ; 7.25, -13.; 2., 1. ];
  print_newline ();
  List.iter
    (fun x -> Printf.printf "%f %.2f %.0f %e %.3e %.10f|" x x x x x x)
    [ 3.14159; -2.5; 0.125; 9.96; 1e15; 0.001; 1e-7; 123456.789; 0.; -0.; 0.006; -0.004; 0.5
    ; Float.infinity; Float.neg_infinity; Float.nan; -.Float.nan ];
  print_newline ();
  print_newline ()
;;
