(* caml_hash on every kind of value the hardware handles. *)
type shape =
  | Empty
  | Circle of int
  | Named of string * float

type record = { a : int; b : string; c : float array }

exception Oops of int

let values : Obj.t list =
  [ Obj.repr 0; Obj.repr 1; Obj.repr (-1); Obj.repr max_int; Obj.repr min_int
  ; Obj.repr ""; Obj.repr "a"; Obj.repr "ab"; Obj.repr "abc"; Obj.repr "abcd"
  ; Obj.repr "abcde"; Obj.repr "abcdefghi"; Obj.repr "Hello, ZINC!"
  ; Obj.repr 0.0; Obj.repr (-0.0); Obj.repr 1.5; Obj.repr nan; Obj.repr (-.nan)
  ; Obj.repr infinity; Obj.repr neg_infinity
  ; Obj.repr (1, 2); Obj.repr (1, "two", 3.0); Obj.repr [ 1; 2; 3; 4; 5 ]
  ; Obj.repr Empty; Obj.repr (Circle 3); Obj.repr (Named ("x", 2.5))
  ; Obj.repr { a = 7; b = "bee"; c = [| 1.0; 2.0; nan |] }
  ; Obj.repr [| 1.0; -0.0; 3.25 |]; Obj.repr [| "x"; "y" |]
  ; Obj.repr 42L; Obj.repr (-1L); Obj.repr 0x1234_5678_9ABC_DEF0L
  ; Obj.repr 42l; Obj.repr (-7l); Obj.repr 99n
  ; Obj.repr (Oops 3); Obj.repr Not_found
  ; Obj.repr (List.init 300 (fun i -> i))
  ]

let () =
  List.iter (fun v -> Printf.printf "%d " (Hashtbl.hash v)) values;
  print_newline ();
  (* Small meaningful/total limits stop the traversal early. *)
  List.iter
    (fun v -> Printf.printf "%d " (Hashtbl.hash_param 2 3 v))
    [ Obj.repr [ 1; 2; 3 ]; Obj.repr (1, (2, (3, 4))); Obj.repr [| 1.0; 2.0; 3.0 |] ];
  print_newline ();
  Printf.printf "%d %d\n" (Hashtbl.seeded_hash 17 "seed") (Hashtbl.seeded_hash 0 (1, 2))
;;
