(* Polymorphic comparison: the hardware paths and the host fallbacks. *)
type t =
  | A
  | B of int
  | C of string * t

type tree =
  | Leaf
  | Node of tree * int

let rec deep n = if n = 0 then Leaf else Node (deep (n - 1), n)

let pairs : (Obj.t * Obj.t) list =
  [ Obj.repr 1, Obj.repr 2; Obj.repr 5, Obj.repr 5; Obj.repr (-3), Obj.repr 3
  ; Obj.repr "", Obj.repr ""; Obj.repr "abc", Obj.repr "abd"; Obj.repr "abc", Obj.repr "ab"
  ; Obj.repr "abcd", Obj.repr "abcde"; Obj.repr "Hello, ZINC!", Obj.repr "Hello, ZINC?"
  ; Obj.repr "\xff", Obj.repr "\x01"; Obj.repr "same string", Obj.repr "same string"
  ; Obj.repr 1.0, Obj.repr 2.0; Obj.repr (-0.0), Obj.repr 0.0; Obj.repr nan, Obj.repr nan
  ; Obj.repr nan, Obj.repr 1.0; Obj.repr 1.0, Obj.repr nan; Obj.repr (-1.5), Obj.repr (-2.5)
  ; Obj.repr infinity, Obj.repr neg_infinity; Obj.repr [| 1.0; 2.0 |], Obj.repr [| 1.0; 3.0 |]
  ; Obj.repr [| 1.0 |], Obj.repr [| 1.0; 0.0 |]; Obj.repr (1, "x"), Obj.repr (1, "y")
  ; Obj.repr [ 1; 2; 3 ], Obj.repr [ 1; 2; 3 ]; Obj.repr [ 1; 2; 3 ], Obj.repr [ 1; 2 ]
  ; Obj.repr A, Obj.repr (B 0); Obj.repr (B 2), Obj.repr (B 1)
  ; Obj.repr (C ("k", B 1)), Obj.repr (C ("k", B 1)); Obj.repr (C ("k", A)), Obj.repr (B 9)
  ; Obj.repr 10L, Obj.repr 20L; Obj.repr (-1L), Obj.repr 1L; Obj.repr 7l, Obj.repr 7l
  ; Obj.repr (-5n), Obj.repr 5n; Obj.repr 1L, Obj.repr 1l
  ; Obj.repr (deep 100), Obj.repr (deep 100) (* deeper than the hardware stack: host *)
  ]

let () =
  List.iter
    (fun (a, b) ->
      Printf.printf "%d%c" (compare a b) (if a = b then '=' else if a < b then '<' else '>'))
    pairs;
  print_newline ();
  let floats = [ nan; 1.0; -0.0; 0.0 ] in
  List.iter
    (fun x -> List.iter (fun y -> Printf.printf "%b%b%b " (x = y) (x < y) (x >= y)) floats)
    floats;
  print_newline ();
  Printf.printf
    "%d %b %b %d\n"
    (String.compare "apple" "apricot")
    (String.equal "pear" "pear")
    ("a" <> "b")
    (List.length (List.sort compare [ "pear"; "apple"; "fig"; "apple"; "kiwi" ]));
  (* Functions can't be compared: Invalid_argument, from the host. *)
  print_endline (try ignore (compare (fun x -> x) (fun x -> x)); "no" with Invalid_argument m -> m)
;;
