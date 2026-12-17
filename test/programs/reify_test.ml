(* caml_reify_bytecode (the toplevel's, for each phrase), on hand-assembled
   code: C_CALLs renumbered through the program's PRIM table (one the core
   implements, one only the host does), a SWITCH and a CLOSUREREC (whose
   lengths depend on their operands), and the closure run. *)
open Bigarray

external reify :
  (char, int8_unsigned_elt, c_layout) Array1.t -> bytes array -> string option -> Obj.t * Obj.t
  = "caml_reify_bytecode"

external sections : unit -> Obj.t = "caml_dynlink_get_bytecode_sections"
external float_of_string : string -> float = "caml_float_of_string"
external obj_tag : Obj.t -> int = "caml_obj_tag"

let prim name =
  let rec find k = function
    | [] -> failwith name
    | n :: rest -> if String.equal n name then k else find (k + 1) rest
  in
  find 0 (Obj.obj (Obj.field (sections ()) 2) : string list)
;;

let code words =
  let a = Array1.create char c_layout (4 * Array.length words) in
  Array.iteri
    (fun k w ->
      for b = 0 to 3 do
        Array1.set a ((4 * k) + b) (Char.chr ((w lsr (8 * b)) land 0xFF))
      done)
    words;
  a
;;

let run words arg =
  let _, closure = reify (code words) [||] None in
  (Obj.obj closure : Obj.t -> Obj.t) arg
;;

let () =
  (* ACC0; C_CALL1 float_of_string *)
  let f = run [| 0; 93; prim "caml_float_of_string" |] (Obj.repr "2.5") in
  Printf.printf "%g\n" (Obj.obj f : float);
  (* ACC0; C_CALL1 obj_tag; SWITCH 3 consts (table at 5): 8, 12, 16 *)
  let switch =
    [| 0; 93; prim "caml_obj_tag"; 87; 3; 3; 7; 11
     ; 103; 10; 40; 1 (* 8: CONSTINT 10; RETURN 1 *)
     ; 103; 20; 40; 1 (* 12: CONSTINT 20; RETURN 1 *)
     ; 44; 1; 0; 5 (* 16: CLOSUREREC 1 function, no variables, at 19 + 5 *)
     ; 103; 30; 40; 2 (* 20: CONSTINT 30; RETURN 2 *)
     ; 99; 40; 1 (* 24: CONST0; RETURN 1, the function *)
    |]
  in
  List.iter
    (fun v -> Printf.printf "%d " (Obj.obj (run switch v) : int))
    [ Obj.repr (1, 2); Obj.new_block 1 1; Obj.new_block 2 1 ];
  print_newline ();
  ignore (float_of_string "1", obj_tag (Obj.repr 1))
;;
