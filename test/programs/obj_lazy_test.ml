(* Obj.new_block, and lazy values (CamlinternalLazy's tag updates), in the
   core. *)
let () =
  let b = Obj.new_block 0 3 in
  Printf.printf "%d %d %b\n" (Obj.tag b) (Obj.size b) (Obj.field b 1 == Obj.repr ());
  let f = Obj.new_block Obj.double_array_tag 2 in
  Printf.printf "%d %d\n" (Obj.tag f) (Obj.size f);
  let e = Obj.new_block 7 0 in
  Printf.printf "%d %d\n" (Obj.tag e) (Obj.size e);
  (match Obj.new_block Obj.custom_tag 1 with
   | _ -> print_endline "custom?"
   | exception Invalid_argument m -> print_endline m);
  let n = ref 0 in
  let l = lazy (incr n; !n * 10) in
  Printf.printf "%d %d %d\n" (Lazy.force l) (Lazy.force l) !n;
  let rec r = lazy (Lazy.force r + 1) in
  (match Lazy.force r with
   | _ -> print_endline "no"
   | exception Lazy.Undefined -> print_endline "undefined");
  let x = lazy (failwith "boom") in
  (match Lazy.force x with
   | _ -> ()
   | exception Failure m -> print_endline m);
  (match Lazy.force x with
   | _ -> ()
   | exception Failure m -> print_endline ("again " ^ m));
  Printf.printf "%b\n" (Lazy.is_val (Lazy.from_val 3))
;;
