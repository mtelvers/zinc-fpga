(* Weak semantics in the collector: after Gc.full_major, weak slots and
   ephemeron keys whose values are otherwise unreachable are cleared (with
   the ephemeron's data), and those still reachable survive. Everything
   dropped is made in a function that has returned, so no stack slot holds
   it in either runtime. *)
let fill w keep =
  for i = 0 to Weak.length w - 1 do
    let v = String.make 3 (Char.chr (65 + i)) in
    Weak.set w i (Some v);
    if i mod 2 = 0 then keep := v :: !keep
  done
  [@@inline never]

let show w =
  for i = 0 to Weak.length w - 1 do
    print_string (match Weak.get w i with Some x -> x | None -> "---");
    print_char ' '
  done;
  print_newline ()

(* An ephemeron with a fresh key and data, and a weak pointer to the data
   so we can see whether it survives. *)
let make_ephe ~keep_key =
  let k = String.make 2 'k' and d = String.make 2 'd' in
  let wd = Weak.create 1 in
  Weak.set wd 0 (Some d);
  keep_key := Some k;
  Ephemeron.K1.make k d, wd
  [@@inline never]

let alive wd = match Weak.get wd 0 with Some x -> x | None -> "gone"

let () =
  let keep = ref [] in
  let w = Weak.create 8 in
  fill w keep;
  show w;
  Gc.full_major ();
  show w;
  print_int (List.length !keep); print_newline ();
  (* A weak hash set: only the members still referenced survive. *)
  let module H = Weak.Make (struct
      type t = string
      let equal = String.equal
      let hash = Hashtbl.hash
    end) in
  let h = H.create 16 in
  let kept = Array.init 10 (fun i -> H.merge h (string_of_int i)) in
  let add_garbage () = for i = 100 to 199 do ignore (H.merge h (string_of_int i)) done
  [@@inline never] in
  add_garbage ();
  print_int (H.count h); print_char ' ';
  Gc.full_major ();
  print_int (H.count h); print_char ' ';
  print_string kept.(3); print_newline ();
  (* An ephemeron's data goes with its key, and stays while it lives. *)
  let key = ref None in
  let e1, wd1 = make_ephe ~keep_key:key in
  Gc.full_major ();
  print_string (alive wd1); print_char ' ';
  key := None;
  Gc.full_major ();
  print_string (alive wd1); print_newline ();
  (* A chain: e2's data is e3's key, so e3's data lives only through e2's
     live key. *)
  let k2 = String.make 2 'x' in
  let link_key, wd3 =
    (fun () ->
       let k3 = String.make 2 'y' and d3 = String.make 2 'z' in
       let wd = Weak.create 1 in
       Weak.set wd 0 (Some d3);
       let e3 = Ephemeron.K1.make k3 d3 in
       (Ephemeron.K1.make k2 k3, e3), wd)
      ()
  in
  Gc.full_major ();
  print_string (alive wd3); print_char ' ';
  ignore (Sys.opaque_identity (e1, link_key, k2));
  print_newline ()
