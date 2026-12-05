(* Weak arrays and ephemerons in hardware: create, set, get, check, unset,
   blit (both directions, overlapping), Weak.Make, and ephemerons' keys and
   data. Everything stored is also kept alive, so the reference runtime's
   collector never clears a slot and the results are deterministic. *)
let keep = ref []
let s n = let v = "v" ^ string_of_int n in keep := v :: !keep; v

let show w =
  for i = 0 to Weak.length w - 1 do
    print_string (match Weak.get w i with Some x -> x | None -> "-");
    print_char (if Weak.check w i then '+' else '.')
  done;
  print_newline ()

let () =
  let w = Weak.create 10 in
  show w;
  for i = 0 to 9 do if i mod 3 <> 0 then Weak.set w i (Some (s i)) done;
  show w;
  Weak.set w 4 None;
  show w;
  (match Weak.get_copy w 5 with Some x -> print_endline ("copy " ^ x) | None -> ());
  Weak.blit w 0 w 3 6; show w;
  Weak.blit w 4 w 1 5; show w;
  let w2 = Weak.create 4 in
  Weak.blit w 6 w2 0 4; show w2;
  Weak.fill w 0 3 (Some (s 99)); show w;
  print_int (Weak.length (Weak.create 0)); print_newline ();
  (* A weak hash set. *)
  let module H = Weak.Make (struct
      type t = string
      let equal = String.equal
      let hash = Hashtbl.hash
    end) in
  let h = H.create 16 in
  for i = 1 to 300 do ignore (H.merge h (s (i mod 120))) done;
  print_int (H.count h); print_char ' ';
  print_string (H.find h "v42"); print_char ' ';
  print_string (match H.find_opt h "v500" with Some _ -> "yes" | None -> "no");
  print_newline ();
  (* Ephemerons. *)
  let module E = Ephemeron.K1.Make (struct
      type t = string
      let equal = String.equal
      let hash = Hashtbl.hash
    end) in
  let e = E.create 8 in
  for i = 1 to 50 do E.replace e (s i) (i * i) done;
  E.remove e (List.nth !keep 3);
  print_int (E.length e); print_char ' ';
  print_int (E.find e "v7"); print_char ' ';
  print_string (match E.find_opt e "v1000" with Some _ -> "yes" | None -> "no");
  print_newline ();
  let k = s 7 in
  let eph = Ephemeron.K1.make k 49 in
  print_string (match Ephemeron.K1.query eph k with Some v -> string_of_int v | None -> "-");
  print_newline ()
