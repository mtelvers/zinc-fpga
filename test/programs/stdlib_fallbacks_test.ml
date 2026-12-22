(* Without a host: what the firmware's fallbacks provide (fw_misc, fw_libm,
   fw_extra), as a program uses them. Output on the console; the reference
   runtime's output is the expected one. Maths printed to 15 digits (the
   firmware's elementary functions are within an ulp or two, not always
   glibc's result). *)
external io_write : int -> int -> unit = "zinc_io_write"

let () =
  io_write 0x0103 1;
  Random.init 42;
  let r = List.init 6 (fun _ -> Random.int 1000) in
  print_endline (String.concat " " (List.map string_of_int r));
  Printf.printf "%.3f %b\n" (Random.float 1.0) (Random.bool ());
  Printf.printf "%g %g %g %g %g\n" (floor 2.7) (ceil (-2.5)) (Float.round 2.5) (Float.trunc (-3.9)) (mod_float 10.5 3.0);
  Printf.printf "%.15g %.15g %.15g %.15g %.15g\n" (sin 1.0) (cos 2.0) (exp 1.0) (log 10.0) (atan2 1.0 2.0);
  Printf.printf "%.15g %.15g %.15g\n" (2.0 ** 0.5) (10.0 ** (-2.5)) (Float.cbrt 27.0);
  Printf.printf "%Ld %ld %.1f\n" (Int64.of_float 1e15) (Int32.of_float (-123.9)) (Int64.to_float 123456789012L);
  let b = Bytes.of_string "\x01\x02\x03\x04\x05\x06\x07\x08" in
  Printf.printf "%d %ld %Lx\n" (Bytes.get_uint16_le b 0) (Bytes.get_int32_le b 2) (Bytes.get_int64_le b 0);
  Bytes.set_int32_be b 0 0x41424344l;
  print_endline (Bytes.sub_string b 0 4);
  let fa = Array.make 3 1.5 in
  let fa = Array.append fa [| 2.5; 3.5 |] in
  Printf.printf "%s\n" (String.concat "," (Array.to_list (Array.map string_of_float fa)));
  let fa2 = Array.concat [ fa; Array.sub fa 1 2 ] in
  Printf.printf "%d %g\n" (Array.length fa2) fa2.(6);
  let f = Float.Array.make 4 0.25 in
  Float.Array.set f 2 9.75;
  Printf.printf "%g %d\n" (Float.Array.get f 2) (Float.Array.length f);
  print_endline (Digest.to_hex (Digest.string "The quick brown fox"));
  Printf.printf "%h %h %h\n" 1.0 0.1 (-3.75);
  Printf.printf "gc %b\n" ((Gc.stat ()).Gc.minor_collections >= 0);
  (* compare: what the core leaves to the host (exceptions, deep lists) *)
  Printf.printf "%b %b %d %b\n" (Not_found = Not_found) (Exit = Not_found) (compare (Failure "a") (Failure "b"))
    (List.init 200 (fun i -> i) = List.init 200 (fun i -> i));
  (match compare (fun x -> x) (fun x -> x) with
   | _ -> print_endline "no exception"
   | exception Invalid_argument m -> print_endline m);
  print_endline "done"
;;
