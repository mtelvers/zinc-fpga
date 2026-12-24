(* Bigarray views and blits (Misc.LongString's, the compiler's code
   buffer), in the core. *)
open Bigarray

let show a = String.init (Array1.dim a) (fun i -> Array1.get a i)

let () =
  let a = Array1.create char c_layout 26 in
  for i = 0 to 25 do
    Array1.set a i (Char.chr (97 + i))
  done;
  let s = Array1.sub a 5 10 in
  let s2 = Array1.sub s 2 4 in
  Printf.printf "%s %s %d\n" (show s) (show s2) (Array1.dim s2);
  Array1.set s2 0 'X';
  Printf.printf "%c %s\n" (Array1.get a 7) (show s);
  (* Overlapping, both ways, as memmove. *)
  Array1.blit (Array1.sub a 0 6) (Array1.sub a 2 6);
  print_endline (show a);
  Array1.blit (Array1.sub a 10 6) (Array1.sub a 8 6);
  print_endline (show a);
  let b = Array1.create char c_layout 26 in
  Array1.fill b '.';
  Array1.blit (Array1.sub a 20 6) (Array1.sub b 1 6);
  Array1.blit s2 (Array1.sub b 13 4);
  print_endline (show b);
  let i = Array1.create int32 c_layout 4 in
  let j = Array1.create int32 c_layout 4 in
  for k = 0 to 3 do
    Array1.set i k (Int32.of_int (1000 * k)); Array1.set j k 0l
  done;
  Array1.blit (Array1.sub i 1 3) (Array1.sub j 0 3);
  Printf.printf "%ld %ld %ld %ld\n" (Array1.get j 0) (Array1.get j 1) (Array1.get j 2) (Array1.get j 3);
  (match Array1.sub a 20 10 with
   | _ -> print_endline "no"
   | exception Invalid_argument m -> print_endline m);
  let f = Array1.create char fortran_layout 5 in
  Array1.fill f 'f';
  print_endline (String.init 2 (fun k -> Array1.get (Array1.sub f 2 2) (k + 1)));
  (* Gets in the core: uint8 and char; int8 (signed) the host's. *)
  let u = Array1.create int8_unsigned c_layout 3 in
  let n = Array1.create int8_signed c_layout 3 in
  for k = 0 to 2 do
    Array1.set u k (250 + k);
    Array1.set n k (-k - 1)
  done;
  Printf.printf "%d %d %d %d %d\n" (Array1.get u 0) (Array1.get u 2) (Array1.unsafe_get u 1) (Array1.get n 0) (Array1.get n 2);
  (match Array1.get u 3 with
   | _ -> print_endline "no"
   | exception Invalid_argument m -> print_endline m);
  (match Array1.get u (-1) with
   | _ -> print_endline "no"
   | exception Invalid_argument m -> print_endline m);
  let r = Atomic.make "first" in
  let old = Atomic.exchange r "second" in
  Printf.printf "%s %s\n" old (Atomic.get r)
;;
