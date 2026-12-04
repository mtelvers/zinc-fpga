(* Int32, Int64 and Nativeint arithmetic in hardware: every operation, with
   the edge cases (min_int / -1, signs of remainders, shifts by 0 .. width,
   overflow, truncating conversions, division by zero). Results are printed
   through the host's format primitive, which isn't under test. *)
let p64 x = print_string (Int64.to_string x); print_char ' '
let p32 x = print_string (Int32.to_string x); print_char ' '
let pn x = print_string (Nativeint.to_string x); print_char ' '
let nl () = print_newline ()

let () =
  let v64 = [ 0L; 1L; -1L; 7L; -7L; 123456789012345L; -98765432109L; Int64.max_int; Int64.min_int; 0x8000_0000L ] in
  List.iter (fun a ->
    List.iter (fun b ->
      p64 (Int64.add a b); p64 (Int64.sub a b); p64 (Int64.mul a b);
      p64 (Int64.logand a b); p64 (Int64.logor a b); p64 (Int64.logxor a b);
      print_int (Int64.compare a b); print_char ' ';
      (try p64 (Int64.div a b); p64 (Int64.rem a b) with Division_by_zero -> print_string "div0 ");
      nl ()) v64;
    p64 (Int64.neg a); print_int (Int64.to_int a); print_char ' ';
    p32 (Int64.to_int32 a); pn (Int64.to_nativeint a);
    List.iter (fun n ->
      p64 (Int64.shift_left a n); p64 (Int64.shift_right a n); p64 (Int64.shift_right_logical a n))
      [ 0; 1; 31; 32; 63 ];
    nl ()) v64;
  let v32 = [ 0l; 1l; -1l; 7l; -7l; 123456789l; -98765l; Int32.max_int; Int32.min_int ] in
  List.iter (fun a ->
    List.iter (fun b ->
      p32 (Int32.add a b); p32 (Int32.sub a b); p32 (Int32.mul a b);
      p32 (Int32.logand a b); p32 (Int32.logor a b); p32 (Int32.logxor a b);
      print_int (Int32.compare a b); print_char ' ';
      (try p32 (Int32.div a b); p32 (Int32.rem a b) with Division_by_zero -> print_string "div0 ");
      nl ()) v32;
    p32 (Int32.neg a); print_int (Int32.to_int a); print_char ' '; p64 (Int64.of_int32 a);
    pn (Nativeint.of_int32 a);
    List.iter (fun n ->
      p32 (Int32.shift_left a n); p32 (Int32.shift_right a n); p32 (Int32.shift_right_logical a n))
      [ 0; 1; 16; 31 ];
    nl ()) v32;
  let vn = [ 0n; 5n; -5n; Nativeint.max_int; Nativeint.min_int ] in
  List.iter (fun a ->
    List.iter (fun b ->
      pn (Nativeint.add a b); pn (Nativeint.mul a b); pn (Nativeint.logxor a b);
      (try pn (Nativeint.div a b); pn (Nativeint.rem a b) with Division_by_zero -> print_string "div0 ");
      print_int (Nativeint.compare a b); nl ()) vn;
    pn (Nativeint.shift_right_logical a 3); p32 (Nativeint.to_int32 a); p64 (Int64.of_nativeint a);
    nl ()) vn;
  List.iter (fun i -> p64 (Int64.of_int i); p32 (Int32.of_int i); pn (Nativeint.of_int i))
    [ 0; 1; -1; max_int; min_int; 0x3FFF_FFFF ];
  nl ()
