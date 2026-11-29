(* String and Bytes primitives in hardware: bounds-checked get and set
   (out of range goes to the host, which raises), create, copies, and blits
   in both directions, overlapping or not, at every alignment. *)
let () =
  let s = "hello, world" in
  print_char s.[4]; print_char (String.get s 11); print_newline ();
  (try ignore s.[12] with Invalid_argument m -> print_endline m);
  (try ignore s.[-1] with Invalid_argument m -> print_endline m);
  let b = Bytes.create 7 in
  Bytes.fill b 0 7 '.';
  Bytes.set b 0 'A'; Bytes.set b 6 'Z';
  (try Bytes.set b 7 '!' with Invalid_argument m -> print_endline m);
  print_endline (Bytes.to_string b);
  print_int (Bytes.length (Bytes.create 0)); print_int (Bytes.length (Bytes.create 5));
  print_newline ();
  for shift = -5 to 5 do
    let b = Bytes.of_string "0123456789abcdefghij" in
    let src = 6 and len = 7 in
    Bytes.blit b src b (src + shift) len;
    print_endline (Bytes.to_string b)
  done;
  for off = 0 to 4 do
    let d = Bytes.make 12 '-' in
    Bytes.blit_string "ABCDEFG" off d (3 + off) (7 - off);
    print_endline (Bytes.to_string d)
  done;
  print_endline (String.concat "+" ["a"; "bb"; "ccc"; ""; "dddd"]);
  print_endline (Bytes.sub_string (Bytes.of_string "substring") 3 3)
