(* input_value from one of the image's files, in the core. *)
let () =
  let ic = open_in_bin "data/data.bin" in
  let ( (a, b, c, d, e, f, g, h, i, j)
      , (s0, s1, s2, s3)
      , (l1, l2, sh1, sh2, opt)
      , (fl, fa, i32, i64, nat)
      , arr ) =
    (input_value ic
      : (int * int * int * int * int * int * int * int * int * int)
        * (string * string * string * string)
        * (int list * int list * string * string * [ `A | `B of int ] list option option)
        * (float * float array * int32 * int64 * nativeint)
        * int array)
  in
  let second : string = input_value ic in
  close_in ic;
  Printf.printf "%d %d %d %d %d %d %d %d %d %d\n" a b c d e f g h i j;
  Printf.printf "%S %S %d %d %c\n" s0 s1 (String.length s2) (String.length s3) s3.[299];
  Printf.printf
    "%s %b %b %s\n"
    (String.concat "," (List.map string_of_int l1))
    (l1 == l2)
    (sh1 == sh2)
    (match opt with Some (Some [ `A; `B n ]) -> "AB" ^ string_of_int n | _ -> "?");
  Printf.printf "%g %g %g %g %ld %Ld %nd\n" fl fa.(0) fa.(1) fa.(2) i32 i64 nat;
  Printf.printf "%d %d %s\n" (Array.length arr) arr.(11) second
;;
