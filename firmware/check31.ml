(* The firmware under a 32-bit runtime (31-bit ints, as on the core),
   against that runtime's C primitives. *)
external c_format_float : string -> float -> string = "caml_format_float"
external c_float_of_string : string -> float = "caml_float_of_string"
external c_int64_format : string -> int64 -> string = "caml_int64_format"

let st = Random.State.make [| 13 |]
let pick l = List.nth l (Random.State.int st (List.length l))

let random_float () =
  match Random.State.int st 6 with
  | 0 -> Int64.float_of_bits (Random.State.int64 st Int64.max_int)
  | 1 -> -.Int64.float_of_bits (Random.State.int64 st Int64.max_int)
  | 2 -> float (Random.State.int st 2_000_000 - 1_000_000) /. (10. ** float (Random.State.int st 8))
  | 3 -> Int64.float_of_bits (Random.State.int64 st 0x0010_0000_0000_0000L)
  | 4 -> pick [ 0.; -0.; infinity; neg_infinity; nan; -.nan; 0.5; 2.5; 999999.5; 1e21; max_float; min_float; 5e-324; 0.1 ]
  | _ -> float_of_string (Printf.sprintf "%de%d" (Random.State.int st 1000) (Random.State.int st 60 - 30))

let () =
  let wrong = ref 0 and total = ref 0 in
  for _ = 1 to 20_000 do
    let x = random_float () in
    let flags = String.concat "" (List.filter (fun _ -> Random.State.int st 5 = 0) [ "-"; "+"; " "; "#"; "0" ]) in
    let width = if Random.State.bool st then "" else string_of_int (Random.State.int st 30) in
    let prec = pick [ ""; "." ^ string_of_int (Random.State.int st 20); "." ^ string_of_int (Random.State.int st 70) ] in
    let fmt = "%" ^ flags ^ width ^ prec ^ String.make 1 "eEfFgG".[Random.State.int st 6] in
    incr total;
    let want = c_format_float fmt x and got = Fw_float.format fmt x in
    if want <> got then (incr wrong; if !wrong <= 10 then Printf.printf "format %s %h: %S vs C %S\n" fmt x got want)
  done;
  for _ = 1 to 10_000 do
    let x = random_float () in
    let s = match Random.State.int st 4 with
      | 0 -> Printf.sprintf "%.17g" x | 1 -> Printf.sprintf "%h" x
      | 2 -> Printf.sprintf "%.*e" (Random.State.int st 25) x
      | _ -> String.init (1 + Random.State.int st 30) (fun _ -> "0123456789".[Random.State.int st 10]) ^ "e" ^ string_of_int (Random.State.int st 700 - 350) in
    incr total;
    let run f = match f s with v -> Ok (Int64.bits_of_float v) | exception Failure m -> Error m in
    if run c_float_of_string <> run Fw_float.of_string then (incr wrong; if !wrong <= 10 then Printf.printf "of_string %S\n" s)
  done;
  for _ = 1 to 10_000 do
    let v = Random.State.int64 st Int64.max_int in
    let v = if Random.State.bool st then Int64.neg v else v in
    let fmt = "%" ^ pick [ ""; "+"; "-8"; "08"; "#"; ".3" ] ^ pick [ "d"; "u"; "x"; "X"; "o" ] in
    incr total;
    if c_int64_format fmt v <> Fw_int64.format fmt v then (incr wrong; if !wrong <= 10 then Printf.printf "int64 %s %Ld\n" fmt v)
  done;
  Printf.printf "%d checked, %d wrong\n" !total !wrong
