(* The FPU against the host's doubles (x86-64: SSE, correctly rounded,
   x86's NaNs): special values in every pairing, random bit patterns
   (NaNs, subnormals) and random ordinary numbers, and int conversions. *)

open! Base
open Hardcaml
open Zinc_fpga
module Sim = Cyclesim.With_interface (Fpu.I) (Fpu.O)

let sim = lazy (Sim.create Fpu.create)

let run op a b =
  let sim = Lazy.force sim in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs sim in
  i.op := Bits.of_int ~width:3 op;
  i.a := Bits.of_int64 ~width:64 a;
  i.b := Bits.of_int64 ~width:64 b;
  i.start := Bits.vdd;
  Cyclesim.cycle sim;
  i.start := Bits.gnd;
  let rec wait n =
    if n > 1000 then failwith "FPU: no answer";
    if Bits.to_bool !(o.done_)
    then Bits.to_int64 !(o.result)
    else (
      Cyclesim.cycle sim;
      wait (n + 1))
  in
  wait 0
;;

(* What x86 gives: a NaN operand quieted (the first), else the default NaN
   for an invalid operation. *)
let expected op a b =
  let fa = Int64.float_of_bits a
  and fb = Int64.float_of_bits b in
  let quiet x = Int64.(x lor shift_left 1L 51) in
  if op = Fpu.Op.sqrt && Float.is_nan fa
  then quiet a
  else if op <= Fpu.Op.div && (Float.is_nan fa || Float.is_nan fb)
  then quiet (if Float.is_nan fa then a else b)
  else (
    let r =
      match op with
      | 0 -> fa +. fb
      | 1 -> fa -. fb
      | 2 -> fa *. fb
      | 3 -> fa /. fb
      | _ -> Float.sqrt fa
    in
    if Float.is_nan r then Fpu.default_nan else Int64.bits_of_float r)
;;

let specials =
  [ 0.; -0.; 1.; -1.; 0.5; 2.; 3.; 1e-310; -1e-310; 4.9e-324; 2.2250738585072014e-308
  ; 1.7976931348623157e308; -1.7976931348623157e308; Float.infinity; Float.neg_infinity
  ; Float.nan; 0.1; 1e16; 123456.789; Float.of_int (1 lsl 52) +. 1.
  ]
  |> List.map ~f:Int64.bits_of_float
;;

let random_float st =
  match Random.State.int st 3 with
  | 0 -> Random.State.int64 st Int64.max_value |> fun x -> if Random.State.bool st then Int64.neg x else x
  | 1 ->
    (* Ordinary magnitudes, near each other. *)
    Int64.bits_of_float
      (Random.State.float st 2. *. Float.of_int (1 lsl Random.State.int st 20)
       *. if Random.State.bool st then -1. else 1.)
  | _ ->
    (* Tiny and huge: subnormal results, overflow. *)
    Int64.bits_of_float
      (Random.State.float st 1. *. (10. **. Float.of_int (Random.State.int st 600 - 300)))
;;

let%expect_test "arithmetic" =
  let st = Random.State.make [| 42 |] in
  let failures = ref [] in
  let check op a b =
    let got = run op a b
    and want = expected op a b in
    if not (Int64.equal got want) then failures := (op, a, b, got, want) :: !failures
  in
  List.iter [ 0; 1; 2; 3; Fpu.Op.sqrt ] ~f:(fun op ->
    List.iter specials ~f:(fun a -> List.iter specials ~f:(fun b -> check op a b));
    for _ = 1 to 3000 do
      check op (random_float st) (random_float st)
    done;
    (* Near-cancellation: b close to a. *)
    for _ = 1 to 500 do
      let a = random_float st in
      check op a (Int64.( + ) a (Int64.of_int (Random.State.int st 5 - 2)))
    done);
  Stdio.printf "%d failures\n" (List.length !failures);
  List.iteri (List.rev !failures) ~f:(fun k (op, a, b, got, want) ->
    if k < 10
    then
      Stdio.printf
        "op %d %h %h: got %Lx (%h) want %Lx (%h)\n"
        op
        (Int64.float_of_bits a)
        (Int64.float_of_bits b)
        got
        (Int64.float_of_bits got)
        want
        (Int64.float_of_bits want));
  [%expect {| 0 failures |}]
;;

let%expect_test "conversions" =
  let st = Random.State.make [| 7 |] in
  let failures = ref 0 in
  (* int (31-bit OCaml ints, as the core has them, sign-extended) to float *)
  List.iter
    ([ 0; 1; -1; 1073741823; -1073741824; 12345 ]
     @ List.init 2000 ~f:(fun _ -> Random.State.int st (1 lsl 31) - (1 lsl 30)))
    ~f:(fun x ->
      let got = run Fpu.Op.of_int (Int64.of_int x) 0L in
      if not (Int64.equal got (Int64.bits_of_float (Float.of_int x))) then Int.incr failures);
  (* integers below 2^53 to float *)
  List.iter
    ([ 0L; 1L; 9007199254740991L; 999999999999999L ]
     @ List.init 2000 ~f:(fun _ -> Random.State.int64 st 9007199254740992L))
    ~f:(fun x ->
      let got = run Fpu.Op.of_uint53 x 0L in
      if not (Int64.equal got (Int64.bits_of_float (Int64.to_float x))) then Int.incr failures);
  (* float to int: truncation; out of range or NaN, 0x80000000 *)
  List.iter
    (specials
     @ List.init 2000 ~f:(fun _ ->
       Int64.bits_of_float
         (Random.State.float st 4e9 -. 2e9)))
    ~f:(fun a ->
      let f = Int64.float_of_bits a in
      let want =
        if Float.is_nan f || Float.( >= ) (Float.abs f) 2147483648.
        then 0x8000_0000
        else Int.of_float f land 0xFFFF_FFFF
      in
      let got = Int64.to_int_exn (run Fpu.Op.to_int a 0L) in
      if got <> want
      then (
        Int.incr failures;
        if !failures < 10 then Stdio.printf "to_int %h: got %x want %x\n" f got want));
  Stdio.printf "%d failures\n" !failures;
  [%expect {| 0 failures |}]
;;
