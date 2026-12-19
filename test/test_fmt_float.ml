(* Fmt_float against C's printf (the host's "%.*g"): every answer it
   gives must be printf's; how many it leaves to the host. *)

open! Base
open Hardcaml
open Zinc_fpga
module Sim = Cyclesim.With_interface (Fmt_float.I) (Fmt_float.O)

let sim = lazy (Sim.create Fmt_float.create)

let run ?(style = Fmt_float.Style.g) x precision =
  let sim = Lazy.force sim in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs sim in
  i.x := Bits.of_int64 ~width:64 (Int64.bits_of_float x);
  i.precision := Bits.of_int ~width:5 precision;
  i.style := Bits.of_int ~width:2 style;
  i.start := Bits.vdd;
  Cyclesim.cycle sim;
  i.start := Bits.gnd;
  let rec wait n =
    if n > 5000 then failwith "Fmt_float: no answer";
    if Bits.to_bool !(o.done_)
    then
      if Bits.to_bool !(o.ok)
      then (
        let chars = !(o.chars) in
        Some
          (String.init (Bits.to_int !(o.length)) ~f:(fun k ->
             Char.of_int_exn (Bits.to_int (Bits.select chars ((8 * k) + 7) (8 * k))))))
      else None
    else (
      Cyclesim.cycle sim;
      wait (n + 1))
  in
  wait 0
;;

let%expect_test "%.Ng" =
  let st = Random.State.make [| 3 |] in
  let wrong = ref 0
  and host = ref 0
  and total = ref 0 in
  let check x precision =
    Int.incr total;
    match run x precision with
    | None ->
      Int.incr host;
      if Float.(abs x >= 1e-5 && abs x < 1e15) && !host <= 400
      then Stdio.printf "host: %.17g %%.%dg\n" x precision
    | Some got ->
      let want = Printf.sprintf "%.*g" precision x in
      if not (String.equal got want)
      then (
        Int.incr wrong;
        if !wrong <= 10 then Stdio.printf "%.17g %%.%dg: got %s want %s\n" x precision got want)
  in
  let values =
    [ 0.; -0.; 1.; -1.; 0.1; 0.5; 1.5; 3.70833333333333348; 1.41421356237309515; 1e15; 1e16
    ; 123456789012.; 0.0001; 0.00001; 9.5; 0.95; 99.5; 999999999999.5; 2.5; 1e100; 1e-100
    ; Float.pi; 6.02214076e23; 1.7976931348623157e308; 5e-324; Float.infinity; Float.nan
    ]
  in
  List.iter values ~f:(fun x ->
    List.iter [ 1; 2; 6; 12; 15; 17; 18 ] ~f:(fun p -> check x p));
  for _ = 1 to 3000 do
    let x =
      match Random.State.int st 3 with
      | 0 -> Random.State.float st 1000.
      | 1 -> Random.State.float st 1. *. (10. **. Float.of_int (Random.State.int st 40 - 20))
      | _ -> Float.of_int (Random.State.int st 1_000_000) /. 64.
    in
    let x = if Random.State.bool st then x else -.x in
    check x (List.random_element_exn ~random_state:st [ 1; 3; 6; 12; 15; 17; 18 ])
  done;
  Stdio.printf "%d checked, %d wrong, %d to the host\n" !total !wrong !host;
  [%expect {|
    host: 1.0000000000000001e-05 %.1g
    host: 1.3556641489917862e-05 %.1g
    3189 checked, 0 wrong, 320 to the host
    |}]
;;

let%expect_test "%.Pf and %.Pe" =
  let st = Random.State.make [| 5 |] in
  let wrong = ref 0
  and host = ref 0
  and total = ref 0 in
  let check style x precision =
    Int.incr total;
    let want =
      if style = Fmt_float.Style.f
      then Printf.sprintf "%.*f" precision x
      else Printf.sprintf "%.*e" precision x
    in
    match run ~style x precision with
    | None -> Int.incr host
    | Some got ->
      if not (String.equal got want)
      then (
        Int.incr wrong;
        if !wrong <= 10
        then Stdio.printf "%.17g %s %d: got %s want %s\n" x (if style = 1 then "f" else "e") precision got want)
  in
  let values =
    [ 0.; -0.; 1.; -1.; 0.1; 0.5; 1.5; 2.5; 0.125; 9.96; 99.95; 0.05; 0.005; 3.14159265358979
    ; 1234.5; 1e15; 123456789.987654321; 0.000123; 1e-7; 5e-324; 1e300; Float.nan
    ; Float.infinity; Float.neg_infinity; -.Float.nan; 0.001; 0.0049; 0.0051; 0.00499999999
    ; 4e-7; 5e-7; 6e-7; 0.05; 0.015; 0.25; 0.75; 0.4; 0.6; 1e-20; -0.004; -0.006
    ]
  in
  List.iter values ~f:(fun x ->
    List.iter [ 0; 1; 2; 3; 6; 10; 17 ] ~f:(fun p ->
      check Fmt_float.Style.f x p;
      check Fmt_float.Style.e x p));
  for _ = 1 to 3000 do
    let x =
      match Random.State.int st 3 with
      | 0 -> Random.State.float st 1000.
      | 1 -> Random.State.float st 1. *. (10. **. Float.of_int (Random.State.int st 30 - 15))
      | _ -> Float.of_int (Random.State.int st 1_000_000) /. 64.
    in
    let x = if Random.State.bool st then x else -.x in
    let p = List.random_element_exn ~random_state:st [ 0; 1; 2; 3; 4; 6; 9; 12 ] in
    check (if Random.State.bool st then Fmt_float.Style.f else Fmt_float.Style.e) x p
  done;
  Stdio.printf "%d checked, %d wrong, %d to the host\n" !total !wrong !host;
  [%expect {| 3574 checked, 0 wrong, 257 to the host |}]
;;
