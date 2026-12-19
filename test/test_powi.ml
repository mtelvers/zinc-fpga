(* Powi against the host's ( ** ) (glibc's pow, within 0.52 units in the
   last place, so not always correctly rounded). The differences listed
   below were each checked with exact rational arithmetic (Python's
   fractions): Powi's is the correctly rounded result (0.497, 0.49999...,
   0.499 and 0.498 units from the exact value), glibc's is not (0.503,
   0.50000..., 0.501, 0.502). *)

open! Base
open Hardcaml
open Zinc_fpga
module Sim = Cyclesim.With_interface (Powi.I) (Powi.O)

let sim = lazy (Sim.create Powi.create)

let run x n =
  let sim = Lazy.force sim in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs sim in
  i.x := Bits.of_int64 ~width:64 (Int64.bits_of_float x);
  i.n := Bits.of_int ~width:8 (n land 0xFF);
  i.start := Bits.vdd;
  Cyclesim.cycle sim;
  i.start := Bits.gnd;
  let rec wait c =
    if c > 20000 then failwith "Powi: no answer";
    if Bits.to_bool !(o.done_)
    then if Bits.to_bool !(o.ok) then Some (Int64.float_of_bits (Bits.to_int64 !(o.result))) else None
    else (
      Cyclesim.cycle sim;
      wait (c + 1))
  in
  wait 0
;;

let%expect_test "x ** n" =
  let st = Random.State.make [| 11 |] in
  let wrong = ref 0
  and host = ref 0
  and total = ref 0 in
  let check x n =
    Int.incr total;
    match run x n with
    | None -> Int.incr host
    | Some got ->
      let want = x **. Float.of_int n in
      if not (Int64.equal (Int64.bits_of_float got) (Int64.bits_of_float want))
      then (
        Int.incr wrong;
        if !wrong <= 10 then Stdio.printf "%h ** %d: Powi %h glibc %h\n" x n got want)
  in
  List.iter [ 2.; -2.; 1.5; 10.; 0.1; -0.1; 3.; 1.0000001; 0.5; 7.25; 1e10; 1e-10 ] ~f:(fun x ->
    List.iter [ 1; 2; 3; 5; 10; 17; 31; 32; 63; 64; -1; -2; -3; -10; -64; 0; 65 ] ~f:(fun n -> check x n));
  for _ = 1 to 3000 do
    let x =
      (Random.State.float st 4. +. 0.01) *. (if Random.State.bool st then 1. else -1.)
      *. (2. **. Float.of_int (Random.State.int st 20 - 10))
    in
    check x (Random.State.int st 129 - 64)
  done;
  Stdio.printf "%d checked, %d differ from glibc, %d to the host\n" !total !wrong !host;
  [%expect {|
    -0x1.f935f2d042c5ap-3 ** 5: Powi -0x1.def12d54248fep-11 glibc -0x1.def12d54248fdp-11
    -0x1.9dbe9e9b91de8p+4 ** 45: Powi -0x1.1f63188f92f62p+211 glibc -0x1.1f63188f92f63p+211
    -0x1.ec6e3f39a930ep+0 ** 58: Powi 0x1.ab48bd08da8fcp+54 glibc 0x1.ab48bd08da8fdp+54
    0x1.779d68f25a936p+8 ** 51: Powi 0x1.27d4d4a9a46bdp+436 glibc 0x1.27d4d4a9a46bcp+436
    3204 checked, 4 differ from glibc, 61 to the host
    |}]
;;
