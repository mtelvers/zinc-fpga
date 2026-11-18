open! Base
open Hardcaml
open Zinc_fpga
module Sim = Cyclesim.With_interface (Blinky.I) (Blinky.O)

(* A [led_shift] of 2 makes the LEDs change every 4 cycles instead of every
   2^27, so the behaviour is visible in a short simulation. *)
let simulate ~sw ~cycles =
  let sim = Sim.create (Blinky.create ~led_shift:2) in
  let i = Cyclesim.inputs sim in
  let o = Cyclesim.outputs sim in
  i.cpu_resetn := Bits.gnd;
  Cyclesim.cycle sim;
  i.cpu_resetn := Bits.vdd;
  i.sw := Bits.of_int ~width:16 sw;
  (* Not [List.init]: Base's version calls [f] from the last index down, which
     would reverse the order of the samples. *)
  let samples = Queue.create () in
  for _ = 1 to cycles do
    Cyclesim.cycle sim;
    Queue.enqueue samples (Bits.to_int !(o.led))
  done;
  Queue.to_list samples
;;

let%expect_test "switches off: LEDs count up every 4 cycles" =
  Stdio.print_s [%sexp (simulate ~sw:0 ~cycles:12 : int list)];
  [%expect {| (0 0 0 1 1 1 1 2 2 2 2 3) |}]
;;

let%expect_test "SW = 3: counter advances by 4 per cycle" =
  Stdio.print_s [%sexp (simulate ~sw:3 ~cycles:6 : int list)];
  [%expect {| (1 2 3 4 5 6) |}]
;;

let%expect_test "all switches up: SW + 1 doesn't wrap to 0" =
  Stdio.print_s [%sexp (simulate ~sw:0xFFFF ~cycles:3 : int list)];
  [%expect {| (16384 32768 49152) |}]
;;

let%expect_test "holding CPU RESET clears the counter" =
  let sim = Sim.create (Blinky.create ~led_shift:0) in
  let i = Cyclesim.inputs sim in
  let o = Cyclesim.outputs sim in
  i.cpu_resetn := Bits.vdd;
  for _ = 1 to 5 do
    Cyclesim.cycle sim
  done;
  let before = Bits.to_int !(o.led) in
  i.cpu_resetn := Bits.gnd;
  Cyclesim.cycle sim;
  Stdio.printf "before reset: %d, after reset: %d\n" before (Bits.to_int !(o.led));
  [%expect {| before reset: 5, after reset: 0 |}]
;;
