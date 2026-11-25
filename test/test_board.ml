(* The whole board in simulation: load a program over the UART, run it, and
   read the result back, using the same host-side protocol code as the real
   tool. The UART runs at 4 clocks per bit to keep the simulation short. *)

open! Base
open Hardcaml
open Zinc_fpga
open Zinc_host
module Sim = Cyclesim.With_interface (Board.I) (Board.O)

let clocks_per_bit = 4

(* A [Protocol.link] that bit-bangs the simulated UART. *)
let simulated_link () =
  let sim = Sim.create (Board.create ~clocks_per_bit) in
  let i = Cyclesim.inputs sim in
  let o = Cyclesim.outputs sim in
  i.cpu_resetn := Bits.vdd;
  i.uart_rx := Bits.vdd;
  let received = Queue.create () in
  (* Decode the board's transmit line as the simulation runs. *)
  let rx_count = ref 0 (* cycles into the current byte, 0 = idle *) in
  let rx_byte = ref 0 in
  let cycle () =
    Cyclesim.cycle sim;
    let line = Bits.to_int !(o.uart_tx) in
    if !rx_count = 0
    then (if line = 0 then rx_count := 1)
    else (
      Int.incr rx_count;
      (* Sample in the middle of each data bit; the start bit began at 1. *)
      let offset = !rx_count - 1 - (clocks_per_bit / 2) in
      if offset > 0 && offset % clocks_per_bit = 0
      then (
        let bit = offset / clocks_per_bit in
        if bit <= 8 then rx_byte := !rx_byte lor (line lsl (bit - 1));
        if bit = 9
        then (
          Queue.enqueue received (Char.of_int_exn !rx_byte);
          rx_byte := 0;
          rx_count := 0)))
  in
  let send_bit b =
    i.uart_rx := Bits.of_bool b;
    for _ = 1 to clocks_per_bit do
      cycle ()
    done
  in
  let send s =
    String.iter s ~f:(fun c ->
      let c = Char.to_int c in
      send_bit false;
      for n = 0 to 7 do
        send_bit ((c lsr n) land 1 = 1)
      done;
      send_bit true)
  in
  let receive n =
    let budget = ref 100_000 in
    while Queue.length received < n && !budget > 0 do
      cycle ();
      Int.decr budget
    done;
    if Queue.length received < n then failwith "no reply from simulated board";
    String.init n ~f:(fun _ -> Queue.dequeue_exn received)
  in
  { Protocol.send; receive; resync = (fun () -> ()) }
;;

let%expect_test "ping" =
  let link = simulated_link () in
  Stdio.printf "%b\n" (Protocol.ping link);
  [%expect {| true |}]
;;

let%expect_test "load, run and read back arith over the UART" =
  let link = simulated_link () in
  let image = Image.create (Bytecode_exe.read "programs/arith.byte") in
  Protocol.load link image;
  let status = Protocol.run link in
  Stdio.print_s [%sexp (status : Protocol.status)];
  let read_word = Protocol.peek link in
  Stdio.print_s [%sexp (Heap.global ~read_word ~globals:status.globals 12 : Heap.value)];
  [%expect {|
    ((running false) (halted true) (unimplemented false) (uncaught false)
     (out_of_memory false) (host_call false) (opcode 143) (pc 12) (accu 1)
     (steps 10) (cycles 35) (collections 0) (globals 1036) (sp 32760) (heap 370)
     (host_reserved 256))
    (Block (tag 0) (fields ((Int 7))))
    |}]
;;

let%expect_test "block read returns the same words as single peeks" =
  let link = simulated_link () in
  let image = Image.create (Bytecode_exe.read "programs/arith.byte") in
  Protocol.load link image;
  let base = Zinc_isa.Layout.word_of_pointer image.globals - 1 in
  let block = Protocol.peek_block link base ~count:6 in
  let single = Array.init 6 ~f:(fun n -> Protocol.peek link (base + n)) in
  Stdio.print_s [%sexp (Array.equal Int.equal block single : bool), (block : int array)];
  [%expect {| (true (13312 1092 1124 1152 1176 1212)) |}]
;;

let%expect_test "a program can start after the last one exited during a host call" =
  let link = simulated_link () in
  let exit_image = Image.create (Bytecode_exe.read "programs/exit_test.byte") in
  Protocol.load link exit_image;
  link.send Protocol.go;
  let rec until_paused () =
    let s = Protocol.status link in
    if s.host_call then s else until_paused ()
  in
  let s = until_paused () in
  Stdio.printf "first program paused in a host call: %b\n" s.host_call;
  (* The host sees caml_sys_exit and stops; the next program must still run. *)
  let image = Image.create (Bytecode_exe.read "programs/arith.byte") in
  Protocol.load link image;
  let status = Protocol.run link in
  Stdio.print_s [%sexp (status.halted : bool), (status.steps : int)];
  [%expect {|
    first program paused in a host call: true
    (true 10)
    |}]
;;

let%expect_test "reset stops an abandoned program so the next one runs" =
  let link = simulated_link () in
  (* A long-running program, started and then abandoned. *)
  Protocol.load link (Image.create (Bytecode_exe.read "programs/gcstress.byte"));
  link.send Protocol.go;
  let busy = Protocol.status link in
  Stdio.printf "abandoned program running: %b\n" busy.running;
  link.send Protocol.reset_core;
  let image = Image.create (Bytecode_exe.read "programs/arith.byte") in
  Protocol.load link image;
  let status = Protocol.run link in
  Stdio.print_s [%sexp (status.halted : bool), (status.steps : int)];
  [%expect {|
    abandoned program running: true
    (true 10)
    |}]
;;

let%expect_test "stack overflow raises Stack_overflow instead of corrupting memory" =
  let link = simulated_link () in
  let image = Image.create (Bytecode_exe.read "programs/overflow_test.byte") in
  Protocol.load link image;
  let status = Protocol.run link in
  let read_word = Protocol.peek link in
  Stdio.print_s
    [%sexp
      (status.halted : bool)
    , (status.uncaught : bool)
    , (Heap.global ~read_word ~globals:status.globals 12 : Heap.value)];
  [%expect {|
    (true false
     (Block (tag 0)
      (fields ((Block (tag 247) (fields ((Code 2) (Int 2)))) (Int -1) (Int 100)))))
    |}]
;;
