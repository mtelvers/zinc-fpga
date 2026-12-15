open! Base
open Hardcaml
open Zinc_isa
open Zinc_fpga

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; io : 'a Io_port.t [@rtlprefix "io_"]
    ; sd : 'a Sd_spi.I.t [@rtlprefix "sd_"]
    }
  [@@deriving hardcaml]
end

module Sim = Cyclesim.With_interface (I) (Sd_spi.O)

(* The controller with its data in looped back to its data out, so each
   byte sent should come back. *)
let%expect_test "sd_spi: bytes out and back, chip select, clock speeds" =
  let sim =
    Sim.create (fun (i : _ I.t) -> Sd_spi.create ~clock:i.clock ~clear:i.clear i.io i.sd)
  in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs sim in
  i.sd.card_detect := Bits.vdd;
  (* Count the clock's rising edges, and the cycles between the first and
     the last. *)
  let edges = ref 0
  and first = ref None
  and last = ref 0
  and now = ref 0
  and previous_sck = ref false in
  let cycle () =
    i.sd.miso := !(o.mosi);
    Cyclesim.cycle sim;
    Int.incr now;
    let sck = Bits.to_bool !(o.sck) in
    if sck && not !previous_sck
    then (
      Int.incr edges;
      if Option.is_none !first then first := Some !now;
      last := !now);
    previous_sck := sck
  in
  let write addr v =
    i.io.addr := Bits.of_int ~width:16 addr;
    i.io.wdata := Bits.of_int ~width:32 v;
    i.io.we := Bits.vdd;
    cycle ();
    i.io.we := Bits.gnd
  in
  let read addr =
    i.io.addr := Bits.of_int ~width:16 addr;
    i.io.re := Bits.vdd;
    cycle ();
    i.io.re := Bits.gnd;
    cycle ();
    Bits.to_int !(o.rdata)
  in
  let transfer byte =
    edges := 0;
    first := None;
    write Io_map.sd_data byte;
    let rec wait polls =
      match read Io_map.sd_data with
      | 0 -> wait (polls + 1)
      | v -> v, polls
    in
    let v, _ = wait 0 in
    let period = (!last - Option.value_exn !first) / (!edges - 1) in
    Stdio.printf "sent %#04x, got %#05x: %d clock edges, %d cycles apart\n" byte v !edges period
  in
  Stdio.printf
    "deselected: cs_n %d; card detect: %d\n"
    (Bits.to_int !(o.cs_n))
    (read Io_map.sd_control);
  write Io_map.sd_control 1;
  Stdio.printf "selected, slow: cs_n %d\n" (Bits.to_int !(o.cs_n));
  transfer 0xA5;
  write Io_map.sd_control 3;
  List.iter [ 0x5A; 0xFF; 0x00; 0x81 ] ~f:transfer;
  write Io_map.sd_control 0;
  Stdio.printf "deselected: cs_n %d\n" (Bits.to_int !(o.cs_n));
  [%expect {|
    deselected: cs_n 1; card detect: 0
    selected, slow: cs_n 0
    sent 0xa5, got 0x1a5: 8 clock edges, 128 cycles apart
    sent 0x5a, got 0x15a: 8 clock edges, 4 cycles apart
    sent 0xff, got 0x1ff: 8 clock edges, 4 cycles apart
    sent 0000, got 0x100: 8 clock edges, 4 cycles apart
    sent 0x81, got 0x181: 8 clock edges, 4 cycles apart
    deselected: cs_n 1
    |}]
;;
