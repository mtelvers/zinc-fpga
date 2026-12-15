(* Clock generation with a Xilinx 7-series MMCM.

   The board's 100 MHz oscillator drives the MMCM's input; the VCO runs at
   100 MHz * 10 = 1 GHz (inside the 600-1200 MHz range for a -1 part) and
   CLKOUT0 divides that by 20 to give 50 MHz. The output goes through a BUFG
   onto the global clock network.

   CLKOUT1 is the same 50 MHz 3.75 ns earlier (-67.5 degrees), forwarded
   through an ODDR to the Ethernet PHY as its RMII reference clock
   ([eth_refclk]). The PHY's outputs change 2-14 ns after its clock edge, so
   with the forwarding delay (about 4 ns) and the input's (1-2 ns) they
   settle about 16 ns after our edge and hold until about 4 ns after the
   next: sampled at our edge, mid-window. What we send changes about 5 ns
   after our edge, 9 ns after the PHY's, which takes it 11 ns later.

   These are vendor primitives instantiated by name, so they exist only in the
   generated Verilog: simulations use the logic below the MMCM directly. *)

open! Base
open Hardcaml
open Signal

type t =
  { clock : Signal.t
  ; locked : Signal.t
  ; eth_refclk : Signal.t (* to the ETH_REFCLK pin *)
  }

let mhz_50 clk100 =
  let feedback = wire 1 in
  let real name v = Parameter.create ~name ~value:(Real v) in
  let mmcm =
    Instantiation.create
      ()
      ~name:"MMCME2_BASE"
      ~instance:"mmcm"
      ~parameters:
        [ real "CLKIN1_PERIOD" 10.0
        ; real "CLKFBOUT_MULT_F" 10.0
        ; real "CLKOUT0_DIVIDE_F" 20.0
        ; Parameter.create ~name:"CLKOUT1_DIVIDE" ~value:(Int 20)
        ; real "CLKOUT1_PHASE" (-67.5)
        ; Parameter.create ~name:"DIVCLK_DIVIDE" ~value:(Int 1)
        ]
      ~inputs:[ "CLKIN1", clk100; "CLKFBIN", feedback; "RST", gnd; "PWRDWN", gnd ]
      ~outputs:[ "CLKOUT0", 1; "CLKOUT1", 1; "CLKFBOUT", 1; "LOCKED", 1 ]
  in
  feedback <== Map.find_exn mmcm "CLKFBOUT";
  let bufg =
    Instantiation.create
      ()
      ~name:"BUFG"
      ~instance:"clock_buffer"
      ~inputs:[ "I", Map.find_exn mmcm "CLKOUT0" ]
      ~outputs:[ "O", 1 ]
  in
  let refclk_bufg =
    Instantiation.create
      ()
      ~name:"BUFG"
      ~instance:"eth_refclk_buffer"
      ~inputs:[ "I", Map.find_exn mmcm "CLKOUT1" ]
      ~outputs:[ "O", 1 ]
  in
  let oddr =
    Instantiation.create
      ()
      ~name:"ODDR"
      ~instance:"eth_refclk_forward"
      ~parameters:
        [ Parameter.create ~name:"DDR_CLK_EDGE" ~value:(String "OPPOSITE_EDGE")
        ; Parameter.create ~name:"SRTYPE" ~value:(String "SYNC")
        ]
      ~inputs:
        [ "C", Map.find_exn refclk_bufg "O"
        ; "CE", vdd
        ; "D1", vdd
        ; "D2", gnd
        ; "R", gnd
        ; "S", gnd
        ]
      ~outputs:[ "Q", 1 ]
  in
  { clock = Map.find_exn bufg "O"
  ; locked = Map.find_exn mmcm "LOCKED"
  ; eth_refclk = Map.find_exn oddr "Q"
  }
;;
