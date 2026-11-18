(* Print the Verilog for the top-level design on stdout. *)

open Hardcaml
open Zinc_fpga

module Top = Circuit.With_interface (Blinky.I) (Blinky.O)

let () =
  let circuit = Top.create_exn ~name:"top" (fun i -> Blinky.create i) in
  Rtl.print Verilog circuit
;;
