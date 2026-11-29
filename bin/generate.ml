(* Print the Verilog for a top-level design on stdout:
     generate.exe blinky
     generate.exe board
     generate.exe ddr_test
     generate.exe zinc_ddr *)

open Hardcaml
open Zinc_fpga

let () =
  match Sys.argv with
  | [| _; "blinky" |] ->
    let module Top = Circuit.With_interface (Blinky.I) (Blinky.O) in
    Rtl.print Verilog (Top.create_exn ~name:"top" (fun i -> Blinky.create i))
  | [| _; "board" |] ->
    let module Top = Circuit.With_interface (Board.I) (Board.O) in
    Rtl.print Verilog (Top.create_exn ~name:"top" Board.create_top)
  | [| _; "ddr_test" |] ->
    (* Instantiated by fpga/ddr_top.v next to the LiteDRAM core. *)
    let module Top = Circuit.With_interface (Ddr_test.I) (Ddr_test.O) in
    Rtl.print Verilog (Top.create_exn ~name:"ddr_test" (fun i -> Ddr_test.create i))
  | [| _; "zinc_ddr" |] ->
    (* Instantiated by fpga/zinc_ddr_top.v next to the LiteDRAM core. *)
    let module Top = Circuit.With_interface (Board_ddr.I) (Board_ddr.O) in
    Rtl.print Verilog (Top.create_exn ~name:"zinc_ddr" Board_ddr.create)
  | _ ->
    prerr_endline "usage: generate.exe (blinky|board|ddr_test|zinc_ddr)";
    exit 2
;;
