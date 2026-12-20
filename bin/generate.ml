(* Print the Verilog for a top-level design on stdout:
     generate.exe blinky
     generate.exe board
     generate.exe ddr_test
     generate.exe zinc_ddr
     generate.exe part fpu|fmt_float|powi|core   (a part alone, to measure) *)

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
  (* Parts on their own, for measuring them (Vivado out of context). *)
  | [| _; "part"; "fpu" |] ->
    let module Top = Circuit.With_interface (Fpu.I) (Fpu.O) in
    Rtl.print Verilog (Top.create_exn ~name:"fpu" Fpu.create)
  | [| _; "part"; "fmt_float" |] ->
    let module Top = Circuit.With_interface (Fmt_float.I) (Fmt_float.O) in
    Rtl.print Verilog (Top.create_exn ~name:"fmt_float" Fmt_float.create)
  | [| _; "part"; "powi" |] ->
    let module Top = Circuit.With_interface (Powi.I) (Powi.O) in
    Rtl.print Verilog (Top.create_exn ~name:"powi" Powi.create)
  | [| _; "part"; "core-without"; prefixes |] ->
    (* The core with the states of the given name prefixes emptied: what
       those states cost. *)
    let module Top = Circuit.With_interface (Core.I) (Core.O) in
    Rtl.print
      Verilog
      (Top.create_exn
         ~name:"core"
         (Core.create ~layout:Zinc_isa.Layout.ddr ~drop:(String.split_on_char ',' prefixes)))
  | [| _; "part"; "core" |] ->
    let module Top = Circuit.With_interface (Core.I) (Core.O) in
    Rtl.print Verilog (Top.create_exn ~name:"core" (Core.create ~layout:Zinc_isa.Layout.ddr))
  | _ ->
    prerr_endline "usage: generate.exe (blinky|board|ddr_test|zinc_ddr|part (fpu|fmt_float|powi|core))";
    exit 2
;;
