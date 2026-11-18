(* Print the Verilog for a top-level design on stdout:
     generate.exe blinky
     generate.exe board *)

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
  | _ ->
    prerr_endline "usage: generate.exe (blinky|board)";
    exit 2
;;
