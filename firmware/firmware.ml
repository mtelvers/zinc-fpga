(* The firmware: library functions the ZINC core runs as bytecode, linked
   into each (DDR) image by the image builder (host/image.ml). The order of
   the table is Zinc_isa.Primitive.Firmware.names. *)

external register : Obj.t array -> unit = "zinc_firmware_register"

(* Nothing bound here: a module's top-level values stay on the stack until
   its end, and the image builder ends the initialisation at this call (see
   Image.create), so the stack must be as the program expects it, empty. *)
let () =
  Fw_files.use_device { Fw_fat.read = Fw_sd.read_block; write = Fw_sd.write_block };
  Fw_files.console_line := (fun () -> Fw_sd.io_read 0x0107);
  register (Fw_entries.table ())
;;
