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
  (* stdout and stderr to the console's terminal register (0x0104: it reads
     1 while there's room), when the keyboard is raw *)
  (Fw_files.console_output
   := fun b ofs len ->
        for k = ofs to ofs + len - 1 do
          while Fw_sd.io_read 0x0104 = 0 do
            ()
          done;
          Fw_sd.io_write 0x0104 (Char.code (Bytes.unsafe_get b k))
        done);
  register (Fw_entries.table ())
;;
