(* The firmware: library functions the ZINC core runs as bytecode, linked
   into each (DDR) image by the image builder (host/image.ml). The order of
   the table is Zinc_isa.Primitive.Firmware.names. *)

external register : Obj.t array -> unit = "zinc_firmware_register"

let () =
  register
    [| Obj.repr Fw_int64.format
     ; Obj.repr Fw_lexing.lex_engine
     ; Obj.repr Fw_lexing.new_lex_engine
    |]
;;
