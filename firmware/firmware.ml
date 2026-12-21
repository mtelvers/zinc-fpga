(* The firmware: library functions the ZINC core runs as bytecode, linked
   into each (DDR) image by the image builder (host/image.ml). The order of
   the table is Zinc_isa.Primitive.Firmware.names. *)

external register : Obj.t array -> unit = "zinc_firmware_register"

(* Built with sets: an array literal of closures would be
   caml_array_of_uniform_array, a host call. Nothing here may call the host:
   standalone, there is none. *)
let () =
  let entries =
    [ Obj.repr Fw_int64.format
    ; Obj.repr Fw_lexing.lex_engine
    ; Obj.repr Fw_lexing.new_lex_engine
    ; Obj.repr Fw_float.format
    ; Obj.repr Fw_float.of_string
    ; Obj.repr Fw_ints.format_int
    ; Obj.repr Fw_ints.int_of_string
    ; Obj.repr Fw_ints.int32_format
    ; Obj.repr Fw_ints.int32_of_string
    ; Obj.repr Fw_ints.int64_of_string
    ; Obj.repr Fw_ints.nativeint_format
    ; Obj.repr Fw_ints.nativeint_of_string
    ]
  in
  let table = Array.make (List.length entries) (Obj.repr 0) in
  List.iteri (fun k e -> table.(k) <- e) entries;
  register table
;;
