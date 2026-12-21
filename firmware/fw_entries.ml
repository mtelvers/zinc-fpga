(* The table of entry points, in the order of Zinc_isa.Primitive.Firmware.names. *)

(* Built with sets: an array literal of closures would be
   caml_array_of_uniform_array, a host call. Nothing here may call the host:
   standalone, there is none. *)
let table () =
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
    ; Obj.repr Fw_signals.install
    ; Obj.repr Fw_signals.break
    ; (* fallbacks *)
      Obj.repr Fw_files.sys_open
    ; Obj.repr Fw_files.sys_close
    ; Obj.repr Fw_files.input
    ; Obj.repr Fw_files.input_char
    ; Obj.repr Fw_files.input_scan_line
    ; Obj.repr Fw_files.output
    ; Obj.repr Fw_files.output
    ; Obj.repr Fw_files.output_char
    ; Obj.repr Fw_files.flush
    ; Obj.repr Fw_files.close_channel
    ; Obj.repr Fw_files.seek
    ; Obj.repr Fw_files.seek
    ; Obj.repr Fw_files.pos
    ; Obj.repr Fw_files.pos
    ; Obj.repr Fw_files.size
    ; Obj.repr Fw_files.seek_64
    ; Obj.repr Fw_files.seek_64
    ; Obj.repr Fw_files.pos_64
    ; Obj.repr Fw_files.pos_64
    ; Obj.repr Fw_files.size_64
    ; Obj.repr Fw_files.file_exists
    ; Obj.repr Fw_files.is_directory
    ; Obj.repr Fw_files.is_regular_file
    ; Obj.repr Fw_files.remove
    ; Obj.repr Fw_files.rename
    ; Obj.repr Fw_files.mkdir
    ; Obj.repr Fw_files.rmdir
    ; Obj.repr Fw_files.read_directory
    ; Obj.repr Fw_files.getcwd
    ; Obj.repr Fw_files.chdir
    ]
  in
  let table = Array.make (List.length entries) (Obj.repr 0) in
  List.iteri (fun k e -> table.(k) <- e) entries;
  table
;;
