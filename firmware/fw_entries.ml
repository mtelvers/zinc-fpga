(* The table of entry points, in the order of Zinc_isa.Primitive.Firmware.names. *)

external io_read : int -> int = "zinc_io_read"

(* Random's seed (here: it reads the board). No entropy: the time (cycles) and the console's frame count. *)
let random_seed () : int array =
  let t = Sys.time () in
  let cycles = truncate ((t -. float_of_int (truncate t)) *. 1e9) in
  [| io_read 0x0102; cycles; truncate t; cycles lxor 0x5A5A5A |]
;;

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
    ; Obj.repr Fw_fibers.alloc_stack
    ; Obj.repr Fw_fibers.continuation_use
    ; Obj.repr Fw_fibers.continuation_use_and_update_handler
    ; Obj.repr Fw_fibers.get_continuation_callstack
    ; Obj.repr Fw_bigstring.bigstringaf_blit_to_bytes
    ; Obj.repr Fw_bigstring.bigstringaf_blit_from_bytes
    ; Obj.repr Fw_bigstring.bigstringaf_blit_to_bigstring
    ; Obj.repr Fw_bigstring.bigstringaf_memcmp_bigstring
    ; Obj.repr Fw_bigstring.bigstringaf_memcmp_string
    ; Obj.repr Fw_bigstring.bigstringaf_memchr
    ; Obj.repr Fw_bigstring.caml_blit_bigstring_to_string
    ; Obj.repr Fw_bigstring.caml_blit_string_to_bigstring
    ; Obj.repr Fw_bigstring.caml_blit_bigstring_to_bigstring
    ; Obj.repr Fw_bigstring.caml_compare_bigstring
    ; Obj.repr Fw_bigstring.caml_fill_bigstring
    ; Obj.repr Fw_bigstring.caml_check_alignment_bigstring
    ; Obj.repr Fw_bigstring.caml_ba_uint8_get16
    ; Obj.repr Fw_bigstring.caml_ba_uint8_get32
    ; Obj.repr Fw_bigstring.caml_ba_uint8_get64
    ; Obj.repr Fw_bigstring.caml_ba_uint8_set16
    ; Obj.repr Fw_bigstring.caml_ba_uint8_set32
    ; Obj.repr Fw_bigstring.caml_ba_uint8_set64
    ; Obj.repr Fw_bigstring.now_ns
    ; Obj.repr Fw_bigstring.elapsed_ns
    ; Obj.repr Fw_bigstring.period_ns
    ; Obj.repr Fw_fat.set_clock
    ; Obj.repr Fw_bigstring.runtime_events_user_register
    ; Obj.repr Fw_bigstring.runtime_events_user_write
    ; Obj.repr Fw_bigstring.runtime_events_are_active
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
    ; Obj.repr Fw_misc.floor
    ; Obj.repr Fw_misc.ceil
    ; Obj.repr Fw_misc.trunc
    ; Obj.repr Fw_misc.round
    ; Obj.repr Fw_misc.copysign
    ; Obj.repr Fw_misc.nextafter
    ; Obj.repr Fw_misc.signbit
    ; Obj.repr Fw_misc.frexp
    ; Obj.repr Fw_misc.ldexp
    ; Obj.repr Fw_misc.fmod
    ; Obj.repr Fw_misc.modf
    ; Obj.repr Fw_misc.int64_of_float
    ; Obj.repr Fw_misc.int64_to_float
    ; Obj.repr Fw_misc.int32_of_float
    ; Obj.repr Fw_misc.int32_to_float
    ; Obj.repr Fw_misc.nativeint_of_float
    ; Obj.repr Fw_misc.nativeint_to_float
    ; Obj.repr Fw_misc.s16
    ; Obj.repr Fw_misc.s32
    ; Obj.repr Fw_misc.s64
    ; Obj.repr Fw_misc.b16
    ; Obj.repr Fw_misc.b32
    ; Obj.repr Fw_misc.b64
    ; Obj.repr Fw_misc.set16
    ; Obj.repr Fw_misc.set32
    ; Obj.repr Fw_misc.set64
    ; Obj.repr Fw_misc.bswap16
    ; Obj.repr Fw_misc.int32_bswap
    ; Obj.repr Fw_misc.int64_bswap
    ; Obj.repr Fw_misc.nativeint_bswap
    ; Obj.repr Fw_misc.get
    ; Obj.repr Fw_misc.unsafe_get
    ; Obj.repr Fw_misc.set
    ; Obj.repr Fw_misc.unsafe_set
    ; Obj.repr Fw_misc.make
    ; Obj.repr Fw_misc.make
    ; Obj.repr Fw_misc.floatarray_make
    ; Obj.repr Fw_misc.create_float
    ; Obj.repr Fw_misc.sub
    ; Obj.repr Fw_misc.fill
    ; Obj.repr Fw_misc.blit
    ; Obj.repr Fw_misc.append
    ; Obj.repr Fw_misc.concat
    ; Obj.repr Fw_misc.of_uniform_array
    ; Obj.repr Fw_misc.get
    ; Obj.repr Fw_misc.set
    ; Obj.repr Fw_misc.unsafe_get
    ; Obj.repr Fw_misc.unsafe_set
    ; Obj.repr Fw_misc.blit
    ; Obj.repr Fw_misc.fill
    ; Obj.repr Fw_misc.sub
    ; Obj.repr Fw_misc.append
    ; Obj.repr Fw_misc.concat
    ; Obj.repr Fw_misc.gc_stat
    ; Obj.repr Fw_misc.gc_stat
    ; Obj.repr Fw_misc.gc_counters
    ; Obj.repr Fw_misc.gc_unit
    ; Obj.repr Fw_misc.gc_unit
    ; Obj.repr Fw_misc.gc_unit
    ; Obj.repr Fw_misc.gc_unit
    ; Obj.repr Fw_misc.gc_minor_words
    ; Obj.repr Fw_misc.final_register
    ; Obj.repr Fw_misc.final_register
    ; Obj.repr Fw_misc.gc_unit
    ; Obj.repr Fw_libm.exp
    ; Obj.repr Fw_libm.log
    ; Obj.repr Fw_libm.log10
    ; Obj.repr Fw_libm.log2
    ; Obj.repr Fw_libm.log1p
    ; Obj.repr Fw_libm.expm1
    ; Obj.repr Fw_libm.exp2
    ; Obj.repr Fw_libm.sin
    ; Obj.repr Fw_libm.cos
    ; Obj.repr Fw_libm.tan
    ; Obj.repr Fw_libm.asin
    ; Obj.repr Fw_libm.acos
    ; Obj.repr Fw_libm.atan
    ; Obj.repr Fw_libm.atan2
    ; Obj.repr Fw_libm.sinh
    ; Obj.repr Fw_libm.cosh
    ; Obj.repr Fw_libm.tanh
    ; Obj.repr Fw_libm.asinh
    ; Obj.repr Fw_libm.acosh
    ; Obj.repr Fw_libm.atanh
    ; Obj.repr Fw_libm.hypot
    ; Obj.repr Fw_libm.cbrt
    ; Obj.repr Fw_libm.pow
    ; Obj.repr Fw_extra.ba_get
    ; Obj.repr Fw_extra.ba_get
    ; Obj.repr Fw_extra.ba_set
    ; Obj.repr Fw_extra.ba_set
    ; Obj.repr Fw_extra.lxm_next
    ; Obj.repr random_seed
    ; Obj.repr Fw_extra.md5_string
    ; Obj.repr Fw_extra.md5_bytes
    ; Obj.repr Fw_extra.hexstring_of_float
    ; Obj.repr Fw_compare.compare
    ; Obj.repr Fw_compare.equal
    ; Obj.repr Fw_compare.notequal
    ; Obj.repr Fw_compare.lessthan
    ; Obj.repr Fw_compare.lessequal
    ; Obj.repr Fw_compare.greaterthan
    ; Obj.repr Fw_compare.greaterequal
    ; Obj.repr Fw_bigstring.mutex_new
    ; Obj.repr Fw_bigstring.mutex_lock
    ; Obj.repr Fw_bigstring.mutex_unlock
    ; Obj.repr Fw_bigstring.mutex_try_lock
    ; Obj.repr Fw_bigstring.condition_new
    ; Obj.repr Fw_bigstring.condition_wait
    ; Obj.repr Fw_bigstring.condition_signal
    ; Obj.repr Fw_bigstring.condition_signal
    ; Obj.repr Fw_bigstring.atomic_exchange_field
    ; Obj.repr Fw_bigstring.atomic_make_contended
    ; Obj.repr Fw_bigstring.ba_dim
    ; Obj.repr Fw_bigstring.ba_kind
    ; Obj.repr Fw_bigstring.ba_num_dims
    ; Obj.repr Fw_bigstring.alloc_dummy_lazy
    ; Obj.repr Fw_bigstring.update_dummy_lazy
    ; Obj.repr Fw_bigstring.lazy_make_forward
    ; Obj.repr Fw_bigstring.ml_input_bigarray
    ; Obj.repr Fw_bigstring.dynlink_open_lib
    ; Obj.repr Fw_bigstring.dynlink_lookup_symbol
    ; Obj.repr Fw_intern.input_value
    ; Obj.repr Fw_intern.input_value_from_bytes
    ; Obj.repr Fw_intern.input_int
    ; Obj.repr Fw_intern.output_int
    ; Obj.repr Fw_bigstring.output_value
    ; Obj.repr Fw_bigstring.output_value_to_bytes
    ; Obj.repr Fw_bigstring.output_value_to_string
    ; Obj.repr Fw_bigstring.output_value_to_buffer
    ; Obj.repr Fw_intern.marshal_data_size
    ]
  in
  let table = Array.make (List.length entries) (Obj.repr 0) in
  List.iteri (fun k e -> table.(k) <- e) entries;
  table
;;
