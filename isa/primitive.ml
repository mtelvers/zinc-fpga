(* The C primitives the core implements in hardware.

   The bytecode refers to C primitives by their index in the executable's PRIM
   section, which differs from program to program. The host's image builder
   renumbers every C_CALL operand into this fixed list ([id]); primitives the
   core doesn't implement get [unsupported], and the core halts on them. *)

open! Base

type t =
  | Ensure_stack_capacity (* the stack is fixed-size: nothing to do *)
  | Fresh_oo_id (* 0, 1, 2, ...: ids for exception constructors and objects *)
  | Bytes_of_string (* a fresh copy of a string *)
  | Array_get (* bounds-checked; float arrays and bad indices go to the host *)
  | Array_unsafe_get
  | Array_get_addr
  | Array_set
  | Array_unsafe_set
  | Array_set_addr
  | Int_compare
  | String_length
  | Bytes_length
  | Hash
  | Compare
  | Equal
  | Notequal
  | Lessthan
  | Lessequal
  | Greaterthan
  | Greaterequal
  | String_compare
  | String_equal
  | String_notequal
  | String_lessthan
  | String_lessequal
  | String_greaterthan
  | String_greaterequal
  | Set_oo_id (* an object's id field, from the same counter *)
  | String_get (* bounds-checked; out of range goes to the host, which raises *)
  | Bytes_get
  | Bytes_set
  | String_of_bytes (* a copy, like Bytes_of_string *)
  | Create_bytes (* uninitialised; a negative length goes to the host *)
  | Blit_string (* byte by byte, backwards if the copy overlaps upwards *)
  | Blit_bytes
  (* Weak arrays and ephemerons, held strongly: [link; data; key 0; ...],
     an empty slot holding Atom(251). *)
  | Weak_create
  | Ephe_create
  | Weak_get
  | Weak_get_copy
  | Ephe_get_key
  | Ephe_get_key_copy
  | Weak_check
  | Ephe_check_key
  | Ephe_set_key
  | Ephe_unset_key
  | Weak_blit
  | Ephe_blit_key
  | Ephe_get_data
  | Ephe_get_data_copy
  | Ephe_check_data
  | Ephe_set_data
  | Ephe_unset_data
  | Ephe_blit_data
  (* Blocks, arrays and atomics; float arrays go to the host. *)
  | Obj_dup
  | Array_make
  | Make_vect
  | Array_sub
  | Array_fill
  | Atomic_load_field
  | Atomic_fetch_add_field
  | Atomic_cas_field
  (* Bytes in place, and byte bigarrays (kinds int8, uint8 and char; not
     views); other kinds go to the host. *)
  | Fill_bytes
  | Ba_dim_1
  | Ba_set_1
  | Ba_unsafe_set_1
  (* Channels on the console (fds 1 and 2) while the stdio register says so;
     otherwise the host's. *)
  | Ml_output
  | Ml_output_bytes
  | Ml_output_char
  | Ml_flush
  | Ml_input_char (* fd 0: the console's line editor *)
  | Ml_input
  (* The image's environment table (needs a static area). *)
  | Getenv
  | Getenv_opt
  (* Small ones: domain-local storage, Obj, let rec's dummies, float arrays
     (made, not computed), named values, the standard channels. *)
  | Domain_dls_get
  | Domain_dls_set
  | Domain_dls_compare_and_set
  | Get_global_data
  | Obj_tag
  | Obj_raw_field
  | Int64_float_of_bits
  | Alloc_dummy
  | Update_dummy
  | Floatarray_create
  | Array_blit
  | Register_named_value
  | Ml_open_descriptor_in
  | Ml_open_descriptor_out
  | Ml_close_channel
  (* "%d" and decimal only; other formats, prefixes and errors to the host. *)
  | Ba_create (* 1-D *)
  (* The image's files (needs a static area): unknown paths to the host. *)
  | Sys_file_exists
  | Sys_read_directory
  | Sys_open
  (* From the image's files (runtime/intern.c's formats, 32-bit only;
     code pointers, objects and the rest to the host). *)
  | Input_value
  | Realloc_global
  | Lazy_update_to_forward
  | Lazy_update_to_forcing
  | Lazy_reset_to_lazy
  | Obj_block
  | Ba_sub
  | Ba_blit
  | Reify_bytecode
  (* Floats (Fpu); in [float_kinds]' order. *)
  | Add_float
  | Sub_float
  | Mul_float
  | Div_float
  | Float_of_int
  | Int_of_float
  | Neg_float
  | Abs_float
  | Eq_float
  | Neq_float
  | Lt_float
  | Le_float
  | Gt_float
  | Ge_float
  | Float_compare
  | Classify_float
  | Sqrt_float
  | Power_float
  | Sys_exit
  | Sys_get_stdlib_dirs
  | Sys_time
  (* The firmware's intrinsics (firmware/): memory by word address, as a
     value or as a raw int, and pointers to and from word addresses. *)
  | Zinc_load
  | Zinc_load_int
  | Zinc_store
  | Zinc_store_int
  | Zinc_pointer
  | Zinc_address
  | Ba_get_1
  | Ba_unsafe_get_1
  | Atomic_exchange_field
[@@deriving compare, enumerate, equal, sexp_of]

let name = function
  | Ensure_stack_capacity -> "caml_ensure_stack_capacity"
  | Fresh_oo_id -> "caml_fresh_oo_id"
  | Bytes_of_string -> "caml_bytes_of_string"
  | Array_get -> "caml_array_get"
  | Array_unsafe_get -> "caml_array_unsafe_get"
  | Array_get_addr -> "caml_array_get_addr"
  | Array_set -> "caml_array_set"
  | Array_unsafe_set -> "caml_array_unsafe_set"
  | Array_set_addr -> "caml_array_set_addr"
  | Int_compare -> "caml_int_compare"
  | String_length -> "caml_ml_string_length"
  | Bytes_length -> "caml_ml_bytes_length"
  | Hash -> "caml_hash"
  | Compare -> "caml_compare"
  | Equal -> "caml_equal"
  | Notequal -> "caml_notequal"
  | Lessthan -> "caml_lessthan"
  | Lessequal -> "caml_lessequal"
  | Greaterthan -> "caml_greaterthan"
  | Greaterequal -> "caml_greaterequal"
  | String_compare -> "caml_string_compare"
  | String_equal -> "caml_string_equal"
  | String_notequal -> "caml_string_notequal"
  | String_lessthan -> "caml_string_lessthan"
  | String_lessequal -> "caml_string_lessequal"
  | String_greaterthan -> "caml_string_greaterthan"
  | String_greaterequal -> "caml_string_greaterequal"
  | Set_oo_id -> "caml_set_oo_id"
  | String_get -> "caml_string_get"
  | Bytes_get -> "caml_bytes_get"
  | Bytes_set -> "caml_bytes_set"
  | String_of_bytes -> "caml_string_of_bytes"
  | Create_bytes -> "caml_create_bytes"
  | Blit_string -> "caml_blit_string"
  | Blit_bytes -> "caml_blit_bytes"
  | Weak_create -> "caml_weak_create"
  | Ephe_create -> "caml_ephe_create"
  | Weak_get -> "caml_weak_get"
  | Weak_get_copy -> "caml_weak_get_copy"
  | Ephe_get_key -> "caml_ephe_get_key"
  | Ephe_get_key_copy -> "caml_ephe_get_key_copy"
  | Weak_check -> "caml_weak_check"
  | Ephe_check_key -> "caml_ephe_check_key"
  | Ephe_set_key -> "caml_ephe_set_key"
  | Ephe_unset_key -> "caml_ephe_unset_key"
  | Weak_blit -> "caml_weak_blit"
  | Ephe_blit_key -> "caml_ephe_blit_key"
  | Ephe_get_data -> "caml_ephe_get_data"
  | Ephe_get_data_copy -> "caml_ephe_get_data_copy"
  | Ephe_check_data -> "caml_ephe_check_data"
  | Ephe_set_data -> "caml_ephe_set_data"
  | Ephe_unset_data -> "caml_ephe_unset_data"
  | Ephe_blit_data -> "caml_ephe_blit_data"
  | Obj_dup -> "caml_obj_dup"
  | Array_make -> "caml_array_make"
  | Make_vect -> "caml_make_vect"
  | Array_sub -> "caml_array_sub"
  | Array_fill -> "caml_array_fill"
  | Atomic_load_field -> "caml_atomic_load_field"
  | Atomic_fetch_add_field -> "caml_atomic_fetch_add_field"
  | Atomic_cas_field -> "caml_atomic_cas_field"
  | Fill_bytes -> "caml_fill_bytes"
  | Ba_dim_1 -> "caml_ba_dim_1"
  | Ba_set_1 -> "caml_ba_set_1"
  | Ba_unsafe_set_1 -> "caml_ba_unsafe_set_1"
  | Ml_output -> "caml_ml_output"
  | Ml_output_bytes -> "caml_ml_output_bytes"
  | Ml_output_char -> "caml_ml_output_char"
  | Ml_flush -> "caml_ml_flush"
  | Ml_input_char -> "caml_ml_input_char"
  | Ml_input -> "caml_ml_input"
  | Getenv -> "caml_sys_getenv"
  | Getenv_opt -> "caml_sys_getenv_opt"
  | Domain_dls_get -> "caml_domain_dls_get"
  | Domain_dls_set -> "caml_domain_dls_set"
  | Domain_dls_compare_and_set -> "caml_domain_dls_compare_and_set"
  | Get_global_data -> "caml_get_global_data"
  | Obj_tag -> "caml_obj_tag"
  | Obj_raw_field -> "caml_obj_raw_field"
  | Int64_float_of_bits -> "caml_int64_float_of_bits"
  | Alloc_dummy -> "caml_alloc_dummy"
  | Update_dummy -> "caml_update_dummy"
  | Floatarray_create -> "caml_floatarray_create"
  | Array_blit -> "caml_array_blit"
  | Register_named_value -> "caml_register_named_value"
  | Ml_open_descriptor_in -> "caml_ml_open_descriptor_in"
  | Ml_open_descriptor_out -> "caml_ml_open_descriptor_out"
  | Ml_close_channel -> "caml_ml_close_channel"
  | Ba_create -> "caml_ba_create"
  | Sys_file_exists -> "caml_sys_file_exists"
  | Sys_read_directory -> "caml_sys_read_directory"
  | Sys_open -> "caml_sys_open"
  | Input_value -> "caml_input_value"
  | Realloc_global -> "caml_realloc_global"
  | Lazy_update_to_forward -> "caml_lazy_update_to_forward"
  | Lazy_update_to_forcing -> "caml_lazy_update_to_forcing"
  | Lazy_reset_to_lazy -> "caml_lazy_reset_to_lazy"
  | Obj_block -> "caml_obj_block"
  | Ba_sub -> "caml_ba_sub"
  | Ba_blit -> "caml_ba_blit"
  | Reify_bytecode -> "caml_reify_bytecode"
  | Add_float -> "caml_add_float"
  | Sub_float -> "caml_sub_float"
  | Mul_float -> "caml_mul_float"
  | Div_float -> "caml_div_float"
  | Float_of_int -> "caml_float_of_int"
  | Int_of_float -> "caml_int_of_float"
  | Neg_float -> "caml_neg_float"
  | Abs_float -> "caml_abs_float"
  | Eq_float -> "caml_eq_float"
  | Neq_float -> "caml_neq_float"
  | Lt_float -> "caml_lt_float"
  | Le_float -> "caml_le_float"
  | Gt_float -> "caml_gt_float"
  | Ge_float -> "caml_ge_float"
  | Float_compare -> "caml_float_compare"
  | Classify_float -> "caml_classify_float"
  | Sqrt_float -> "caml_sqrt_float"
  | Power_float -> "caml_power_float"
  | Sys_exit -> "caml_sys_exit"
  | Sys_get_stdlib_dirs -> "caml_sys_get_stdlib_dirs"
  | Sys_time -> "caml_sys_time"
  | Zinc_load -> "zinc_load"
  | Zinc_load_int -> "zinc_load_int"
  | Zinc_store -> "zinc_store"
  | Zinc_store_int -> "zinc_store_int"
  | Zinc_pointer -> "zinc_pointer"
  | Zinc_address -> "zinc_address"
  | Ba_get_1 -> "caml_ba_get_1"
  | Ba_unsafe_get_1 -> "caml_ba_unsafe_get_1"
  | Atomic_exchange_field -> "caml_atomic_exchange_field"
;;

let id t = Option.value_exn (List.findi all ~f:(fun _ p -> equal p t)) |> fst

(* Boxed integer operations (caml_int32_add, caml_int64_shift_left, ...),
   in hardware too. Their ids are a block of 32 per kind from [boxed_base],
   so that the core decodes kind and operation with shifts. *)
module Boxed = struct
  type kind =
    | Int32
    | Int64
    | Nativeint
  [@@deriving compare, enumerate, equal, sexp_of]

  type op =
    | Add
    | Sub
    | Mul
    | Div
    | Mod
    | And
    | Or
    | Xor
    | Shift_left
    | Shift_right
    | Shift_right_unsigned
    | Neg
    | Of_int (* tagged int in *)
    | To_int (* tagged int out *)
    | Compare (* tagged int out *)
    | Of_int32 (* an int32 in *)
    | To_int32 (* an int32 out *)
    | Of_nativeint
    | To_nativeint
  [@@deriving compare, enumerate, equal, sexp_of]

  let kind_index = function
    | Int32 -> 0
    | Int64 -> 1
    | Nativeint -> 2
  ;;

  let op_index op = Option.value_exn (List.findi all_of_op ~f:(fun _ o -> equal_op o op)) |> fst

  let kind_name = function
    | Int32 -> "int32"
    | Int64 -> "int64"
    | Nativeint -> "nativeint"
  ;;

  let op_name = function
    | Add -> "add"
    | Sub -> "sub"
    | Mul -> "mul"
    | Div -> "div"
    | Mod -> "mod"
    | And -> "and"
    | Or -> "or"
    | Xor -> "xor"
    | Shift_left -> "shift_left"
    | Shift_right -> "shift_right"
    | Shift_right_unsigned -> "shift_right_unsigned"
    | Neg -> "neg"
    | Of_int -> "of_int"
    | To_int -> "to_int"
    | Compare -> "compare"
    | Of_int32 -> "of_int32"
    | To_int32 -> "to_int32"
    | Of_nativeint -> "of_nativeint"
    | To_nativeint -> "to_nativeint"
  ;;

  let name kind op = "caml_" ^ kind_name kind ^ "_" ^ op_name op
  let base = 256
  let id kind op = base + (32 * kind_index kind) + op_index op

  (* Operands: how many, and whether the first is a tagged int, an int32 or
     a nativeint rather than this kind; whether the second is a tagged int
     (a shift count). *)
  let arity = function
    | Add | Sub | Mul | Div | Mod | And | Or | Xor | Shift_left | Shift_right
    | Shift_right_unsigned | Compare -> 2
    | Neg | Of_int | To_int | Of_int32 | To_int32 | Of_nativeint | To_nativeint -> 1
  ;;

  let all = List.concat_map all_of_kind ~f:(fun k -> List.map all_of_op ~f:(fun o -> k, o))

  let of_name n =
    List.find all ~f:(fun (k, o) -> String.equal (name k o) n)
    (* Only the conversions that exist. *)
    |> Option.filter ~f:(fun (k, o) ->
      match k, o with
      | Int32, (Of_int32 | To_int32) -> false
      | Nativeint, (Of_nativeint | To_nativeint) -> false
      | Int32, (Of_nativeint | To_nativeint) -> false
      | _ -> true)
  ;;
end

(* Devices: ZINC's own primitives, not OCaml's, for the board's I/O port.
   Registers have 16-bit addresses and hold OCaml ints; the board decides
   what each address is (see Io_map). A program declares them with

     external io_read : int -> int = "zinc_io_read"
     external io_write : int -> int -> unit = "zinc_io_write"

   tools/zinc_io.c gives the reference runtime the same primitives, with the
   test registers only. *)
module Device = struct
  type t =
    | Io_read (* address -> value *)
    | Io_write (* address, value -> unit *)
    | Io_read_bytes (* address, bytes, offset, length -> unit: [length] reads *)
    | Io_write_bytes (* address, bytes, offset, length -> unit: [length] writes *)
  [@@deriving compare, enumerate, equal, sexp_of]

  let name = function
    | Io_read -> "zinc_io_read"
    | Io_write -> "zinc_io_write"
    | Io_read_bytes -> "zinc_io_read_bytes"
    | Io_write_bytes -> "zinc_io_write_bytes"
  ;;

  let base = 512
  let id t = base + (Option.value_exn (List.findi all ~f:(fun _ d -> equal d t)) |> fst)
  let of_name n = List.find all ~f:(fun d -> String.equal (name d) n)
end

(* Primitives whose answer doesn't depend on their arguments or on the
   program's state so far (Sys's constants, the configuration, argv, no-ops
   returning unit...): the image builder works out each answer, as the host
   would, into the layout's static area, and the core returns it from
   [Layout.static_base] + its index. Only in layouts with a static area. *)
module Static = struct
  let names =
    [ "caml_sys_const_backend_type"; "caml_sys_const_big_endian"; "caml_sys_const_word_size"
    ; "caml_sys_const_int_size"; "caml_sys_const_ostype_unix"; "caml_sys_const_ostype_win32"
    ; "caml_sys_const_ostype_cygwin"; "caml_sys_const_max_wosize"
    ; "caml_sys_const_standard_library_default"; "caml_sys_executable_name"
    ; "caml_sys_proc_self_exe"; "caml_sys_get_config"; "caml_sys_io_buffer_size"
    ; "caml_sys_temp_dir_name"; "caml_sys_argv"; "caml_zstd_initialize"
    ; "caml_ml_set_channel_name"; "caml_backtrace_status"; "caml_install_signal_handler"
      (* No backtraces are kept; one domain; the standard channels. *)
    ; "caml_get_exception_raw_backtrace"; "caml_restore_raw_backtrace"; "caml_record_backtrace"
    ; "caml_raw_backtrace_length"; "caml_convert_raw_backtrace"; "caml_get_current_callstack"
    ; "caml_ml_domain_id"; "caml_ml_domain_index"; "caml_recommended_domain_count"
    ; "caml_domain_count"; "caml_ml_domain_cpu_relax"; "caml_reset_afl_instrumentation"
    ; "caml_ml_out_channels_list"
      (* The toplevel's own symbol tables, from its executable. *)
    ; "caml_dynlink_get_bytecode_sections"; "caml_dynlink_get_current_libs"
      (* The code stays; no C libraries to close. *)
    ; "caml_static_release_bytecode"; "caml_dynlink_close_lib"
    ]
  ;;

  let base = 768
  let count = List.length names

  (* The static area's words after the answers: tables of [key 0; value 0;
     key 1; ...] (strings, but for directories' values, arrays of names):
     the environment; files, path to contents; directories, path to the
     names of their files. Then the open files: [fd_slots] pairs of words
     from [fd_table], fd [first_fd] + k being slot k's: the file's index
     (-1, free) and the read position (ints). Opening takes the lowest free
     slot, as Unix gives the lowest free fd. *)
  let environment_slot = count
  let files_slot = count + 1
  let directories_slot = count + 2
  let fd_table = count + 3
  let fd_slots = 16
  let first_fd = 3

  (* Then for caml_reify_bytecode: the top of the code (an int: where the
     next compiled code goes), the number of the program's primitives, and
     the id each is renumbered to, by its index in the program's PRIM
     table (as [Image.renumber_primitives]). *)
  let code_top = fd_table + (2 * fd_slots)

  (* With firmware: a code pointer to each entry's stub (at most
     [firmware_slots]). *)
  let firmware_stubs = code_top + 1
  let firmware_slots = 256

  (* Without a host (the core's standalone input), a primitive the core
     can't do raises the exception the image builder made for it here,
     Failure "<name>: not available without a host", by the program's
     primitive index; [failure_generic] for any other. *)
  let failure_generic = firmware_stubs + firmware_slots
  let primitive_count = failure_generic + 1
  let primitive_ids = primitive_count + 1
  let max_primitives = 2048
  let failures = primitive_ids + max_primitives

  (* Standalone, a C_CALL1-5 the core gives to the host calls the firmware's
     fallback for it instead (Primitive.fallbacks), if there is one: a code
     pointer to its stub, by the C_CALL's id (a core primitive's, or
     host_base + the program's index); 0 for none. *)
  let fallbacks = failures + max_primitives
  let fallback_slots = 0x2000 + max_primitives
  let first_free = fallbacks + fallback_slots

  (* Primitives that need the static area besides these. *)
  let also_needed_by =
    [ "caml_sys_getenv"; "caml_sys_getenv_opt"; "caml_sys_file_exists"; "caml_sys_read_directory"
    ; "caml_sys_open" ]
  ;;
  let id name = Option.map (List.findi names ~f:(fun _ n -> String.equal n name)) ~f:(fun (i, _) -> base + i)
end

(* The id the core knows a primitive by, if it implements it. *)
let id_of_name n =
  match List.find all ~f:(fun p -> String.equal (name p) n) with
  | Some p -> Some (id p)
  | None ->
    (match Boxed.of_name n with
     | Some (k, o) -> Some (Boxed.id k o)
     | None ->
       (match Device.of_name n with
        | Some d -> Some (Device.id d)
        | None -> Static.id n))
;;

(* The float primitives in the core's order of kinds: the four
   arithmetic ones (the FPU's ops), the conversions, sign changes, then
   comparisons. *)
let float_kinds =
  [ Add_float; Sub_float; Mul_float; Div_float; Float_of_int; Int_of_float; Neg_float; Abs_float; Eq_float; Neq_float; Lt_float; Le_float; Gt_float; Ge_float; Float_compare; Classify_float; Sqrt_float; Power_float ]
;;

let unsupported = 0xFFFF

(* Primitives the core doesn't implement: [host_base] + the primitive's
   index in the program's PRIM table, so that the host can name the
   primitive from the C_CALL alone (the core reports it with each host
   call), in code compiled at run time too. *)
let host_base = 0x2000

(* Primitives the firmware (firmware/) implements, in the order of its table
   of entry points: a C_CALL to one calls it (in images with firmware). *)
(* Primitives the firmware does when the core can't and there's no host
   (standalone): files on the SD card (firmware/fw_files.ml). A program's
   C_CALLs to them stay the core's or the host's; standalone, the core's
   fallback to the host calls the firmware's instead (Static.fallbacks).
   Name and arity, in the firmware's table after its entries. *)
let fallbacks =
  [ "caml_sys_open", 3
  ; "caml_sys_close", 1
  ; "caml_ml_input", 4
  ; "caml_ml_input_char", 1
  ; "caml_ml_input_scan_line", 1
  ; "caml_ml_output", 4
  ; "caml_ml_output_bytes", 4
  ; "caml_ml_output_char", 2
  ; "caml_ml_flush", 1
  ; "caml_ml_close_channel", 1
  ; "caml_ml_seek_in", 2
  ; "caml_ml_seek_out", 2
  ; "caml_ml_pos_in", 1
  ; "caml_ml_pos_out", 1
  ; "caml_ml_channel_size", 1
  ; "caml_ml_seek_in_64", 2
  ; "caml_ml_seek_out_64", 2
  ; "caml_ml_pos_in_64", 1
  ; "caml_ml_pos_out_64", 1
  ; "caml_ml_channel_size_64", 1
  ; "caml_sys_file_exists", 1
  ; "caml_sys_is_directory", 1
  ; "caml_sys_is_regular_file", 1
  ; "caml_sys_remove", 1
  ; "caml_sys_rename", 2
  ; "caml_sys_mkdir", 2
  ; "caml_sys_rmdir", 1
  ; "caml_sys_read_directory", 1
  ; "caml_sys_getcwd", 1
  ; "caml_sys_chdir", 1
  ; (* firmware/fw_misc.ml *)
    "caml_floor_float", 1
  ; "caml_ceil_float", 1
  ; "caml_trunc_float", 1
  ; "caml_round_float", 1
  ; "caml_copysign_float", 2
  ; "caml_nextafter_float", 2
  ; "caml_signbit_float", 1
  ; "caml_frexp_float", 1
  ; "caml_ldexp_float", 2
  ; "caml_fmod_float", 2
  ; "caml_modf_float", 1
  ; "caml_int64_of_float", 1
  ; "caml_int64_to_float", 1
  ; "caml_int32_of_float", 1
  ; "caml_int32_to_float", 1
  ; "caml_nativeint_of_float", 1
  ; "caml_nativeint_to_float", 1
  ; "caml_string_get16", 2
  ; "caml_string_get32", 2
  ; "caml_string_get64", 2
  ; "caml_bytes_get16", 2
  ; "caml_bytes_get32", 2
  ; "caml_bytes_get64", 2
  ; "caml_bytes_set16", 3
  ; "caml_bytes_set32", 3
  ; "caml_bytes_set64", 3
  ; "caml_bswap16", 1
  ; "caml_int32_bswap", 1
  ; "caml_int64_bswap", 1
  ; "caml_nativeint_bswap", 1
  ; "caml_array_get", 2
  ; "caml_array_unsafe_get", 2
  ; "caml_array_set", 3
  ; "caml_array_unsafe_set", 3
  ; "caml_make_vect", 2
  ; "caml_array_make", 2
  ; "caml_floatarray_make", 2
  ; "caml_array_create_float", 1
  ; "caml_array_sub", 3
  ; "caml_array_fill", 4
  ; "caml_array_blit", 5
  ; "caml_array_append", 2
  ; "caml_array_concat", 1
  ; "caml_array_of_uniform_array", 1
  ; "caml_floatarray_get", 2
  ; "caml_floatarray_set", 3
  ; "caml_floatarray_unsafe_get", 2
  ; "caml_floatarray_unsafe_set", 3
  ; "caml_floatarray_blit", 5
  ; "caml_floatarray_fill", 4
  ; "caml_floatarray_sub", 3
  ; "caml_floatarray_append", 2
  ; "caml_floatarray_concat", 1
  ; "caml_gc_stat", 1
  ; "caml_gc_quick_stat", 1
  ; "caml_gc_counters", 1
  ; "caml_gc_full_major", 1
  ; "caml_gc_major", 1
  ; "caml_gc_minor", 1
  ; "caml_gc_compaction", 1
  ; "caml_gc_minor_words", 1
  ; "caml_final_register", 2
  ; "caml_final_register_called_without_value", 2
  ; "caml_final_release", 1
  ; (* firmware/fw_libm.ml *)
    "caml_exp_float", 1
  ; "caml_log_float", 1
  ; "caml_log10_float", 1
  ; "caml_log2_float", 1
  ; "caml_log1p_float", 1
  ; "caml_expm1_float", 1
  ; "caml_exp2_float", 1
  ; "caml_sin_float", 1
  ; "caml_cos_float", 1
  ; "caml_tan_float", 1
  ; "caml_asin_float", 1
  ; "caml_acos_float", 1
  ; "caml_atan_float", 1
  ; "caml_atan2_float", 2
  ; "caml_sinh_float", 1
  ; "caml_cosh_float", 1
  ; "caml_tanh_float", 1
  ; "caml_asinh_float", 1
  ; "caml_acosh_float", 1
  ; "caml_atanh_float", 1
  ; "caml_hypot_float", 2
  ; "caml_cbrt_float", 1
  ; "caml_power_float", 2
  ; (* firmware/fw_extra.ml *)
    "caml_ba_get_1", 2
  ; "caml_ba_unsafe_get_1", 2
  ; "caml_ba_set_1", 3
  ; "caml_ba_unsafe_set_1", 3
  ; "caml_lxm_next", 1
  ; "caml_sys_random_seed", 1
  ; "caml_md5_string", 3
  ; "caml_md5_bytes", 3
  ; "caml_hexstring_of_float", 3
  ; (* firmware/fw_compare.ml: what the core's compare leaves to the host *)
    "caml_compare", 2
  ; "caml_equal", 2
  ; "caml_notequal", 2
  ; "caml_lessthan", 2
  ; "caml_lessequal", 2
  ; "caml_greaterthan", 2
  ; "caml_greaterequal", 2
  ; (* firmware/fw_bigstring.ml: one core's synchronisation, bigarrays' shape *)
    "caml_ml_mutex_new", 1
  ; "caml_ml_mutex_lock", 1
  ; "caml_ml_mutex_unlock", 1
  ; "caml_ml_mutex_try_lock", 1
  ; "caml_ml_condition_new", 1
  ; "caml_ml_condition_wait", 2
  ; "caml_ml_condition_signal", 1
  ; "caml_ml_condition_broadcast", 1
  ; "caml_atomic_exchange_field", 3
  ; "caml_atomic_make_contended", 1
  ; "caml_ba_dim", 2
  ; "caml_ba_kind", 1
  ; "caml_ba_num_dims", 1
  ; "caml_alloc_dummy_lazy", 1
  ; "caml_update_dummy_lazy", 2
  ; "caml_lazy_make_forward", 1
  ; "caml_ml_input_bigarray", 4
  ; "caml_dynlink_open_lib", 1
  ; "caml_dynlink_lookup_symbol", 2
  ; (* firmware/fw_intern.ml: input_value from the card's files *)
    "caml_input_value", 1
  ; "caml_input_value_from_bytes", 2
  ; "caml_ml_input_int", 1
  ; "caml_ml_output_int", 2
  ; (* firmware/fw_extern.ml: Marshal's output *)
    "caml_output_value", 3
  ; "caml_output_value_to_bytes", 2
  ; "caml_output_value_to_string", 2
  ; "caml_output_value_to_buffer", 5
  ; "caml_marshal_data_size", 2
  ]
;;

module Firmware = struct
  (* Name and arity: the primitives a program's C_CALLs go to the firmware
     for. *)
  let direct =
    [ "caml_int64_format", 2
    ; "caml_lex_engine", 3
    ; "caml_new_lex_engine", 3
    ; "caml_format_float", 2
    ; "caml_float_of_string", 1
    ; "caml_format_int", 2
    ; "caml_int_of_string", 1
    ; "caml_int32_format", 2
    ; "caml_int32_of_string", 1
    ; "caml_int64_of_string", 1
    ; "caml_nativeint_format", 2
    ; "caml_nativeint_of_string", 1
    ; "caml_install_signal_handler", 2
    ; (* not a primitive: the core calls it on Ctrl-C *)
      "zinc_break", 1
    ; (* effects (firmware/fw_fibers.ml) *)
      "caml_alloc_stack", 3
    ; "caml_continuation_use_noexc", 1
    ; "caml_continuation_use_and_update_handler_noexc", 4
    ; "caml_get_continuation_callstack", 2
    ; (* Eio's libraries: bigstrings, bigstringaf, cstruct, mtime
         (firmware/fw_bigstring.ml) *)
      "bigstringaf_blit_to_bytes", 5
    ; "bigstringaf_blit_from_bytes", 5
    ; "bigstringaf_blit_to_bigstring", 5
    ; "bigstringaf_memcmp_bigstring", 5
    ; "bigstringaf_memcmp_string", 5
    ; "bigstringaf_memchr", 4
    ; "caml_blit_bigstring_to_string", 5
    ; "caml_blit_string_to_bigstring", 5
    ; "caml_blit_bigstring_to_bigstring", 5
    ; "caml_compare_bigstring", 5
    ; "caml_fill_bigstring", 4
    ; "caml_check_alignment_bigstring", 3
    ; "caml_ba_uint8_get16", 2
    ; "caml_ba_uint8_get32", 2
    ; "caml_ba_uint8_get64", 2
    ; "caml_ba_uint8_set16", 3
    ; "caml_ba_uint8_set32", 3
    ; "caml_ba_uint8_set64", 3
    ; "ocaml_mtime_clock_now_ns", 1
    ; "ocaml_mtime_clock_elapsed_ns", 1
    ; "ocaml_mtime_clock_period_ns", 1
    ; (* not a primitive: the board's clock for files' times (Ntp) *)
      "zinc_set_clock", 1
    ; "caml_runtime_events_user_register", 3
    ; "caml_runtime_events_user_write", 3
    ; "caml_ml_runtime_events_are_active", 1
    ]
  ;;

  (* The firmware's table: those, then the fallbacks. *)
  let entries = direct @ fallbacks
  let names = List.map direct ~f:fst
  let base = 0x1800
  let count = List.length entries

  (* Each entry's stub is [1 lsl stub_bits] words of code after the last's. *)
  let stub_bits = 6
  let () = assert (count <= Static.firmware_slots)

  (* A program's C_CALL to [name]: the firmware's id. *)
  let id name =
    Option.map (List.findi names ~f:(fun _ n -> String.equal n name)) ~f:(fun (k, _) -> base + k)
  ;;

  (* [name]'s fallback: its index in the table. *)
  let fallback_index name =
    Option.map
      (List.findi entries ~f:(fun k (n, _) -> k >= List.length direct && String.equal n name))
      ~f:fst
  ;;
end

(* The name a C_CALL's (renumbered) operand stands for, given the
   program's PRIM table. *)
let name_of_id =
  let table =
    lazy
      (let t = Hashtbl.create (module Int) in
       List.iter all ~f:(fun p -> Hashtbl.set t ~key:(id p) ~data:(name p));
       List.iter Boxed.all ~f:(fun (k, o) -> Hashtbl.set t ~key:(Boxed.id k o) ~data:(Boxed.name k o));
       List.iter Device.all ~f:(fun d -> Hashtbl.set t ~key:(Device.id d) ~data:(Device.name d));
       List.iter Static.names ~f:(fun n ->
         Hashtbl.set t ~key:(Option.value_exn (Static.id n)) ~data:n);
       t)
  in
  fun ~primitives id ->
    if id >= host_base && id - host_base < Array.length primitives
    then Some primitives.(id - host_base)
    else Hashtbl.find (Lazy.force table) id
;;
