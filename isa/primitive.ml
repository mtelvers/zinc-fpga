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
;;

let id t = Option.value_exn (List.findi all ~f:(fun _ p -> equal p t)) |> fst
let of_name n = List.find all ~f:(fun p -> String.equal (name p) n)
let unsupported = 0xFFFF
