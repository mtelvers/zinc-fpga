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
;;

let id t = Option.value_exn (List.findi all ~f:(fun _ p -> equal p t)) |> fst
let of_name n = List.find all ~f:(fun p -> String.equal (name p) n)
let unsupported = 0xFFFF
