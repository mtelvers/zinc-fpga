(* The C primitives the core implements in hardware.

   The bytecode refers to C primitives by their index in the executable's PRIM
   section, which differs from program to program. The host's image builder
   renumbers every C_CALL operand into this fixed list ([id]); primitives the
   core doesn't implement get [unsupported], and the core halts on them. *)

open! Base

type t =
  | Ensure_stack_capacity (* the stack is fixed-size: nothing to do *)
[@@deriving compare, enumerate, equal, sexp_of]

let name = function
  | Ensure_stack_capacity -> "caml_ensure_stack_capacity"
;;

let id t = Option.value_exn (List.findi all ~f:(fun _ p -> equal p t)) |> fst
let of_name n = List.find all ~f:(fun p -> String.equal (name p) n)
let unsupported = 0xFFFF
