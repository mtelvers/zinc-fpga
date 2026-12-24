(* Effects' primitives (runtime/fiber.c), on ZINC's fibres (Zinc_isa.Layout:
   fixed slots, each with a record of 8 words at its top): a new stack for
   Effect.Deep's handlers, and continuations taken (once). As the host's
   (host/host_calls.ml), through the core's memory intrinsics. A stack is
   handled as its record's word address r: the handle, 4r + 1, is the OCaml
   int 2r. *)

external load_int : int -> int = "zinc_load_int"
external store : int -> Obj.t -> unit = "zinc_store"
external store_int : int -> int -> unit = "zinc_store_int"

let record k = Fw_layout.fiber_record0 + (k * Fw_layout.fiber_words)
let handle r : Obj.t = Obj.repr (2 * r)
let record_of_handle (h : Obj.t) : int = (Obj.obj h : int) / 2

(* The null stack: raw 1, the int 0. *)
let null_stack : Obj.t = Obj.repr 0

(* caml_alloc_stack: the first free slot, its record set up with the three
   handlers and an empty stack (just the trap offset RESUME restores). *)
let alloc_stack (hval : Obj.t) (hexn : Obj.t) (heff : Obj.t) : Obj.t =
  let rec free k =
    if k = Fw_layout.fiber_slots
    then raise Out_of_memory
    else if load_int (record k + Fw_layout.record_live) = 0
    then record k
    else free (k + 1)
  in
  let r = free 0 in
  store (r + Fw_layout.record_handle_value) hval;
  store (r + Fw_layout.record_handle_exn) hexn;
  store (r + Fw_layout.record_handle_effect) heff;
  store_int (r + Fw_layout.record_parent) 1;
  store (r - 1) (Obj.repr 1);
  store_int (r + Fw_layout.record_sp) (r - 1);
  store_int (r + Fw_layout.record_live) 1;
  handle r
;;

(* caml_continuation_use_noexc: the continuation's stack, once. *)
let continuation_use (k : Obj.t) : Obj.t =
  let v = Obj.field k 0 in
  Obj.set_field k 0 null_stack;
  v
;;

(* caml_continuation_use_and_update_handler_noexc: and its last fibre's
   handlers replaced. *)
let continuation_use_and_update_handler (k : Obj.t) (hval : Obj.t) (hexn : Obj.t) (heff : Obj.t)
  : Obj.t
  =
  let stack = continuation_use k in
  if stack != null_stack
  then (
    let r = record_of_handle (Obj.field k 1) in
    store (r + Fw_layout.record_handle_value) hval;
    store (r + Fw_layout.record_handle_exn) hexn;
    store (r + Fw_layout.record_handle_effect) heff);
  stack
;;

let get_continuation_callstack (_ : Obj.t) (_ : int) : Obj.t = Obj.repr [||]
