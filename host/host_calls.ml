(* C primitives run on the host, for host calls (see [Zinc_fpga.Core]).

   The same code serves the simulated core (Lockstep) and the board (zinc),
   through [memory]. A primitive gets its arguments as 32-bit values and
   returns a value; it may allocate up to [Core.host_reserve] words at the heap
   pointer it is given, and returns the new heap pointer.

   Representations, chosen to have the same shape as ocamlrun's:
   - a channel is a custom block [ custom_channel; fd ] (ocamlrun: a custom
     block pointing at a struct channel);
   - a float is a double block of two words, low word first. *)

open! Base
open Zinc_fpga

type memory =
  { read_word : int -> int
  ; write_word : int -> int -> unit
  }

(* Where program output goes. *)
type output =
  { write : fd:int -> string -> unit
  ; flush : fd:int -> unit
  }

exception Unsupported of string

type call =
  { memory : memory
  ; mutable heap : int
  ; limit : int
  }

let alloc c ~tag fields =
  let size = List.length fields in
  if c.heap + 1 + size > c.limit
  then failwith "host call: allocated more than Core.host_reserve words";
  let block = c.heap in
  c.memory.write_word block (Layout.header ~size ~tag);
  List.iteri fields ~f:(fun n v -> c.memory.write_word (block + 1 + n) (v land Layout.mask32));
  c.heap <- block + 1 + size;
  Layout.pointer ~word:(block + 1)
;;

let field c v n = c.memory.read_word (Layout.word_of_pointer v + n)

(* The bytes of a string or bytes value. *)
let string_value c v = Heap.string_of_block ~read_word:c.memory.read_word (Layout.word_of_pointer v)

let channel c ~fd = alloc c ~tag:Layout.custom_tag [ Layout.custom_channel; Layout.val_int fd ]
let channel_fd c chan = Layout.int_of_value (field c chan 1)
let unit = Layout.val_unit

let run ~(output : output) c name (args : int list) =
  let int n = Layout.int_of_value (List.nth_exn args n) in
  let arg n = List.nth_exn args n in
  match name with
  | "caml_register_named_value" -> unit
  | "caml_ml_open_descriptor_in" | "caml_ml_open_descriptor_out" -> channel c ~fd:(int 0)
  | "caml_ml_out_channels_list" ->
    (* stdout and stderr: [stdout; stderr]. *)
    let cons hd tl = alloc c ~tag:0 [ hd; tl ] in
    let stderr = channel c ~fd:2 in
    let stdout = channel c ~fd:1 in
    cons stdout (cons stderr (Layout.val_int 0))
  | "caml_ml_flush" ->
    output.flush ~fd:(channel_fd c (arg 0));
    unit
  | "caml_ml_output" | "caml_ml_output_bytes" ->
    let s = string_value c (arg 1) in
    output.write ~fd:(channel_fd c (arg 0)) (String.sub s ~pos:(int 2) ~len:(int 3));
    unit
  | "caml_ml_output_char" ->
    output.write ~fd:(channel_fd c (arg 0)) (String.of_char (Char.of_int_exn (int 1 land 0xFF)));
    unit
  | "caml_ml_string_length" | "caml_ml_bytes_length" ->
    Layout.val_int (String.length (string_value c (arg 0)))
  | "caml_atomic_load_field" -> field c (arg 0) (int 1)
  | "caml_int64_float_of_bits" ->
    (* An Int64 custom block is [ custom_int64; low; high ]. *)
    alloc c ~tag:Layout.double_tag [ field c (arg 0) 1; field c (arg 0) 2 ]
  | _ -> raise (Unsupported name)
;;

(* The arguments of the C call at [pc]: accu, then the stack from [sp]. *)
let arguments ~(image : Image.t) ~memory ~pc ~accu ~sp =
  let nargs =
    match Opcode.of_int image.code.(pc) with
    | Some C_CALL1 -> 1
    | Some C_CALL2 -> 2
    | Some C_CALL3 -> 3
    | Some C_CALL4 -> 4
    | Some C_CALL5 -> 5
    | Some C_CALLN -> image.code.(pc + 1)
    | _ -> failwith (Printf.sprintf "host call at pc %d: not a C_CALL" pc)
  in
  accu :: List.init (nargs - 1) ~f:(fun n -> memory.read_word (sp + n))
;;

(* Handle the host call the core is waiting on. Returns (result, new heap). *)
let handle ~image ~memory ~output ~pc ~accu ~sp ~heap =
  let name =
    match List.Assoc.find image.Image.primitive_at pc ~equal:Int.equal with
    | Some name -> name
    | None -> failwith (Printf.sprintf "host call at pc %d: no primitive recorded" pc)
  in
  let c = { memory; heap; limit = heap + Core.host_reserve } in
  let result = run ~output c name (arguments ~image ~memory ~pc ~accu ~sp) in
  result, c.heap
;;
