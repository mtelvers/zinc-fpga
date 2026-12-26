(* Memory layout and value representation, shared by the hardware and the host
   tools that build memory images.

   Values are 32 bits, as in 32-bit OCaml:
   - an integer n is (n lsl 1) lor 1, so ints are 31 bits;
   - a pointer is the *byte* address of a block's first field (always a multiple
     of 4), so bit 0 distinguishes the two;
   - a block's header is the word before its first field:
     wosize (22 bits) | colour (2 bits) | tag (8 bits).

   Data memory is word-addressed:
   - word 0 is unused, so a zero pointer never points at a valid block;
   - words [atom_base, atom_base + 256) are the headers of the 256 zero-sized
     "atoms", like the runtime's caml_atom_table;
   - from [heap_start], two semispaces of [semispace_words] each for the
     copying garbage collector; the heap allocates upwards in one of them;
   - below [stack_top], [stack_words] of stacks: [fiber_slots] fiber stacks of
     [fiber_words] each, then the main stack, which starts at [stack_top] and
     grows downwards (the first push writes word stack_top - 1);
   - the top [record_words] words are the main stack's record.

   Every stack (OCaml 5's struct stack_info) ends in a record of
   [record_words] words, and the stack's high end, where it starts, is the
   record's address. A stack's handle (Val_ptr) is the record's byte address
   plus 1, so the collector sees it as an integer and NULL (no stack) is 1. *)

open! Base

let word_bits = 32
let pointer_of_word w = w * 4
(* Address widths, the same whatever the memory: code word addresses
   (2M words, 8 MiB: room for large programs; the toplevel with Eio and
   cohttp-eio linked in was over 4) and data word addresses (16M words, 64 MiB). How much of each
   exists depends on the board ([t] below). On DDR2, code follows the data
   space (Memory.code_base_word): 64 MiB + 8 MiB of the 128 MiB. *)
let code_bits = 21
let data_bits = 24
(* Word 0 holds the domain-local storage root (Domain.DLS), a GC root that
   the host reads and writes for caml_domain_dls_get/set. *)
let dls_word = 0

(* Word 1 holds the named values (caml_register_named_value), another GC
   root: a list of (name, value) pairs that the host maintains. *)
let named_values_word = 1

(* Word 2 is a root for the host's own use: the toplevel's bytecode sections,
   built once (caml_dynlink_get_bytecode_sections). *)
let host_root_word = 2
let atom_base = 3
let heap_start = atom_base + 256

(* A stack record: the effect handlers (GC roots), the parent stack's handle
   (or 1), the saved sp of a stack that isn't running (a word address), and
   whether a fiber slot is in use. *)
let record_words = 8
let record_handle_value = 0
let record_handle_exn = 1
let record_handle_effect = 2
let record_parent = 3
let record_sp = 4
let record_live = 5

(* The sizes of a memory layout. *)
type t =
  { code_words : int
  ; data_words : int (* stack + heap *)
  ; stack_words : int (* main stack and fibers *)
  ; fiber_slots : int
  ; fiber_words : int
  ; static_words : int
    (* below the stacks, outside the semispaces: blocks the collector
       never moves, made when the image is built (Primitive.Static) *)
  }
[@@deriving sexp_of]

(* Block RAM only: 128 of the XC7A100T's 135 RAMB36s, 96 for code (enough
   for Printf, 51K words, and Hashtbl, 66K) and 32 for data. *)
let bram =
  { code_words = 96 * 1024
  ; data_words = 32 * 1024
  ; stack_words = 8192
  ; fiber_slots = 8
  ; fiber_words = 512
  ; static_words = 0
  }
;;

(* DDR2 behind caches: all of the address space, with a 1 MiB main stack
   and 64 fibers of 16 KiB. *)
let ddr =
  { code_words = 1 lsl code_bits
  ; data_words = 1 lsl data_bits
  ; stack_words = (256 * 1024) + (64 * 4096)
  ; fiber_slots = 64
  ; fiber_words = 4096
  ; static_words = 1 lsl 20
  }
;;

let stack_top t = t.data_words - record_words
let fiber_base t = stack_top t - t.stack_words
let main_stack_words t = t.stack_words - (t.fiber_slots * t.fiber_words)

(* The record of fiber slot [k], and of the main stack. *)
let fiber_record t k = fiber_base t + ((k + 1) * t.fiber_words) - record_words
let main_record t = stack_top t
let stack_handle ~record = pointer_of_word record + 1
let static_base t = fiber_base t - t.static_words
let semispace_words t = (static_base t - heap_start) / 2

(* Colour bits 3 in a header mark a block the collector has already moved;
   field 0 then holds its new address. Our headers otherwise have colour 0. *)
let forwarded_colour = 3

(* Colour 1 marks a weak array or ephemeron ([link; data; key 0; ...],
   tag 0): the collector doesn't follow its keys, and afterwards clears the
   keys it didn't copy (and the ephemeron's data with them). *)
let weak_colour = 1
let mask32 = 0xFFFF_FFFF
let header ~size ~tag = ((size lsl 10) lor tag) land mask32
let header_size h = (h land mask32) lsr 10
let header_tag h = h land 0xFF
let val_int n = ((n lsl 1) lor 1) land mask32
let val_unit = val_int 0
let pointer ~word = word * 4

(* Atom(i): a pointer just past the i-th atom header. *)
let atom i = pointer ~word:(atom_base + i + 1)
let min_int31 = -(1 lsl 30)
let max_int31 = (1 lsl 30) - 1

(* Decode a 32-bit value, sign-extending a 31-bit integer. *)
let int_of_value v =
  let n = (v land mask32) lsr 1 in
  if n land (1 lsl 30) <> 0 then n - (1 lsl 31) else n
;;

let is_int v = v land 1 = 1
let word_of_pointer v = (v land mask32) lsr 2

(* Code pointers (return addresses, closure code fields) are values too. They
   live in their own part of the address space, so that they can never be
   mistaken for heap pointers: 0x80000000 + 4 * code word address. *)
let code_pointer_base = 0x8000_0000
let code_pointer pc = code_pointer_base lor (pc lsl 2)
let is_code_pointer v = v land code_pointer_base <> 0
let pc_of_code_pointer v = ((v land mask32) lsr 2) land ((1 lsl code_bits) - 1)
let closure_tag = 247
let no_scan_tag = 251
let string_tag = 252
let double_tag = 253
let custom_tag = 255

(* A custom block's field 0 points at its C operations; here it holds one of
   these identifiers instead (named after the runtime's "_j", "_i", "_n").
   The data follows, as on 32-bit: an int64 is two words, low word first. *)
let custom_int64 = val_int (Char.to_int 'j')
let custom_int32 = val_int (Char.to_int 'i')
let custom_nativeint = val_int (Char.to_int 'n')
let custom_channel = val_int (Char.to_int 'c') (* field 1: the fd, as an int *)

(* A 1-D bigarray: [custom_bigarray; kind; layout; length; data...], the
   elements packed little-endian into the following words. *)
let custom_bigarray = val_int (Char.to_int 'b')
let custom_mutex = val_int (Char.to_int 'm')

(* A view of part of a bigarray (Bigarray.Array1.sub), an ordinary block
   (tag 0, so the collector follows [parent]):
   [custom_bigarray_view; kind; layout; length; parent; byte offset]. *)
let custom_bigarray_view = val_int (Char.to_int 'v')
let infix_tag = 249

(* Make_closinfo(arity, delta) for 32-bit, from runtime/caml/mlvalues.h. *)
let closinfo ~arity ~delta = ((arity lsl 24) + (delta lsl 1) + 1) land mask32
