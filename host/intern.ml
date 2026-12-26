(* Unmarshalling (runtime/intern.c) into the board's heap: input_value and
   friends, used by the toplevel to read .cmi files and its own symbol
   tables. The data may come from a 64-bit runtime: integers that don't fit
   in 31 bits are an error, as on a real 32-bit runtime.

   Blocks are allocated before their fields are read, so that shared and
   cyclic references to them work; [alloc_block] allocates an uninitialised
   block, [set_field] fills it in. *)

open! Base
open Zinc_isa

exception Error of string

type heap =
  { alloc_block : tag:int -> size:int -> int (* fields set to () *)
  ; set_field : int -> int -> int -> unit (* block, field, value *)
  ; set_word : int -> int -> unit (* word address, raw word *)
  ; fresh_oid : unit -> int (* for objects (tag 248): ids are per runtime *)
  }

let small_magic = 0x8495A6BE
let big_magic = 0x8495A6BF
let compressed_magic = 0x8495A6BD

type header =
  { header_len : int
  ; data_len : int
  ; num_objects : int
  ; words : int (* an upper bound on the heap words needed here, headers included *)
  }

let be bytes pos n =
  let rec go k acc = if k = n then acc else go (k + 1) ((acc lsl 8) lor Char.to_int bytes.[pos + k]) in
  go 0 0
;;

let read_header (s : string) ~pos =
  if String.length s - pos < 20 then raise (Error "input_value: truncated object");
  let magic = be s pos 4 in
  if magic = small_magic
  then
    { header_len = 20
    ; data_len = be s (pos + 4) 4
    ; num_objects = be s (pos + 8) 4
    ; words = be s (pos + 12) 4
    }
  else if magic = big_magic
  then (
    if String.length s - pos < 32 then raise (Error "input_value: truncated object");
    (* Only size_64 is given: 64-bit words are never fewer. *)
    { header_len = 32
    ; data_len = be s (pos + 8) 8
    ; num_objects = be s (pos + 16) 8
    ; words = be s (pos + 24) 8
    })
  else if magic = compressed_magic
  then raise (Error "input_value: compressed object, cannot decompress")
  else raise (Error "input_value: bad object")
;;

(* The value of the object whose data starts at [pos] (just after the
   header). *)
let value heap (s : string) ~pos ~num_objects =
  let table = Array.create ~len:(Int.max num_objects 1) 0 in
  let count = ref 0 in
  let p = ref pos in
  let byte () =
    let b = Char.to_int s.[!p] in
    Int.incr p;
    b
  in
  let signed n bits = if n land (1 lsl (bits - 1)) <> 0 then n - (1 lsl bits) else n in
  let u n =
    let v = be s !p n in
    p := !p + n;
    v
  in
  let remember v =
    table.(!count) <- v;
    Int.incr count;
    v
  in
  let int n =
    if n < Layout.min_int31 || n > Layout.max_int31
    then raise (Error "input_value: integer too large");
    Layout.val_int n
  in
  let string len =
    let str = String.sub s ~pos:!p ~len in
    p := !p + len;
    let body = Image.string_body str in
    let v = heap.alloc_block ~tag:Layout.string_tag ~size:(Array.length body) in
    Array.iteri body ~f:(fun n w -> heap.set_word (Layout.word_of_pointer v + n) w);
    remember v
  in
  let double_bits ~little =
    let b = Array.init 8 ~f:(fun _ -> byte ()) in
    let b = if little then b else Array.rev b in
    (* b is little-endian now: low word first. *)
    let word k = b.(k) lor (b.(k + 1) lsl 8) lor (b.(k + 2) lsl 16) lor (b.(k + 3) lsl 24) in
    word 0, word 4
  in
  let double ~little =
    let lo, hi = double_bits ~little in
    let v = heap.alloc_block ~tag:Layout.double_tag ~size:2 in
    heap.set_word (Layout.word_of_pointer v) lo;
    heap.set_word (Layout.word_of_pointer v + 1) hi;
    remember v
  in
  let double_array n ~little =
    let v = if n = 0 then Layout.atom 0 else heap.alloc_block ~tag:254 ~size:(2 * n) in
    for k = 0 to n - 1 do
      let lo, hi = double_bits ~little in
      heap.set_word (Layout.word_of_pointer v + (2 * k)) lo;
      heap.set_word (Layout.word_of_pointer v + (2 * k) + 1) hi
    done;
    if n = 0 then v else remember v
  in
  let custom ~with_len =
    let name =
      let start = !p in
      while not (Char.equal s.[!p] '\000') do
        Int.incr p
      done;
      let n = String.sub s ~pos:start ~len:(!p - start) in
      Int.incr p;
      n
    in
    if with_len then p := !p + 12 (* 32-bit and 64-bit sizes *);
    let block id words =
      let v = heap.alloc_block ~tag:Layout.custom_tag ~size:(1 + List.length words) in
      heap.set_word (Layout.word_of_pointer v) id;
      List.iteri words ~f:(fun n w -> heap.set_word (Layout.word_of_pointer v + 1 + n) w);
      remember v
    in
    match name with
    | "_j" ->
      (* Big-endian, in halves: 8 bytes in one int would lose the top bit
         (63-bit ints), turning 0xFFFF...L into 0x7FFF...L. *)
      let hi = u 4 in
      let lo = u 4 in
      block Layout.custom_int64 [ lo; hi ]
    | "_i" -> block Layout.custom_int32 [ u 4 ]
    | "_n" ->
      (match byte () with
       | 1 -> block Layout.custom_nativeint [ u 4 ]
       | _ -> raise (Error "input_value: nativeint too large"))
    | name -> raise (Error ("input_value: unknown custom block " ^ name))
  in
  let rec read () =
    let code = byte () in
    if code >= 0x80
    then block ~tag:(code land 0xF) ~size:((code lsr 4) land 0x7)
    else if code >= 0x40
    then Layout.val_int (code land 0x3F)
    else if code >= 0x20
    then string (code land 0x1F)
    else (
      match code with
      | 0x00 -> int (signed (u 1) 8)
      | 0x01 -> int (signed (u 2) 16)
      | 0x02 -> int (signed (u 4) 32)
      | 0x03 -> int (signed (u 8) 64)
      | 0x04 -> table.(!count - u 1)
      | 0x05 -> table.(!count - u 2)
      | 0x06 -> table.(!count - u 4)
      | 0x14 -> table.(!count - u 8)
      | 0x08 ->
        let h = u 4 in
        block ~tag:(h land 0xFF) ~size:(h lsr 10)
      | 0x13 ->
        let h = u 8 in
        block ~tag:(h land 0xFF) ~size:(h lsr 10)
      | 0x09 -> string (u 1)
      | 0x0A -> string (u 4)
      | 0x15 -> string (u 8)
      | 0x0B -> double ~little:false
      | 0x0C -> double ~little:true
      | 0x0D -> double_array (u 1) ~little:false
      | 0x0E -> double_array (u 1) ~little:true
      | 0x0F -> double_array (u 4) ~little:false
      | 0x07 -> double_array (u 4) ~little:true
      | 0x16 -> double_array (u 8) ~little:false
      | 0x17 -> double_array (u 8) ~little:true
      | 0x18 -> custom ~with_len:true
      | 0x19 | 0x12 -> custom ~with_len:false
      | 0x10 | 0x11 -> raise (Error "input_value: code pointer")
      | c -> raise (Error (Printf.sprintf "input_value: ill-formed message (code 0x%x)" c)))
  and block ~tag ~size =
    if size = 0
    then Layout.atom tag
    else (
      let v = remember (heap.alloc_block ~tag ~size) in
      for n = 0 to size - 1 do
        heap.set_field v n (read ())
      done;
      (* Objects get fresh ids in the reading runtime. *)
      if tag = 248 && size >= 2 then heap.set_field v 1 (heap.fresh_oid ());
      v)
  in
  let v = read () in
  v, !p
;;

(* An object at [pos] of [s]: its value, and the position after it. *)
let input heap s ~pos =
  let h = read_header s ~pos in
  if String.length s - pos < h.header_len + h.data_len
  then raise (Error "input_value: truncated object");
  let v, _ = value heap s ~pos:(pos + h.header_len) ~num_objects:h.num_objects in
  v, pos + h.header_len + h.data_len
;;
