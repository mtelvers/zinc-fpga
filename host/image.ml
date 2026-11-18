(* A memory image for the ZINC core: the bytecode for code memory, plus the
   initial contents of data memory (atoms and the global data) laid out as in
   [Zinc_fpga.Layout]. This does on the host what ocamlrun's loader does at
   startup, in particular unmarshalling the DATA section into the heap. *)

open! Base
open Zinc_fpga
module Obj = Stdlib.Obj

type t =
  { code : int array
  ; data : (int * int) list (* (word address, 32-bit word) *)
  ; heap : int (* first free heap word *)
  ; globals : int (* value: pointer to the global data block *)
  ; env : int (* value: initial environment, Atom(0) *)
  }

(* Pack bytes into little-endian 32-bit words. *)
let words_of_bytes (b : string) =
  Array.init (String.length b / 4) ~f:(fun i -> Bytecode_exe.le32 b (4 * i))
;;

(* An OCaml string as a 32-bit block body: the bytes, padded so that the last
   byte of the block holds (block bytes - 1 - length). *)
let string_body s =
  let len = String.length s in
  let wosize = (len + 4) / 4 in
  let bytes = Bytes.make (wosize * 4) '\000' in
  Bytes.From_string.blit ~src:s ~src_pos:0 ~dst:bytes ~dst_pos:0 ~len;
  Bytes.set bytes ((wosize * 4) - 1) (Char.of_int_exn ((wosize * 4) - 1 - len));
  words_of_bytes (Bytes.to_string bytes)
;;

let create (exe : Bytecode_exe.t) =
  let data = ref [] in
  let heap = ref Layout.heap_start in
  let store word v = data := (word, v land Layout.mask32) :: !data in
  (* Allocate a block and return its value (pointer to field 0). *)
  let alloc ~tag ~size =
    let h = !heap in
    store h (Layout.header ~size ~tag);
    heap := h + 1 + size;
    if !heap > Layout.stack_top - 1024
    then failwith "image: global data doesn't fit in data memory";
    h + 1
  in
  for i = 0 to 255 do
    store (Layout.atom_base + i) (Layout.header ~size:0 ~tag:i)
  done;
  (* Values already copied, so that sharing (and any cycles) are preserved. *)
  let seen = ref [] in
  let rec copy (o : Obj.t) =
    if Obj.is_int o
    then (
      let n : int = Obj.obj o in
      if n < Layout.min_int31 || n > Layout.max_int31
      then failwith (Printf.sprintf "image: integer %d doesn't fit in 31 bits" n);
      Layout.val_int n)
    else (
      match List.Assoc.find !seen o ~equal:phys_equal with
      | Some v -> v
      | None ->
        let tag = Obj.tag o in
        if tag = Obj.string_tag
        then (
          let body = string_body (Obj.obj o : string) in
          let w = alloc ~tag ~size:(Array.length body) in
          Array.iteri body ~f:(fun i x -> store (w + i) x);
          remember o w)
        else if tag = Obj.double_tag
        then (
          let bits = Int64.bits_of_float (Obj.obj o : float) in
          let w = alloc ~tag ~size:2 in
          store w (Int64.to_int_trunc bits);
          store (w + 1) (Int64.to_int_trunc (Int64.shift_right_logical bits 32));
          remember o w)
        else if tag < Obj.no_scan_tag
        then (
          let size = Obj.size o in
          let w = alloc ~tag ~size in
          let v = remember o w in
          for i = 0 to size - 1 do
            store (w + i) (copy (Obj.field o i))
          done;
          v)
        else failwith (Printf.sprintf "image: unsupported block tag %d in global data" tag))
  and remember o w =
    let v = Layout.pointer ~word:w in
    seen := (o, v) :: !seen;
    v
  in
  let globals = copy (Bytecode_exe.data exe) in
  { code = Bytecode_exe.code exe
  ; data = List.rev !data
  ; heap = !heap
  ; globals
  ; env = Layout.atom 0
  }
;;
