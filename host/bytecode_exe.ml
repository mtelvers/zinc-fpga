(* Reading OCaml bytecode executables (the output of ocamlc).

   The file ends with a trailer: the number of sections (4 bytes, big-endian)
   followed by a 12-byte magic number such as "Caml1999X038". Before the trailer
   is a table of section descriptors, 8 bytes each: a 4-character name and a
   big-endian length. The sections themselves come immediately before that
   table, in the same order. See runtime/caml/exec.h. *)

open! Base

type t =
  { magic : string
  ; sections : (string * string) list
  }

let be32 s pos =
  (Char.to_int s.[pos] lsl 24)
  lor (Char.to_int s.[pos + 1] lsl 16)
  lor (Char.to_int s.[pos + 2] lsl 8)
  lor Char.to_int s.[pos + 3]
;;

let le32 s pos =
  Char.to_int s.[pos]
  lor (Char.to_int s.[pos + 1] lsl 8)
  lor (Char.to_int s.[pos + 2] lsl 16)
  lor (Char.to_int s.[pos + 3] lsl 24)
;;

let of_string s =
  let n = String.length s in
  let magic = String.sub s ~pos:(n - 12) ~len:12 in
  if not (String.is_prefix magic ~prefix:"Caml1999X")
  then failwith "not an OCaml bytecode executable (bad trailer magic)";
  let num_sections = be32 s (n - 16) in
  let table = n - 16 - (8 * num_sections) in
  let descriptors =
    List.init num_sections ~f:(fun i ->
      let pos = table + (8 * i) in
      String.sub s ~pos ~len:4, be32 s (pos + 4))
  in
  let total = List.sum (module Int) descriptors ~f:snd in
  let _, sections =
    List.fold_map descriptors ~init:(table - total) ~f:(fun pos (name, len) ->
      pos + len, (name, String.sub s ~pos ~len))
  in
  { magic; sections }
;;

let read path = of_string (Stdio.In_channel.read_all path)

let section t name =
  match List.Assoc.find t.sections name ~equal:String.equal with
  | Some s -> s
  | None -> failwith ("bytecode executable has no " ^ name ^ " section")
;;

(* The CODE section: 32-bit little-endian words, each an opcode or an operand.
   Words are returned unsigned, in [0, 2^32). *)
let code t =
  let s = section t "CODE" in
  Array.init (String.length s / 4) ~f:(fun i -> le32 s (4 * i))
;;

(* The DATA section: the initial global data array, marshalled with
   output_value. *)
let data t : Stdlib.Obj.t = Stdlib.Marshal.from_string (section t "DATA") 0

(* The PRIM section: names of the C primitives, NUL-terminated, in the order
   that C_CALL operands refer to them. *)
let primitives t =
  section t "PRIM" |> String.split ~on:'\000' |> List.filter ~f:(Fn.non String.is_empty)
;;
