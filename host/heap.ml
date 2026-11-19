(* Reading OCaml values back out of the core's data memory, given some way to
   read a word: directly from the simulator, or over the UART from the board. *)

open! Base
open Zinc_fpga

type value =
  | Int of int
  | Block of
      { tag : int
      ; fields : value list
      }
  | Code of int (* a code pointer: the code address it points at *)
  | String of string
  | Opaque of { tag : int } (* other blocks that hold no values *)
  | Pointer of int (* not followed further *)
[@@deriving sexp_of]

(* The bytes of a string block whose first field is at [word]: 32-bit
   little-endian words, with the last byte giving the padding. *)
let string_of_block ~read_word word =
  let size = Layout.header_size (read_word (word - 1)) in
  let bytes =
    String.init (size * 4) ~f:(fun n ->
      Char.of_int_exn ((read_word (word + (n / 4)) lsr (8 * (n % 4))) land 0xFF))
  in
  let padding = Char.to_int bytes.[(size * 4) - 1] in
  String.prefix bytes ((size * 4) - 1 - padding)
;;

(* Read [v], following pointers [depth] levels. *)
let rec read ~read_word ?(depth = 3) v =
  if Layout.is_int v
  then Int (Layout.int_of_value v)
  else if Layout.is_code_pointer v
  then Code (Layout.pc_of_code_pointer v)
  else if depth = 0
  then Pointer v
  else (
    let word = Layout.word_of_pointer v in
    let h = read_word (word - 1) in
    let tag = Layout.header_tag h in
    if tag = Layout.string_tag
    then String (string_of_block ~read_word word)
    else if tag >= Layout.no_scan_tag
    then Opaque { tag }
    else
    Block
      { tag = Layout.header_tag h
      ; fields =
          List.init (Layout.header_size h) ~f:(fun n ->
            read ~read_word ~depth:(depth - 1) (read_word (word + n)))
      })
;;

(* Global slot [n], given the pointer to the global data block. *)
let global ~read_word ~globals ?depth n =
  read ~read_word ?depth (read_word (Layout.word_of_pointer globals + n))
;;
