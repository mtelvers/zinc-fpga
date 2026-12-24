(* ZINC's I/O primitives (Primitive.Device), on the test registers that the
   board, the simulator and the reference runtime all have (Io_map). *)
external io_read : int -> int = "zinc_io_read"
external io_write : int -> int -> unit = "zinc_io_write"
external ( + ) : int -> int -> int = "%addint"

let id = io_read 0
let nothing = io_read 0x1234
let () = io_write 1 42
let first = io_read 1
let () = io_write 1 (-7)
let second = io_read 1
let () = io_write 1 0x3FFF_FFFF
let largest = io_read 1 + 1
let () = io_write 0 99 (* the id is read-only *)
let id_again = io_read 0

(* The byte loops: a register read into bytes (from an unaligned offset,
   across a word boundary), and written from them. *)
external io_read_bytes : int -> bytes -> int -> int -> unit = "zinc_io_read_bytes"
external io_write_bytes : int -> bytes -> int -> int -> unit = "zinc_io_write_bytes"
external bytes_create : int -> bytes = "caml_create_bytes"
external bytes_set : bytes -> int -> char -> unit = "%bytes_unsafe_set"

let b = bytes_create 9

let () =
  bytes_set b 0 'a';
  bytes_set b 1 'b';
  bytes_set b 7 'h';
  bytes_set b 8 'i';
  io_write 1 0x141;
  io_read_bytes 1 b 2 5

let read_bytes = b
let () = bytes_set b 6 'q'; io_write_bytes 1 b 5 3
let scratch_after = io_read 1

