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
