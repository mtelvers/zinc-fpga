(* The board's I/O registers: see isa/io_map.ml, which this mirrors. *)

external read : int -> int = "zinc_io_read"
external write : int -> int -> unit = "zinc_io_write"

let id = 0x0000
let scratch = 0x0001
let id_value = 0x5A1C
let console_origin = 0x0100
let console_cursor = 0x0101
let console_frame = 0x0102
let keyboard = 0x0200
let sd_control = 0x0300
let sd_data = 0x0301
let console_cells = 0x1000
