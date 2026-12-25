(* The board's I/O registers: see isa/io_map.ml, which this mirrors. *)

external read : int -> int = "zinc_io_read"
external write : int -> int -> unit = "zinc_io_write"

(* A register read [len] times into [b] from [ofs] (the low byte each
   time); written [len] times from it. In the core, a byte a cycle or so. *)
external read_bytes : int -> Bytes.t -> int -> int -> unit = "zinc_io_read_bytes"
external write_bytes : int -> Bytes.t -> int -> int -> unit = "zinc_io_write_bytes"

let id = 0x0000
let scratch = 0x0001
let id_value = 0x5A1C
let console_origin = 0x0100
let console_cursor = 0x0101
let console_frame = 0x0102
let stdio = 0x0103 (* 1: stdin and stdout are the keyboard and console *)
let keyboard = 0x0200
let sd_control = 0x0300
let sd_data = 0x0301
let eth_rx = 0x0400
let eth_rx_data = 0x0401
let eth_tx_data = 0x0402
let eth_tx = 0x0403
let eth_received = 0x0404
let eth_bad_fcs = 0x0405
let eth_dropped = 0x0406
let eth_mac0 = 0x0407
let eth_mac1 = 0x0408
let eth_mac2 = 0x0409
let eth_filter = 0x040A
let console_cells = 0x1000

(* Time without a host call: the console's frames, 70 a second. *)
let frames_per_second = 70
let frames () = read console_frame
