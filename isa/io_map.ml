(* The board's I/O registers, reached with Primitive.Device's zinc_io_read
   and zinc_io_write. Addresses are 16 bits; values are OCaml ints, of which
   a register uses the low 30 bits at most. Reading an address with nothing
   there gives 0, and writing it does nothing.

   0x0000  id: always [id_value], so software can tell it's on a ZINC
   0x0001  scratch: reads back what was last written (for tests)
   0x0100  console origin: the row of cells shown at the top of the screen
   0x0101  console cursor: the cell it marks (none if 2000 or more)
   0x0102  console frames: counts frames (70 a second), read only
   0x0200  keyboard: read the next byte from the keyboard (PS/2 scan code
           set 2) as 0x100 + byte, or 0 if there's none
   0x1000-0x17CF  the console's 2000 cells (80 x 25): character, colour,
                  background (see Console)

   The simulator (sim/lockstep.ml) and the reference runtime
   (tools/zinc_io.c) have the id and scratch registers only. *)

let address_bits = 16
let id = 0x0000
let scratch = 0x0001
let id_value = 0x5A1C
let console_origin = 0x0100
let console_cursor = 0x0101
let console_frame = 0x0102
let keyboard = 0x0200
let console_cells = 0x1000
