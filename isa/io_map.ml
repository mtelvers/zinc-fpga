(* The board's I/O registers, reached with Primitive.Device's zinc_io_read
   and zinc_io_write. Addresses are 16 bits; values are OCaml ints, of which
   a register uses the low 30 bits at most. Reading an address with nothing
   there gives 0, and writing it does nothing.

   0x0000  id: always [id_value], so software can tell it's on a ZINC
   0x0001  scratch: reads back what was last written (for tests)
   0x0100  console origin: the row of cells shown at the top of the screen
   0x0101  console cursor: the cell it marks (none if 2000 or more)
   0x0102  console frames: counts frames (70 a second), read only
   0x0103  stdio: 1 while the console is the program's stdin, stdout and
           stderr (the core's channel primitives then use the terminal and
           keyboard instead of the host); 0 at reset. The host can set it
           too (the board's 'R' 6)
   0x0104  tty: write a character to the console's terminal (Console);
           read 1 while there's room for one
   0x0105  tty input: while stdio is 1, the keyboard's line editor
           (Line_editor) has the keyboard; read 0x100 + the next character
           of a line ended with Enter, or 0
   0x0106  tty colour: the terminal's colour and background (as a cell's
           bits 15-8), light grey on black at reset
   0x0107  tty line: while stdio is 1, how many characters of a line ended
           with Enter are still to be read (its newline included), or 0
           until one is (read only; for input_line, which looks before it
           reads)
   0x0200  keyboard: read the next byte from the keyboard (PS/2 scan code
           set 2) as 0x100 + byte, or 0 if there's none
   0x0300  SD card control: write bit 0 to select the card, bit 1 for the
           fast clock (12.5 MHz; else 390 kHz); read: bit 0 is the
           card-detect pin
   0x0301  SD card data: write a byte to send it (and receive one); read
           0x100 + the byte received once that's done, or 0 until then
   0x0400  Ethernet receive: read 0x10000 + the oldest frame's length, or 0
           if none; write: done with it
   0x0401  Ethernet receive data: read the frame's next byte
   0x0402  Ethernet send data: write the next byte
   0x0403  Ethernet send: write a length to send that many bytes; read 1
           while sending
   0x0404  Ethernet frames received, 0x0405 with a bad FCS, 0x0406
           dropped (read)
   0x0407-0x0409  Ethernet address, 16 bits each, first byte highest (write)
   0x040A  Ethernet filter: 1 keeps only frames to that address or to
           broadcast; 0 (at reset) keeps all (write)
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
let stdio = 0x0103
let tty = 0x0104
let tty_in = 0x0105
let tty_colour = 0x0106
let tty_line = 0x0107

(* Milliseconds from the FPGA's configuration (or reset) to the core's start
   by the boot from the SD card; 0 if it didn't boot so. *)
let boot_ms = 0x0108

(* Graphics (src/console.ml): a 320x200 bitmap of 16 colours (the console's
   palette), each pixel 2x2 on the screen. A point is packed y lsl 9 lor x;
   with a colour, c lsl 17 lor y lsl 9 lor x.
     gfx_mode    0 text, 1 the bitmap with the text over it (its
                 background transparent), 2 the bitmap alone
     gfx_plot    write: a pixel (colour and point)
     gfx_point   write: a point; read: its colour
     gfx_from    write: a corner (a point)
     gfx_fill    write: the opposite corner, with a colour: fills the
                 rectangle, a pixel a cycle; read: 1 while filling *)
let gfx_mode = 0x0110
let gfx_plot = 0x0111
let gfx_point = 0x0112
let gfx_from = 0x0113
let gfx_fill = 0x0114
(* The board's own (src/io.ml):
     leds      16 LEDs: once written, the program's (until reset), not the
               machine's status
     switches  read: SW15..SW0
     buttons   read: bit 0 centre, 1 up, 2 left, 3 right, 4 down
     display   the 7-segment display: 8 hex digits (once written, the
               program's)
     tone      a square wave on the audio output: the half period in
               clock cycles (50 MHz: 25_000_000 / Hz), 0 silence *)
let leds = 0x0600
let switches = 0x0601
let buttons = 0x0602
let display = 0x0603
let tone = 0x0604
let gfx_width = 320
let gfx_height = 200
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
