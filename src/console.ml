(* An 80x25 text console on the VGA port: 8x16 characters (Font) at 640x400,
   70 Hz, the timing of a PC's text mode, with a pixel every
   [cycles_per_pixel] cycles of the system clock (25 MHz from 50).

   The screen is 25 rows of 80 cells; a cell is
     bits 7-0    the character (Latin-1)
     bits 11-8   its colour
     bits 15-12  the background colour
   in the 16 colours of the CGA palette (0 black, 7 light grey, 15 white).
   Row r of the screen shows row (r + origin) mod 25 of the cells, so
   scrolling is a change of origin and a cleared row. A cursor, a blinking
   underline, marks the cell at [cursor] (none if it's 2000 or more): shown
   for 2^[blink_shift] frames, hidden for as many.

   The program sees the cells and registers through the I/O port (Io_map);
   cell reads, like every I/O read, are answered the cycle after. *)

open! Base
open Hardcaml
open Signal

let columns = 80
let rows = 25
let cells = columns * rows
let h_visible = 640
let h_sync_start = 656
let h_sync_end = 752
let h_total = 800
let v_visible = 400
let v_sync_start = 412
let v_sync_end = 414
let v_total = 449

(* 12-bit RGB, as the board's DAC has 4 bits per channel. *)
let palette =
  [ 0x000; 0x00A; 0x0A0; 0x0AA; 0xA00; 0xA0A; 0xA50; 0xAAA; 0x555; 0x55F; 0x5F5; 0x5FF
  ; 0xF55; 0xF5F; 0xFF5; 0xFFF ]
;;

module O = struct
  type 'a t =
    { red : 'a [@bits 4]
    ; green : 'a [@bits 4]
    ; blue : 'a [@bits 4]
    ; hsync : 'a
    ; vsync : 'a
    ; rdata : 'a [@bits 32] (* the I/O read the cycle before, if it was ours; else 0 *)
    ; pixel : 'a (* a visible pixel is on red/green/blue this cycle (for tests) *)
    }
  [@@deriving hardcaml]
end

let create ?(cycles_per_pixel = 2) ?(blink_shift = 4) ~clock ~clear (io : _ Io_port.t) : _ O.t =
  let spec = Reg_spec.create ~clock ~clear () in
  let free = Reg_spec.create ~clock () in
  let delay = reg free in
  let is a = io.addr ==:. a in
  let in_cells =
    (io.addr >=:. Io_map.console_cells) &: (io.addr <:. Io_map.console_cells + cells)
  in
  let cell_index = sel_bottom (io.addr -:. Io_map.console_cells) 11 in
  let origin = reg spec ~enable:(io.we &: is Io_map.console_origin) (sel_bottom io.wdata 5) in
  let cursor =
    reg
      spec
      ~enable:(io.we &: is Io_map.console_cursor)
      (sel_bottom io.wdata 11)
  in
  let open Always in
  let divider = Variable.reg spec ~width:(Int.ceil_log2 (cycles_per_pixel + 1)) in
  let pixel_enable = divider.value ==:. cycles_per_pixel - 1 in
  let h = Variable.reg spec ~width:10 in
  let v = Variable.reg spec ~width:9 in
  let frame = Variable.reg spec ~width:30 in
  compile
    [ divider <-- mux2 pixel_enable (zero (Signal.width divider.value)) (divider.value +:. 1)
    ; when_
        pixel_enable
        [ if_
            (h.value ==:. h_total - 1)
            [ h <--. 0
            ; if_ (v.value ==:. v_total - 1) [ v <--. 0 ] [ v <-- v.value +:. 1 ]
            ; when_ (v.value ==:. v_visible - 1) [ frame <-- frame.value +:. 1 ]
            ]
            [ h <-- h.value +:. 1 ]
        ]
    ];
  let h = h.value
  and v = v.value in
  (* Stage 0: the cell under the beam. *)
  let active = (h <:. h_visible) &: (v <:. v_visible) in
  let column = uresize (srl h 3) 11 in
  let screen_row = uresize (srl v 4) 5 in
  let row =
    let r = uresize screen_row 6 +: uresize origin 6 in
    sel_bottom (mux2 (r >=:. rows) (r -:. rows) r) 5
  in
  let row11 = uresize row 11 in
  let address = sll row11 6 +: sll row11 4 +: column (* row * 80 + column *) in
  let line = sel_bottom v 4 in
  let hsync = ~:((h >=:. h_sync_start) &: (h <:. h_sync_end)) in
  let vsync = (v >=:. v_sync_start) &: (v <:. v_sync_end) in
  let ports =
    Ram.create
      ~name:"console_cells"
      ~attributes:[ Rtl_attribute.Vivado.Ram_style.block ]
      ~collision_mode:Read_before_write
      ~size:2048
      ~write_ports:
        [| { write_clock = clock
           ; write_address = cell_index
           ; write_enable = io.we &: in_cells
           ; write_data = sel_bottom io.wdata 16
           }
        |]
      ~read_ports:
        [| { read_clock = clock; read_address = address; read_enable = vdd }
         ; (* The program's reads: the answer holds until the next one. *)
           { read_clock = clock; read_address = cell_index; read_enable = io.re }
        |]
      ()
  in
  (* Stage 1: the character's row of pixels, from the font. *)
  let cell = ports.(0) in
  let glyph_row =
    assert (String.length Font.rows = 256 * 16);
    let table =
      List.init 4096 ~f:(fun n -> of_int ~width:8 (Char.to_int Font.rows.[n]))
    in
    reg free (mux (sel_bottom cell 8 @: delay line) table)
  in
  (* Stage 2: the pixel, in its colour. *)
  let x = delay (delay (sel_bottom h 3)) in
  let lit = mux x (bits_msb glyph_row) (* leftmost pixel first *) in
  let at_cursor =
    delay
      (delay
         ((address ==: cursor)
          &: (line >=:. 14)
          &: (sel_bottom (srl frame.value blink_shift) 1 ==:. 1)))
  in
  let attribute = delay (sel_top (sel_bottom cell 16) 8) in
  let colour index = mux index (List.map palette ~f:(of_int ~width:12)) in
  let foreground = colour (attribute.:[3, 0])
  and background = colour (attribute.:[7, 4]) in
  let active2 = delay (delay active) in
  let rgb = delay (mux2 active2 (mux2 (lit |: at_cursor) foreground background) (zero 12)) in
  let io_reg_value =
    mux2
      (is Io_map.console_origin)
      (uresize origin 32)
      (mux2
         (is Io_map.console_cursor)
         (uresize cursor 32)
         (mux2 (is Io_map.console_frame) (uresize frame.value 32) (zero 32)))
  in
  let was_cells = reg spec ~enable:io.re in_cells in
  let reg_read = reg spec ~enable:io.re io_reg_value in
  { O.red = rgb.:[11, 8]
  ; green = rgb.:[7, 4]
  ; blue = rgb.:[3, 0]
  ; hsync = delay (delay (delay hsync))
  ; vsync = delay (delay (delay vsync))
  ; rdata = mux2 was_cells (uresize ports.(1) 32) reg_read
  ; pixel = delay (delay (delay (active &: pixel_enable)))
  }
;;
