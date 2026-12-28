(* An 80x25 text console on the VGA port, over a 320x200 bitmap of 16
   colours (Io_map's gfx registers: plotting, reading back, and filling
   rectangles a pixel a cycle; each pixel 2x2 on the screen): 8x16 characters (Font) at 640x400,
   70 Hz, the timing of a PC's text mode, with a pixel every
   [cycles_per_pixel] cycles of the system clock (25 MHz from 50).

   The screen is 25 rows of 80 cells; a cell is
     bits 7-0    the character (Latin-1)
     bits 11-8   its colour
     bits 15-12  the background colour
   in the 16 colours of the CGA palette (0 black, 7 light grey, 15 white).
   Row r of the screen shows row (r + origin) mod 25 of the cells, so
   scrolling is a change of origin and a cleared row. A cursor, a blinking
   underline in the terminal's colour, marks the cell at [cursor] (none if it's 2000 or more): shown
   for 2^[blink_shift] frames, hidden for as many.

   The program sees the cells and registers through the I/O port (Io_map);
   cell reads, like every I/O read, are answered the cycle after.

   It's also a terminal: characters written to the tty register (or echoed
   by the keyboard's line editor, [echo]) go through FIFOs to a writer that
   keeps a cursor: newline, carriage return, backspace (cursor left), tab
   (to a multiple of 8), wrapping at the end of a line, and scrolling at
   the bottom (the origin moves on and the new bottom row is cleared). It
   writes in the colour in the tty colour register (light grey on black at
   reset). The tty register reads 1 while there's room for a character. *)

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

let create
  ?(cycles_per_pixel = 2)
  ?(blink_shift = 4)
  ?(echo_valid = Signal.gnd)
  ?(echo_data = Signal.zero 8)
  ~clock
  ~clear
  (io : _ Io_port.t)
  : _ O.t
  =
  let spec = Reg_spec.create ~clock ~clear () in
  let free = Reg_spec.create ~clock () in
  let delay = reg free in
  let is a = io.addr ==:. a in
  let in_cells =
    (io.addr >=:. Io_map.console_cells) &: (io.addr <:. Io_map.console_cells + cells)
  in
  let cell_index = sel_bottom (io.addr -:. Io_map.console_cells) 11 in
  let open Always in
  let origin_v = Variable.reg spec ~width:5 in
  let cursor_v = Variable.reg spec ~width:11 in
  let origin = origin_v.value
  and cursor = cursor_v.value in
  (* The terminal: its FIFOs, position and colour, and the writer. *)
  let tty_take = Variable.wire ~default:gnd in
  let echo_take = Variable.wire ~default:gnd in
  let fifo ~wr ~d ~rd =
    Fifo.create ~showahead:true ~capacity:64 ~clock ~clear ~wr ~d ~rd ()
  in
  let from_program =
    fifo ~wr:(io.we &: is Io_map.tty) ~d:(sel_bottom io.wdata 8) ~rd:tty_take.value
  in
  let from_echo = fifo ~wr:echo_valid ~d:echo_data ~rd:echo_take.value in
  let tty_row = Variable.reg spec ~width:5 in
  let tty_col = Variable.reg spec ~width:7 in
  (* Kept xor light grey on black, which it is at reset. *)
  let tty_colour_x = Variable.reg spec ~width:8 in
  let tty_colour = tty_colour_x.value ^: of_int ~width:8 0x07 in
  let tty_used = Variable.reg spec ~width:1 in
  let clearing = Variable.reg spec ~width:1 in
  let clear_i = Variable.reg spec ~width:7 in
  let tty_we = Variable.wire ~default:gnd in
  let tty_addr = Variable.wire ~default:(zero 11) in
  let tty_data = Variable.wire ~default:(zero 16) in
  let cell_of ~row ~col =
    let r = uresize row 6 +: uresize origin 6 in
    let r = uresize (sel_bottom (mux2 (r >=:. rows) (r -:. rows) r) 5) 11 in
    sll r 6 +: sll r 4 +: uresize col 11
  in
  let have_echo = ~:(from_echo.empty) in
  let have = have_echo |: ~:(from_program.empty) in
  let c = mux2 have_echo from_echo.q from_program.q in
  let take = [ if_ have_echo [ echo_take <-- vdd ] [ tty_take <-- vdd ] ] in
  let newline =
    [ tty_col <--. 0
    ; if_
        (tty_row.value ==:. rows - 1)
        [ origin_v <-- mux2 (origin ==:. rows - 1) (zero 5) (origin +:. 1)
        ; clear_i <--. 0
        ; clearing <--. 1
        ]
        [ tty_row <-- tty_row.value +:. 1 ]
    ]
  in
  let port_free = ~:(io.we) in
  compile
    [ when_ (io.we &: is Io_map.console_origin) [ origin_v <-- sel_bottom io.wdata 5 ]
    ; when_ (io.we &: is Io_map.console_cursor) [ cursor_v <-- sel_bottom io.wdata 11 ]
    ; when_
        (io.we &: is Io_map.tty_colour)
        [ tty_colour_x <-- (sel_bottom io.wdata 8 ^: of_int ~width:8 0x07) ]
    ; if_
        clearing.value
        [ (* The new bottom row, now at the old origin's place. *)
          when_
            port_free
            [ tty_we <-- vdd
            ; tty_addr <-- cell_of ~row:(of_int ~width:5 (rows - 1)) ~col:clear_i.value
            ; tty_data <-- tty_colour @: of_int ~width:8 (Char.to_int ' ')
            ; clear_i <-- clear_i.value +:. 1
            ; when_ (clear_i.value ==:. columns - 1) [ clearing <--. 0 ]
            ]
        ]
        [ when_
            (have &: port_free)
            [ tty_used <--. 1
            ; if_ (c ==:. 10) (take @ newline)
              @@ elif (c ==:. 13) (take @ [ tty_col <--. 0 ])
              @@ elif
                   (c ==:. 8)
                   (take @ [ when_ (tty_col.value <>:. 0) [ tty_col <-- tty_col.value -:. 1 ] ])
              @@ elif
                   (c ==:. 9)
                   (let next = (tty_col.value +:. 8) &: of_int ~width:7 0x78 in
                    take @ [ if_ (next >=:. columns) newline [ tty_col <-- next ] ])
              @@ elif
                   (tty_col.value ==:. columns)
                   (* Wrap first; the character waits. *)
                   newline
                   (take
                    @ [ tty_we <-- vdd
                      ; tty_addr <-- cell_of ~row:tty_row.value ~col:tty_col.value
                      ; tty_data <-- tty_colour @: c
                      ; tty_col <-- tty_col.value +:. 1
                      ])
            ]
                ; (* The cursor follows the terminal once it's been used. *)
          when_
            (tty_used.value &: ~:have)
            [ cursor_v
              <-- cell_of
                    ~row:tty_row.value
                    ~col:(mux2 (tty_col.value ==:. columns) (of_int ~width:7 (columns - 1)) tty_col.value)
            ]
        ]
    ];
  (* {1 Graphics} *)
  let gfx_mode = Variable.reg spec ~width:2 in
  let point_addr = Variable.reg spec ~width:16 in
  let fill_busy = Variable.reg spec ~width:1 in
  let fx = Variable.reg spec ~width:9 in
  let fy = Variable.reg spec ~width:8 in
  let fx0 = Variable.reg spec ~width:9 in
  let fx1 = Variable.reg spec ~width:9 in
  let fy1 = Variable.reg spec ~width:8 in
  let from_x = Variable.reg spec ~width:9 in
  let from_y = Variable.reg spec ~width:8 in
  let fill_colour = Variable.reg spec ~width:4 in
  (* y * 320 + x *)
  let fb_address ~x ~y =
    let y16 = uresize y 16 in
    sll y16 8 +: sll y16 6 +: uresize x 16
  in
  let px = sel_bottom io.wdata 9
  and py = sel_bottom (srl io.wdata 9) 8
  and pc = sel_bottom (srl io.wdata 17) 4 in
  let plot = io.we &: is Io_map.gfx_plot &: (px <:. Io_map.gfx_width) &: (py <:. Io_map.gfx_height) in
  let min a b = mux2 (a <: b) a b
  and max a b = mux2 (a <: b) b a in
  compile
    [ when_ (io.we &: is Io_map.gfx_mode) [ gfx_mode <-- sel_bottom io.wdata 2 ]
    ; when_ (io.we &: is Io_map.gfx_point) [ point_addr <-- fb_address ~x:px ~y:py ]
    ; when_ (io.we &: is Io_map.gfx_from) [ from_x <-- px; from_y <-- py ]
    ; if_
        (io.we &: is Io_map.gfx_fill)
        (let clip_x v = mux2 (v >=:. Io_map.gfx_width) (of_int ~width:9 (Io_map.gfx_width - 1)) v
         and clip_y v = mux2 (v >=:. Io_map.gfx_height) (of_int ~width:8 (Io_map.gfx_height - 1)) v in
         let x0 = clip_x (min from_x.value px)
         and x1 = clip_x (max from_x.value px)
         and y0 = clip_y (min from_y.value py)
         and y1 = clip_y (max from_y.value py) in
         [ fx <-- x0; fx0 <-- x0; fx1 <-- x1; fy <-- y0; fy1 <-- y1; fill_colour <-- pc; fill_busy <--. 1 ])
        [ (* a pixel a cycle, when the program isn't plotting *)
          when_
            (fill_busy.value &: ~:plot)
            [ if_
                (fx.value ==: fx1.value)
                [ fx <-- fx0.value
                ; if_ (fy.value ==: fy1.value) [ fill_busy <--. 0 ] [ fy <-- fy.value +:. 1 ]
                ]
                [ fx <-- fx.value +:. 1 ]
            ]
        ]
    ];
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
           ; write_address = mux2 tty_we.value tty_addr.value cell_index
           ; write_enable = (io.we &: in_cells) |: tty_we.value
           ; write_data = mux2 tty_we.value tty_data.value (sel_bottom io.wdata 16)
           }
        |]
      ~read_ports:
        [| { read_clock = clock; read_address = address; read_enable = vdd }
         ; (* The program's reads: the answer holds until the next one. *)
           { read_clock = clock; read_address = cell_index; read_enable = io.re }
        |]
      ()
  in
  (* The bitmap: written by plots and fills; read by the beam (a pixel
     2x2) and by the program (gfx_point). *)
  let fb =
    Ram.create
      ~name:"bitmap"
      ~attributes:[ Rtl_attribute.Vivado.Ram_style.block ]
      ~collision_mode:Read_before_write
      ~size:65536
      ~write_ports:
        [| { write_clock = clock
           ; write_address = mux2 plot (fb_address ~x:px ~y:py) (fb_address ~x:fx.value ~y:fy.value)
           ; write_enable = plot |: fill_busy.value
           ; write_data = mux2 plot pc fill_colour.value
           }
        |]
      ~read_ports:
        [| { read_clock = clock
           ; read_address = fb_address ~x:(sel_bottom (srl h 1) 9) ~y:(sel_bottom (srl v 1) 8)
           ; read_enable = vdd
           }
         ; { read_clock = clock; read_address = point_addr.value; read_enable = vdd }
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
  (* The cursor is in the terminal's colour, not its cell's: a cell nothing
     has written is black on black, and the cursor was invisible there. *)
  let cursor_colour = colour (sel_bottom tty_colour 4) in
  let bitmap = colour (delay fb.(0)) in
  let mode = gfx_mode.value in
  let behind = mux2 (mode ==:. 0) background bitmap in
  let text_shown = mode <>:. 2 in
  let rgb =
    delay
      (mux2
         active2
         (mux2
            (at_cursor &: text_shown)
            cursor_colour
            (mux2 (lit &: text_shown) foreground behind))
         (zero 12))
  in
  let io_reg_value =
    mux2
      (is Io_map.console_origin)
      (uresize origin 32)
      (mux2
         (is Io_map.console_cursor)
         (uresize cursor 32)
         (mux2
            (is Io_map.console_frame)
            (uresize frame.value 32)
            (mux2
               (is Io_map.tty)
               (uresize ~:(from_program.full) 32)
               (mux2
                  (is Io_map.gfx_fill)
                  (uresize fill_busy.value 32)
                  (mux2 (is Io_map.gfx_mode) (uresize gfx_mode.value 32) (zero 32))))))
  in
  let was_point = reg spec ~enable:io.re (is Io_map.gfx_point) in
  let was_cells = reg spec ~enable:io.re in_cells in
  let reg_read = reg spec ~enable:io.re io_reg_value in
  { O.red = rgb.:[11, 8]
  ; green = rgb.:[7, 4]
  ; blue = rgb.:[3, 0]
  ; hsync = delay (delay (delay hsync))
  ; vsync = delay (delay (delay vsync))
  ; rdata = mux2 was_cells (uresize ports.(1) 32) (mux2 was_point (uresize fb.(1) 32) reg_read)
  ; pixel = delay (delay (delay (active &: pixel_enable)))
  }
;;
