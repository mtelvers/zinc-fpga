(* OCaml's Graphics, on ZINC's 320x200 bitmap of 16 colours (Io_map's gfx
   registers, src/console.ml): the same names and coordinates (the origin
   at the bottom left, y up), so that programs written for Graphics run.
   Colours are RGB as Graphics's, shown as the nearest of the 16. The text
   console stays over the picture (open_graph), so the toplevel's prompt
   is still there; [hide_text]/[show_text] for the picture alone. Text is
   drawn in the console's font, 8x16. *)

external io_read : int -> int = "zinc_io_read"
external io_write : int -> int -> unit = "zinc_io_write"

(* Io_map *)
let gfx_mode = 0x0110
let gfx_plot = 0x0111
let gfx_point = 0x0112
let gfx_from = 0x0113
let gfx_fill = 0x0114
let tty_colour = 0x0106
let width = 320
let height = 200

exception Graphic_failure of string

type color = int

let rgb r g b = (r lsl 16) lor (g lsl 8) lor b
let black = 0x000000
let white = 0xFFFFFF
let red = 0xFF0000
let green = 0x00FF00
let blue = 0x0000FF
let yellow = 0xFFFF00
let cyan = 0x00FFFF
let magenta = 0xFF00FF
let background = white
let foreground = black
let transp = -1

(* The console's palette (CGA's), 4 bits a channel. *)
let palette =
  [| 0x000; 0x00A; 0x0A0; 0x0AA; 0xA00; 0xA0A; 0xA50; 0xAAA; 0x555; 0x55F; 0x5F5; 0x5FF; 0xF55; 0xF5F; 0xFF5
   ; 0xFFF
  |]
;;

let rgb_of_index i =
  let p = palette.(i) in
  let c n = 17 * ((p lsr n) land 0xF) in
  rgb (c 8) (c 4) (c 0)
;;

(* The nearest of the 16. *)
let index_of_color c =
  let r = (c lsr 16) land 0xFF
  and g = (c lsr 8) land 0xFF
  and b = c land 0xFF in
  let best = ref 0
  and best_d = ref max_int in
  Array.iteri
    (fun i _ ->
      let q = rgb_of_index i in
      let dr = r - ((q lsr 16) land 0xFF)
      and dg = g - ((q lsr 8) land 0xFF)
      and db = b - (q land 0xFF) in
      let d = (dr * dr) + (dg * dg) + (db * db) in
      if d < !best_d
      then (
        best := i;
        best_d := d))
    palette;
  !best
;;

(* {1 The window} *)

let opened = ref false
let colour = ref (index_of_color foreground)
let x = ref 0
let y = ref 0

(* A fill runs on after its write: anything drawn after it waits for it
   to finish (only while one may be running). *)
let filling = ref false

let wait_fill () =
  if !filling
  then (
    while io_read gfx_fill <> 0 do
      ()
    done;
    filling := false)
;;

(* Graphics's y up; the bitmap's down. *)
let point px py = ((height - 1 - py) lsl 9) lor px
let inside px py = px >= 0 && px < width && py >= 0 && py < height

(* A filled rectangle, corners included, clipped, in palette index [c]. *)
let fill_box c x0 y0 x1 y1 =
  let x0 = max 0 (min x0 x1)
  and x1 = min (width - 1) (max x0 x1)
  and y0 = max 0 (min y0 y1)
  and y1 = min (height - 1) (max y0 y1) in
  if x0 <= x1 && y0 <= y1
  then (
    wait_fill ();
    io_write gfx_from (point x0 y0);
    io_write gfx_fill ((c lsl 17) lor point x1 y1);
    filling := true)
;;

let clear_graph () = fill_box (index_of_color background) 0 0 (width - 1) (height - 1)

(* The console's text black while the picture is up (white, as Graphics's
   background, behind it), light grey again after. *)
let open_graph (_ : string) =
  opened := true;
  io_write gfx_mode 1;
  io_write tty_colour 0x00;
  clear_graph ();
  colour := index_of_color foreground;
  x := 0;
  y := 0
;;

let close_graph () =
  opened := false;
  io_write gfx_mode 0;
  io_write tty_colour 0x07
;;

let hide_text () = io_write gfx_mode 2
let show_text () = io_write gfx_mode 1
let set_window_title (_ : string) = ()
let resize_window (_ : int) (_ : int) = ()
let size_x () = width
let size_y () = height
let set_color c = colour := if c = transp then index_of_color background else index_of_color c
let set_line_width (_ : int) = ()

(* {1 Points and lines} *)

let plot px py =
  if inside px py
  then (
    wait_fill ();
    io_write gfx_plot ((!colour lsl 17) lor point px py))
;;

let plots points = Array.iter (fun (px, py) -> plot px py) points

let point_color px py =
  if not (inside px py) then raise (Graphic_failure "point_color: outside the window");
  wait_fill ();
  io_write gfx_point (point px py);
  rgb_of_index (io_read gfx_point land 0xF)
;;

let moveto px py =
  x := px;
  y := py
;;

let rmoveto dx dy = moveto (!x + dx) (!y + dy)
let current_x () = !x
let current_y () = !y
let current_point () = !x, !y

(* Bresenham's line, both ends included. *)
let line x0 y0 x1 y1 =
  if y0 = y1
  then fill_box !colour x0 y0 x1 y1
  else if x0 = x1
  then fill_box !colour x0 y0 x1 y1
  else (
    let dx = abs (x1 - x0)
    and dy = -abs (y1 - y0) in
    let sx = if x0 < x1 then 1 else -1
    and sy = if y0 < y1 then 1 else -1 in
    let rec go px py err =
      plot px py;
      if px <> x1 || py <> y1
      then (
        let e2 = 2 * err in
        let px, err = if e2 >= dy then px + sx, err + dy else px, err in
        let py, err = if e2 <= dx then py + sy, err + dx else py, err in
        go px py err)
    in
    go x0 y0 (dx + dy))
;;

let lineto px py =
  line !x !y px py;
  moveto px py
;;

let rlineto dx dy = lineto (!x + dx) (!y + dy)
let draw_segments segs = Array.iter (fun (a, b, c, d) -> line a b c d) segs

let draw_poly_line points =
  for i = 0 to Array.length points - 2 do
    let a, b = points.(i)
    and c, d = points.(i + 1) in
    line a b c d
  done
;;

let draw_poly points =
  let n = Array.length points in
  if n > 0
  then (
    draw_poly_line points;
    let a, b = points.(n - 1)
    and c, d = points.(0) in
    line a b c d)
;;

let draw_rect px py w h =
  if w < 0 || h < 0 then invalid_arg "draw_rect";
  draw_poly [| px, py; px + w, py; px + w, py + h; px, py + h |]
;;

(* {1 Filled shapes: spans, a row at a time, by the hardware} *)

let fill_rect px py w h =
  if w < 0 || h < 0 then invalid_arg "fill_rect";
  if w > 0 && h > 0 then fill_box !colour px py (px + w - 1) (py + h - 1)
;;

let span x0 x1 py = fill_box !colour x0 py x1 py

(* Ellipses, by rows: the midpoint method's points, both ways. *)
let ellipse_points cx cy rx ry f =
  if rx = 0 || ry = 0
  then f cx cy rx ry
  else (
    let rx2 = rx * rx
    and ry2 = ry * ry in
    let px = ref 0
    and py = ref ry in
    let d1 = ref (ry2 - (rx2 * ry) + (rx2 / 4)) in
    let dx = ref 0
    and dy = ref (2 * rx2 * ry) in
    while !dx < !dy do
      f cx cy !px !py;
      if !d1 < 0
      then (
        incr px;
        dx := !dx + (2 * ry2);
        d1 := !d1 + !dx + ry2)
      else (
        incr px;
        decr py;
        dx := !dx + (2 * ry2);
        dy := !dy - (2 * rx2);
        d1 := !d1 + !dx - !dy + ry2)
    done;
    let d2 =
      ref ((ry2 * ((2 * !px) + 1) * ((2 * !px) + 1) / 4) + (rx2 * (!py - 1) * (!py - 1)) - (rx2 * ry2))
    in
    while !py >= 0 do
      f cx cy !px !py;
      if !d2 > 0
      then (
        decr py;
        dy := !dy - (2 * rx2);
        d2 := !d2 + rx2 - !dy)
      else (
        decr py;
        incr px;
        dx := !dx + (2 * ry2);
        dy := !dy - (2 * rx2);
        d2 := !d2 + !dx - !dy + rx2)
    done)
;;

let draw_ellipse cx cy rx ry =
  ellipse_points cx cy rx ry (fun cx cy px py ->
    plot (cx + px) (cy + py);
    plot (cx - px) (cy + py);
    plot (cx + px) (cy - py);
    plot (cx - px) (cy - py))
;;

let fill_ellipse cx cy rx ry =
  ellipse_points cx cy rx ry (fun cx cy px py ->
    span (cx - px) (cx + px) (cy + py);
    span (cx - px) (cx + px) (cy - py))
;;

let draw_circle cx cy r = draw_ellipse cx cy r r
let fill_circle cx cy r = fill_ellipse cx cy r r

(* Arcs: the ellipse's points between the angles (degrees). *)
let draw_arc cx cy rx ry a1 a2 =
  let steps = max 8 (rx + ry) in
  let pi = 4.0 *. atan 1.0 in
  let point k =
    let a = (float_of_int a1 +. (float_of_int (a2 - a1) *. float_of_int k /. float_of_int steps)) *. pi /. 180.0 in
    cx + int_of_float (Float.round (float_of_int rx *. cos a)), cy + int_of_float (Float.round (float_of_int ry *. sin a))
  in
  for k = 0 to steps - 1 do
    let a, b = point k
    and c, d = point (k + 1) in
    line a b c d
  done
;;

(* A polygon filled by scanlines (even-odd). *)
let fill_poly points =
  let n = Array.length points in
  if n >= 3
  then (
    let ys = Array.map snd points in
    let ymin = Array.fold_left min max_int ys
    and ymax = Array.fold_left max min_int ys in
    for py = max 0 ymin to min (height - 1) ymax do
      let xs = ref [] in
      for i = 0 to n - 1 do
        let x0, y0 = points.(i)
        and x1, y1 = points.((i + 1) mod n) in
        if (y0 <= py && py < y1) || (y1 <= py && py < y0)
        then xs := (x0 + ((py - y0) * (x1 - x0) / (y1 - y0))) :: !xs
      done;
      let rec pairs = function
        | a :: b :: rest ->
          span a b py;
          pairs rest
        | _ -> ()
      in
      pairs (List.sort compare !xs)
    done)
;;

(* {1 Text: the console's font, 8x16, the current point its bottom left} *)

let draw_char c =
  let code = Char.code c in
  for row = 0 to 15 do
    let bits = Char.code Zinc_font.rows.[(code * 16) + row] in
    for col = 0 to 7 do
      if bits land (0x80 lsr col) <> 0 then plot (!x + col) (!y + 15 - row)
    done
  done;
  x := !x + 8
;;

let draw_string s = String.iter draw_char s
let text_size s = 8 * String.length s, 16

(* {1 What a window system would do: nothing here} *)

let auto_synchronize (_ : bool) = ()
let synchronize () = ()
let display_mode (_ : bool) = ()
let remember_mode (_ : bool) = ()
(* A note on the board's audio output: [freq] Hz for [ms] milliseconds
   (Io_map.tone: the half period at 50 MHz). *)
let sound freq ms =
  io_write 0x0604 (if freq <= 0 then 0 else 25_000_000 / freq);
  let until = Sys.time () +. (float_of_int ms /. 1000.0) in
  while Sys.time () < until do
    ()
  done;
  io_write 0x0604 0
;;

(* {1 Events: the keyboard (no mouse)}

   The event functions take the keyboard raw (the console's line editor
   off: what's typed isn't echoed), until the toplevel reads its next
   phrase (Zinc_hooks). Ctrl-C still stops a program (Sys.Break). Keys
   without a character (arrows...) are dropped. *)

type status =
  { mouse_x : int
  ; mouse_y : int
  ; button : bool
  ; keypressed : bool
  ; key : char
  }

type event =
  | Button_down
  | Button_up
  | Key_pressed
  | Mouse_motion
  | Poll

(* Only where the console is stdio (a board alone): with a host, stdin is
   the host's and the keyboard is raw already. *)
let raw () =
  if (not !Zinc_keys.raw_for_graphics) && io_read Zinc_keys.stdio land 1 = 1
  then (
    Zinc_keys.drop ();
    Zinc_keys.raw_for_graphics := true;
    io_write Zinc_keys.stdio 0)
;;

let char_of_key : Zinc_keys.key -> char option = function
  | Char c -> Some c
  | Ctrl c -> Some (Char.chr (Char.code c - Char.code 'a' + 1))
  | Enter -> Some '\r'
  | Backspace -> Some '\b'
  | Tab -> Some '\t'
  | Escape -> Some '\027'
  | Delete -> Some '\127'
  | Up | Down | Left | Right | Home | End | Page_up | Page_down -> None
;;

(* The next character waiting, if any (other keys dropped). *)
let rec peek () =
  if Zinc_keys.pending ()
  then (
    match char_of_key (Queue.peek Zinc_keys.decoded) with
    | Some c -> Some c
    | None ->
      ignore (Queue.pop Zinc_keys.decoded);
      peek ())
  else None
;;

let key_pressed () =
  raw ();
  Option.is_some (peek ())
;;

let rec read_key () =
  raw ();
  match peek () with
  | Some c ->
    ignore (Queue.pop Zinc_keys.decoded);
    c
  | None -> read_key ()
;;

let mouse_pos () = 0, 0
let button_down () = false

let wait_next_event events =
  let status ~keypressed ~key = { mouse_x = 0; mouse_y = 0; button = false; keypressed; key } in
  if List.mem Poll events
  then (
    raw ();
    match peek () with
    | Some c -> status ~keypressed:true ~key:c
    | None -> status ~keypressed:false ~key:'\000')
  else (* Key_pressed, or only mouse events, which never come: a key *)
    status ~keypressed:true ~key:(read_key ())
;;

let loop_at_exit events handler =
  try
    while true do
      handler (wait_next_event events)
    done
  with
  | Exit -> ()
;;
