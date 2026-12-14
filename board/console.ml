(* The 80x25 text console: characters printed at the cursor, wrapping at
   the end of a line and scrolling at the bottom of the screen. *)

let columns = 80
let rows = 25

(* Colours: CGA's 16. *)
let black = 0
let blue = 1
let green = 2
let cyan = 3
let red = 4
let magenta = 5
let brown = 6
let light_grey = 7
let dark_grey = 8
let light_blue = 9
let light_green = 10
let light_cyan = 11
let light_red = 12
let light_magenta = 13
let yellow = 14
let white = 15

(* The screen's top row is row [origin] of the cells, so scrolling moves
   the origin on and clears the row that becomes the bottom. [row] counts
   from the top of the screen. *)
let origin = ref 0
let row = ref 0
let column = ref 0
let attribute = ref (light_grey lsl 8)

let set_colour ?(background = black) colour =
  attribute := (background lsl 12) lor (colour lsl 8)
;;

let cell r c = Io.console_cells + (((!origin + r) mod rows) * columns) + c
let put_cell r c ch = Io.write (cell r c) (!attribute lor Char.code ch)

let show_cursor () = Io.write Io.console_cursor (cell !row !column - Io.console_cells)

let clear_row r =
  for c = 0 to columns - 1 do
    put_cell r c ' '
  done
;;

let clear () =
  origin := 0;
  Io.write Io.console_origin 0;
  for r = 0 to rows - 1 do
    clear_row r
  done;
  row := 0;
  column := 0;
  show_cursor ()
;;

let scroll () =
  origin := (!origin + 1) mod rows;
  Io.write Io.console_origin !origin;
  clear_row (rows - 1)
;;

let newline () =
  column := 0;
  if !row = rows - 1 then scroll () else incr row
;;

let output_char_no_cursor = function
  | '\n' -> newline ()
  | '\r' -> column := 0
  | '\t' ->
    let next = (!column + 8) land lnot 7 in
    if next >= columns then newline () else column := next
  | '\b' ->
    if !column > 0
    then decr column
    else if !row > 0
    then (
      decr row;
      column := columns - 1)
  | ch ->
    if !column = columns then newline ();
    put_cell !row !column ch;
    incr column
;;

let output_char ch =
  output_char_no_cursor ch;
  show_cursor ()
;;

let output_string s =
  String.iter output_char_no_cursor s;
  show_cursor ()
;;

(* Backspace over the character before the cursor. *)
let erase () =
  output_char_no_cursor '\b';
  put_cell !row !column ' ';
  show_cursor ()
;;
