(* ZINC's toplevel library (linked into the board's toplevel by ocamlmktop,
   toplevel/dune): a full-screen editor and a few shell-like helpers, for a
   board without a host (files on the SD card, Fw_files) or with one (the
   host's files).

     Zinc.edit "hello.ml";;    edit a file (Ctrl-S save, Ctrl-Q quit)
     Zinc.ls ();;  Zinc.cat "hello.ml";;  Zinc.rm "old.ml";;  Zinc.cd "dir";;

   The editor takes the keyboard raw (scan code set 2, Io_map's keyboard
   register) with the line editor off (stdio 0), and draws in the console's
   cells (80 x 25), the screen saved and restored around it. *)

external io_read : int -> int = "zinc_io_read"
external io_write : int -> int -> unit = "zinc_io_write"

(* Io_map *)
let console_origin = 0x0100
let console_cursor = 0x0101
let stdio = 0x0103
let keyboard = 0x0200
let cells = 0x1000
let columns = 80
let rows = 25

(* {1 Shell-like helpers} *)

let ls ?(dir = ".") () =
  let names = Sys.readdir dir in
  Array.sort String.compare names;
  Array.iter
    (fun n ->
      let path = if dir = "." then n else Filename.concat dir n in
      print_endline (if (try Sys.is_directory path with Sys_error _ -> false) then n ^ "/" else n))
    names
;;

let cat file =
  let ic = open_in file in
  (try
     while true do
       print_endline (input_line ic)
     done
   with
   | End_of_file -> ());
  close_in ic
;;

let rm file = Sys.remove file
let cd dir = Sys.chdir dir
let pwd () = print_endline (Sys.getcwd ())
let mkdir dir = Sys.mkdir dir 0o755

(* {1 The keyboard, raw} *)

(* (code, plain, shifted): UK layout, as Zinc_isa.Keymap *)
let keys =
  [ 0x16, '1', '!'; 0x25, '4', '$'; 0x2E, '5', '%'; 0x36, '6', '^'; 0x3D, '7', '&'
  ; 0x3E, '8', '*'; 0x46, '9', '('; 0x45, '0', ')'; 0x4E, '-', '_'; 0x55, '=', '+'
  ; 0x15, 'q', 'Q'; 0x1D, 'w', 'W'; 0x24, 'e', 'E'; 0x2D, 'r', 'R'; 0x2C, 't', 'T'
  ; 0x35, 'y', 'Y'; 0x3C, 'u', 'U'; 0x43, 'i', 'I'; 0x44, 'o', 'O'; 0x4D, 'p', 'P'
  ; 0x54, '[', '{'; 0x5B, ']', '}'; 0x1C, 'a', 'A'; 0x1B, 's', 'S'; 0x23, 'd', 'D'
  ; 0x2B, 'f', 'F'; 0x34, 'g', 'G'; 0x33, 'h', 'H'; 0x3B, 'j', 'J'; 0x42, 'k', 'K'
  ; 0x4B, 'l', 'L'; 0x4C, ';', ':'; 0x1A, 'z', 'Z'; 0x22, 'x', 'X'; 0x21, 'c', 'C'
  ; 0x2A, 'v', 'V'; 0x32, 'b', 'B'; 0x31, 'n', 'N'; 0x3A, 'm', 'M'; 0x41, ',', '<'
  ; 0x49, '.', '>'; 0x4A, '/', '?'; 0x29, ' ', ' '; 0x0E, '`', '\xac'; 0x1E, '2', '"'
  ; 0x26, '3', '\xa3'; 0x52, '\'', '@'; 0x5D, '#', '~'; 0x61, '\\', '|'
  ]
;;

type key =
  | Char of char
  | Ctrl of char
  | Enter
  | Backspace
  | Delete
  | Tab
  | Escape
  | Up
  | Down
  | Left
  | Right
  | Home
  | End
  | Page_up
  | Page_down

let shift = ref false
let ctrl = ref false
let caps = ref false

(* The next key pressed (modifiers tracked), waiting for one. *)
let rec next_key () =
  let rec byte () =
    let v = io_read keyboard in
    if v = 0 then byte () else v land 0xFF
  in
  let b = byte () in
  let extended = b = 0xE0 in
  let b = if extended then byte () else b in
  let release = b = 0xF0 in
  let b = if release then byte () else b in
  match b with
  | 0x12 | 0x59 ->
    shift := not release;
    next_key ()
  | 0x14 ->
    ctrl := not release;
    next_key ()
  | _ when release -> next_key ()
  | 0x58 ->
    caps := not !caps;
    next_key ()
  | _ when extended ->
    (match b with
     | 0x75 -> Up
     | 0x72 -> Down
     | 0x6B -> Left
     | 0x74 -> Right
     | 0x6C -> Home
     | 0x69 -> End
     | 0x7D -> Page_up
     | 0x7A -> Page_down
     | 0x71 -> Delete
     | 0x5A -> Enter
     | 0x4A -> Char '/'
     | _ -> next_key ())
  | 0x5A -> Enter
  | 0x66 -> Backspace
  | 0x0D -> Tab
  | 0x76 -> Escape
  | _ ->
    (match List.find_opt (fun (k, _, _) -> k = b) keys with
     | None -> next_key ()
     | Some (_, plain, shifted) ->
       if !ctrl && plain >= 'a' && plain <= 'z'
       then Ctrl plain
       else (
         let letter = plain >= 'a' && plain <= 'z' in
         let up = if letter then !shift <> !caps else !shift in
         Char (if up then shifted else plain)))
;;

(* {1 The screen} *)

let normal = 0x07
let inverse = 0x70
let cell r c ch colour = io_write (cells + (r * columns) + c) (Char.code ch lor (colour lsl 8))

(* What each row shows (its text and colour), so a row is written only
   when it changes. *)
let shown = Array.make rows ""

let put_row r s colour =
  let s = if String.length s > columns then String.sub s 0 columns else s in
  let key = String.make 1 (Char.chr colour) ^ s in
  if shown.(r) <> key
  then (
    shown.(r) <- key;
    for c = 0 to columns - 1 do
      cell r c (if c < String.length s then s.[c] else ' ') colour
    done)
;;

(* {1 The editor} *)

type buffer =
  { mutable lines : string array
  ; mutable count : int
  ; mutable row : int (* the cursor, in the text *)
  ; mutable col : int
  ; mutable top : int (* the first line shown *)
  ; mutable left : int (* the first column shown *)
  ; mutable modified : bool
  ; mutable message : string
  ; file : string
  }

let text_rows = rows - 1

let read_file file =
  match open_in file with
  | exception Sys_error _ -> [| "" |], 1
  | ic ->
    let lines = ref [] in
    (try
       while true do
         lines := input_line ic :: !lines
       done
     with
     | End_of_file -> ());
    close_in ic;
    let a = Array.of_list (List.rev !lines) in
    if Array.length a = 0 then [| "" |], 1 else a, Array.length a
;;

let save b =
  match open_out b.file with
  | exception Sys_error m -> b.message <- "can't save: " ^ m
  | oc ->
    for i = 0 to b.count - 1 do
      output_string oc b.lines.(i);
      output_char oc '\n'
    done;
    close_out oc;
    b.modified <- false;
    b.message <- Printf.sprintf "saved %d lines" b.count
;;

let line b = b.lines.(b.row)
let set_line b s = b.lines.(b.row) <- s

let insert_line b at s =
  if b.count = Array.length b.lines
  then b.lines <- Array.append b.lines (Array.make (max 16 b.count) "");
  Array.blit b.lines at b.lines (at + 1) (b.count - at);
  b.lines.(at) <- s;
  b.count <- b.count + 1
;;

let delete_line b at =
  Array.blit b.lines (at + 1) b.lines at (b.count - at - 1);
  b.count <- b.count - 1;
  if b.count = 0
  then (
    b.lines.(0) <- "";
    b.count <- 1)
;;

let clamp b =
  b.row <- max 0 (min b.row (b.count - 1));
  b.col <- max 0 (min b.col (String.length (line b)));
  if b.row < b.top then b.top <- b.row;
  if b.row >= b.top + text_rows then b.top <- b.row - text_rows + 1;
  if b.col < b.left then b.left <- b.col;
  if b.col >= b.left + columns then b.left <- b.col - columns + 1
;;

let draw b =
  for r = 0 to text_rows - 1 do
    let i = b.top + r in
    let s = if i < b.count then b.lines.(i) else "" in
    let s = if b.left < String.length s then String.sub s b.left (String.length s - b.left) else "" in
    put_row r s normal
  done;
  let status =
    Printf.sprintf
      " %s%s  %d:%d  %s"
      b.file
      (if b.modified then " *" else "")
      (b.row + 1)
      (b.col + 1)
      (if b.message = "" then "Ctrl-S save  Ctrl-Q quit  Ctrl-K cut line" else b.message)
  in
  put_row text_rows status inverse;
  io_write console_cursor (((b.row - b.top) * columns) + (b.col - b.left))
;;

let edit file =
  let lines, count = read_file file in
  let b =
    { lines; count; row = 0; col = 0; top = 0; left = 0; modified = false; message = ""; file }
  in
  (* The screen, the origin and the line editor, to put back. *)
  let saved = Array.init (rows * columns) (fun i -> io_read (cells + i)) in
  let origin = io_read console_origin in
  let cursor = io_read console_cursor in
  let console = io_read stdio in
  io_write stdio 0;
  io_write console_origin 0;
  Array.fill shown 0 rows "\255";
  let quitting = ref false in
  let finished = ref false in
  (try
     while not !finished do
       clamp b;
       draw b;
       b.message <- "";
       let k = next_key () in
       if k <> Ctrl 'q' then quitting := false;
       match k with
       | Char c ->
         let s = line b in
         set_line b (String.sub s 0 b.col ^ String.make 1 c ^ String.sub s b.col (String.length s - b.col));
         b.col <- b.col + 1;
         b.modified <- true
       | Tab ->
         let s = line b in
         let n = 2 - (b.col mod 2) in
         set_line b (String.sub s 0 b.col ^ String.make n ' ' ^ String.sub s b.col (String.length s - b.col));
         b.col <- b.col + n;
         b.modified <- true
       | Enter ->
         let s = line b in
         (* keep the indentation *)
         let indent = ref 0 in
         while !indent < String.length s && s.[!indent] = ' ' do
           incr indent
         done;
         let indent = min !indent b.col in
         set_line b (String.sub s 0 b.col);
         insert_line b (b.row + 1) (String.make indent ' ' ^ String.sub s b.col (String.length s - b.col));
         b.row <- b.row + 1;
         b.col <- indent;
         b.modified <- true
       | Backspace ->
         if b.col > 0
         then (
           let s = line b in
           set_line b (String.sub s 0 (b.col - 1) ^ String.sub s b.col (String.length s - b.col));
           b.col <- b.col - 1;
           b.modified <- true)
         else if b.row > 0
         then (
           let s = line b in
           delete_line b b.row;
           b.row <- b.row - 1;
           b.col <- String.length (line b);
           set_line b (line b ^ s);
           b.modified <- true)
       | Delete ->
         let s = line b in
         if b.col < String.length s
         then (
           set_line b (String.sub s 0 b.col ^ String.sub s (b.col + 1) (String.length s - b.col - 1));
           b.modified <- true)
         else if b.row < b.count - 1
         then (
           set_line b (s ^ b.lines.(b.row + 1));
           delete_line b (b.row + 1);
           b.modified <- true)
       | Up -> b.row <- b.row - 1
       | Down -> b.row <- b.row + 1
       | Left ->
         if b.col > 0
         then b.col <- b.col - 1
         else if b.row > 0
         then (
           b.row <- b.row - 1;
           b.col <- String.length (line b))
       | Right ->
         if b.col < String.length (line b)
         then b.col <- b.col + 1
         else if b.row < b.count - 1
         then (
           b.row <- b.row + 1;
           b.col <- 0)
       | Home -> b.col <- 0
       | End -> b.col <- String.length (line b)
       | Page_up -> b.row <- b.row - text_rows
       | Page_down -> b.row <- b.row + text_rows
       | Ctrl 's' -> save b
       | Ctrl 'k' ->
         delete_line b b.row;
         b.col <- 0;
         b.modified <- true
       | Ctrl 'q' | Escape ->
         if b.modified && not !quitting
         then (
           quitting := true;
           b.message <- "not saved: Ctrl-Q again to quit anyway")
         else finished := true
       | Ctrl _ -> ()
     done
   with
   | e ->
     Array.iteri (fun i v -> io_write (cells + i) v) saved;
     io_write console_origin origin;
     io_write console_cursor cursor;
     io_write stdio console;
     raise e);
  Array.iteri (fun i v -> io_write (cells + i) v) saved;
  io_write console_origin origin;
  io_write console_cursor cursor;
  io_write stdio console
;;

(* {1 Help, and the welcome on a board alone} *)

(* For lessons (toplevel/lessons): text, and a pause for Enter. *)
let say s = print_string s

let pause () =
  print_string "\n  [Enter] ";
  ignore (read_line ())
;;

let boot_ms = 0x0108

let help () =
  print_string
    {|ZINC: OCaml 5.5 on a processor whose instruction set is OCaml's bytecode.

  1 + 2;;                 a phrase: typed, compiled, run; ;; ends it
  Zinc.edit "f.ml";;      the editor: Ctrl-S save, Ctrl-Q quit, Ctrl-K cut
  #use "f.ml";;           run a file           Ctrl-C   stop a computation
  Zinc.ls ();;  Zinc.cat "f";;  Zinc.rm "f";;  Zinc.cd "d";;  Zinc.pwd ();;
                          files on the SD card (FAT32: a PC reads it too)
  #use "lesson1.ml";;     lessons 1 to 5: values, lists, effects, files, pictures
  open Graphics;;  open_graph "";;  fill_circle 160 100 50;;   OCaml's Graphics
  #quit;;                 start again

  Eio and the web, from a library directory on the card (tools/eio-lib.sh):
  #directory "/lib/eio";;  #use "zinc_eio.ml";;  #mod_use "web.ml";;
  Web.get "http://example.com/";;   Web.serve (fun path -> "<h1>Hi</h1>");;
|}
;;

(* On a board alone (the console is stdio), a word before the toplevel's
   banner: how long the boot took, and where to start. *)
let () =
  if io_read stdio land 1 = 1
  then (
    let loaded = float_of_int (io_read boot_ms) /. 1000.0 in
    Printf.printf
      "ZINC, an OCaml computer: loaded in %.1f s, started in %.1f s.\n\
       Zinc.help ();; for what's here.\n\n\
       %!"
      loaded
      (Sys.time ()))
;;
