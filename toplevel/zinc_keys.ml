(* The keyboard, raw (PS/2 scan code set 2, from Io_map's keyboard register,
   with the console's line editor off: stdio 0): keys decoded, modifiers
   tracked; waiting for one ([next_key]) or not ([poll], [pending]). For
   Zinc's editor and Graphics's events. Ctrl-C raises Sys.Break, as the
   line editor would have. *)

external io_read : int -> int = "zinc_io_read"
external io_write : int -> int -> unit = "zinc_io_write"

let keyboard = 0x0200
let stdio = 0x0103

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

(* Ctrl-C: Sys.Break (Graphics's events), or a key (the editor's). *)
let ctrl_c_breaks = ref true

(* Graphics took the keyboard raw: the toplevel gives it back to the line
   editor before reading the next phrase (Zinc_hooks). *)
let raw_for_graphics = ref false

let shift = ref false
let ctrl = ref false
let caps = ref false

(* Bytes read but not yet a whole key (a prefix waiting for the rest), and
   keys decoded but not yet taken. *)
let bytes : int list ref = ref []
let decoded : key Queue.t = Queue.create ()

let key_of ~extended ~release b =
  match b with
  | 0x12 | 0x59 ->
    shift := not release;
    None
  | 0x14 ->
    ctrl := not release;
    None
  | _ when release -> None
  | 0x58 ->
    caps := not !caps;
    None
  | _ when extended ->
    (match b with
     | 0x75 -> Some Up
     | 0x72 -> Some Down
     | 0x6B -> Some Left
     | 0x74 -> Some Right
     | 0x6C -> Some Home
     | 0x69 -> Some End
     | 0x7D -> Some Page_up
     | 0x7A -> Some Page_down
     | 0x71 -> Some Delete
     | 0x5A -> Some Enter
     | 0x4A -> Some (Char '/')
     | _ -> None)
  | 0x5A -> Some Enter
  | 0x66 -> Some Backspace
  | 0x0D -> Some Tab
  | 0x76 -> Some Escape
  | _ ->
    (match List.find_opt (fun (k, _, _) -> k = b) keys with
     | None -> None
     | Some (_, plain, shifted) ->
       if !ctrl && plain >= 'a' && plain <= 'z'
       then Some (Ctrl plain)
       else (
         let letter = plain >= 'a' && plain <= 'z' in
         let up = if letter then !shift <> !caps else !shift in
         Some (Char (if up then shifted else plain))))
;;

(* Whole sequences off the front of [l]: E0? F0? code. *)
let rec decode l =
  let emit ~extended ~release b rest =
    (match key_of ~extended ~release b with
     | Some (Ctrl 'c') when !ctrl_c_breaks ->
       bytes := rest;
       Queue.clear decoded;
       raise Sys.Break
     | Some k -> Queue.push k decoded
     | None -> ());
    decode rest
  in
  match l with
  | 0xE0 :: 0xF0 :: b :: rest -> emit ~extended:true ~release:true b rest
  | 0xE0 :: b :: rest when b <> 0xF0 -> emit ~extended:true ~release:false b rest
  | 0xF0 :: b :: rest -> emit ~extended:false ~release:true b rest
  | b :: rest when b <> 0xE0 && b <> 0xF0 -> emit ~extended:false ~release:false b rest
  | incomplete -> incomplete
;;

(* Take what the keyboard has, decode what's whole. *)
let poll () =
  let rec take acc =
    match io_read keyboard with
    | 0 -> List.rev acc
    | v -> take ((v land 0xFF) :: acc)
  in
  match take [] with
  | [] -> ()
  | fresh -> bytes := decode (!bytes @ fresh)
;;

let pending () =
  poll ();
  not (Queue.is_empty decoded)
;;

(* The next key pressed, waiting for one. *)
let rec next_key () =
  if pending () then Queue.pop decoded else next_key ()
;;

(* Drop whatever was typed (raw) and not taken. *)
let drop () =
  poll ();
  Queue.clear decoded;
  bytes := []
;;
