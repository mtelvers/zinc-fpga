(* The keyboard: PS/2 scan code set 2 bytes from the board's FIFO, decoded
   into characters. A key press is its code; a release is 0xF0 then the
   code; some keys have 0xE0 before. Characters are Latin-1 (the console's
   character set): '£' is '\xa3'. Ctrl with a letter gives 1 to 26. *)

type layout =
  | Uk
  | Us

let layout = ref Uk

(* The next byte from the keyboard, if one has arrived. *)
let byte () =
  let v = Io.read Io.keyboard in
  if v = 0 then None else Some (v land 0xFF)
;;

(* (code, unshifted, shifted) for the keys both layouts share. *)
let common =
  [ 0x16, '1', '!'; 0x25, '4', '$'; 0x2E, '5', '%'; 0x36, '6', '^'; 0x3D, '7', '&'
  ; 0x3E, '8', '*'; 0x46, '9', '('; 0x45, '0', ')'; 0x4E, '-', '_'; 0x55, '=', '+'
  ; 0x15, 'q', 'Q'; 0x1D, 'w', 'W'; 0x24, 'e', 'E'; 0x2D, 'r', 'R'; 0x2C, 't', 'T'
  ; 0x35, 'y', 'Y'; 0x3C, 'u', 'U'; 0x43, 'i', 'I'; 0x44, 'o', 'O'; 0x4D, 'p', 'P'
  ; 0x54, '[', '{'; 0x5B, ']', '}'; 0x1C, 'a', 'A'; 0x1B, 's', 'S'; 0x23, 'd', 'D'
  ; 0x2B, 'f', 'F'; 0x34, 'g', 'G'; 0x33, 'h', 'H'; 0x3B, 'j', 'J'; 0x42, 'k', 'K'
  ; 0x4B, 'l', 'L'; 0x4C, ';', ':'; 0x1A, 'z', 'Z'; 0x22, 'x', 'X'; 0x21, 'c', 'C'
  ; 0x2A, 'v', 'V'; 0x32, 'b', 'B'; 0x31, 'n', 'N'; 0x3A, 'm', 'M'; 0x41, ',', '<'
  ; 0x49, '.', '>'; 0x4A, '/', '?'; 0x29, ' ', ' '; 0x5A, '\n', '\n'; 0x66, '\b', '\b'
  ; 0x0D, '\t', '\t'; 0x76, '\027', '\027' ]
;;

let uk =
  [ 0x0E, '`', '\xac'; 0x1E, '2', '"'; 0x26, '3', '\xa3'; 0x52, '\'', '@'; 0x5D, '#', '~'
  ; 0x61, '\\', '|' ]
;;

let us = [ 0x0E, '`', '~'; 0x1E, '2', '@'; 0x26, '3', '#'; 0x52, '\'', '"'; 0x5D, '\\', '|' ]

let tables =
  lazy
    (let table keys =
       let plain = Array.make 256 None
       and shifted = Array.make 256 None in
       List.iter
         (fun (code, p, s) ->
           plain.(code) <- Some p;
           shifted.(code) <- Some s)
         (common @ keys);
       plain, shifted
     in
     table uk, table us)
;;

let left_shift = 0x12
let right_shift = 0x59
let ctrl = 0x14
let caps_lock = 0x58

let shift_down = ref false
let right_shift_down = ref false
let ctrl_down = ref false
let caps = ref false
let releasing = ref false
let extended = ref false

(* What a byte from the keyboard means: a character, or nothing (a release,
   a modifier, a key with no character). *)
let decode code =
  if code = 0xF0
  then (
    releasing := true;
    None)
  else if code = 0xE0
  then (
    extended := true;
    None)
  else (
    let release = !releasing
    and ext = !extended in
    releasing := false;
    extended := false;
    if code = left_shift && not ext
    then (
      shift_down := not release;
      None)
    else if code = right_shift
    then (
      right_shift_down := not release;
      None)
    else if code = ctrl
    then (
      ctrl_down := not release;
      None)
    else if release
    then None
    else if code = caps_lock
    then (
      caps := not !caps;
      None)
    else if ext
    then (* Keypad Enter and '/'; arrows and the like have no character yet. *)
      if code = 0x5A then Some '\n' else if code = 0x4A then Some '/' else None
    else (
      let (uk_plain, uk_shifted), (us_plain, us_shifted) = Lazy.force tables in
      let plain, shifted =
        match !layout with
        | Uk -> uk_plain, uk_shifted
        | Us -> us_plain, us_shifted
      in
      match plain.(code) with
      | None -> None
      | Some p ->
        let letter = p >= 'a' && p <= 'z' in
        let shift = !shift_down || !right_shift_down in
        let upper = if letter then shift <> !caps else shift in
        let c = if upper then Option.get shifted.(code) else p in
        if !ctrl_down && letter then Some (Char.chr (Char.code p - Char.code 'a' + 1)) else Some c))
;;

(* The next character typed, if there's one waiting. *)
let rec poll () =
  match byte () with
  | None -> None
  | Some b ->
    (match decode b with
     | Some c -> Some c
     | None -> poll ())
;;

(* Wait for the next character typed. *)
let rec read_char () =
  match poll () with
  | Some c -> c
  | None -> read_char ()
;;
