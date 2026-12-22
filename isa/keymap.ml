(* The keyboard (PS/2 scan code set 2, UK layout): the line editor's
   decoding (src/line_editor.ml), and zinc's typing for it ('K' 6). *)

(* (code, plain, shifted): as board/keyboard.ml, UK layout. *)
let keys =
  [ 0x16, '1', '!'; 0x25, '4', '$'; 0x2E, '5', '%'; 0x36, '6', '^'; 0x3D, '7', '&'
  ; 0x3E, '8', '*'; 0x46, '9', '('; 0x45, '0', ')'; 0x4E, '-', '_'; 0x55, '=', '+'
  ; 0x15, 'q', 'Q'; 0x1D, 'w', 'W'; 0x24, 'e', 'E'; 0x2D, 'r', 'R'; 0x2C, 't', 'T'
  ; 0x35, 'y', 'Y'; 0x3C, 'u', 'U'; 0x43, 'i', 'I'; 0x44, 'o', 'O'; 0x4D, 'p', 'P'
  ; 0x54, '[', '{'; 0x5B, ']', '}'; 0x1C, 'a', 'A'; 0x1B, 's', 'S'; 0x23, 'd', 'D'
  ; 0x2B, 'f', 'F'; 0x34, 'g', 'G'; 0x33, 'h', 'H'; 0x3B, 'j', 'J'; 0x42, 'k', 'K'
  ; 0x4B, 'l', 'L'; 0x4C, ';', ':'; 0x1A, 'z', 'Z'; 0x22, 'x', 'X'; 0x21, 'c', 'C'
  ; 0x2A, 'v', 'V'; 0x32, 'b', 'B'; 0x31, 'n', 'N'; 0x3A, 'm', 'M'; 0x41, ',', '<'
  ; 0x49, '.', '>'; 0x4A, '/', '?'; 0x29, ' ', ' '; 0x5A, '\n', '\n'; 0x66, '\b', '\b'
  ; 0x0D, '\t', '\t'; 0x76, '\027', '\027'; 0x0E, '`', '\xac'; 0x1E, '2', '"'
  ; 0x26, '3', '\xa3'; 0x52, '\'', '@'; 0x5D, '#', '~'; 0x61, '\\', '|' ]
;;
