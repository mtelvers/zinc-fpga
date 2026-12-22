(* The console's line discipline, like a terminal's cooked mode: while
   [enable] is high it takes the keyboard's bytes (PS/2 scan code set 2),
   decodes them (UK layout, as board/keyboard.ml; Shift, Caps Lock, Ctrl),
   and edits a line: characters are added and echoed, Backspace removes the
   last one (echoing "\b \b"), Enter adds '\n' and hands the line over.
   While a line is handed over, keys wait in the keyboard's FIFO; the line
   is read a character at a time ([take]), and editing starts again once
   it's all been read.

   [value] is what the tty input register reads: 0x100 + the next
   character of a handed-over line, or 0. *)

open! Base
open Hardcaml
open Signal

module O = struct
  type 'a t =
    { take_key : 'a (* take the keyboard's next byte *)
    ; echo_valid : 'a
    ; echo_data : 'a [@bits 8]
    ; value : 'a [@bits 32]
    ; interrupt : 'a (* Ctrl-C: a pulse *)
    ; remaining : 'a [@bits 8] (* of a line handed over, the characters not read yet *)
    }
  [@@deriving hardcaml]
end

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

let table shifted =
  List.init 128 ~f:(fun code ->
    match List.find keys ~f:(fun (k, _, _) -> k = code) with
    | Some (_, p, s) -> of_int ~width:8 (Char.to_int (if shifted then s else p))
    | None -> zero 8)
;;

let create ~clock ~clear ~enable ~key_valid ~key_byte ~take : _ O.t =
  let spec = Reg_spec.create ~clock ~clear () in
  let open Always in
  let releasing = Variable.reg spec ~width:1 in
  let extended = Variable.reg spec ~width:1 in
  let left_shift = Variable.reg spec ~width:1 in
  let right_shift = Variable.reg spec ~width:1 in
  let ctrl = Variable.reg spec ~width:1 in
  let caps = Variable.reg spec ~width:1 in
  let length = Variable.reg spec ~width:8 in
  let read_at = Variable.reg spec ~width:8 in
  let ready = Variable.reg spec ~width:1 (* a line has been handed over *) in
  let erasing = Variable.reg spec ~width:2 (* still to echo of "\b \b" *) in
  let echo_valid = Variable.wire ~default:gnd in
  let interrupt = Variable.wire ~default:gnd in
  let echo_data = Variable.wire ~default:(zero 8) in
  let store = Variable.wire ~default:gnd in
  let store_char = Variable.wire ~default:(zero 8) in
  let line =
    multiport_memory
      256
      ~name:"line"
      ~write_ports:
        [| { write_clock = clock
           ; write_address = length.value
           ; write_enable = store.value
           ; write_data = store_char.value
           }
        |]
      ~read_addresses:[| read_at.value |]
  in
  let available = ready.value &: (read_at.value <: length.value) in
  let take_key = enable &: key_valid &: ~:(ready.value) &: (erasing.value ==:. 0) in
  (* What the byte means, as a character (0 for none). *)
  let b = key_byte in
  let code = sel_bottom b 7 in
  let plain = mux code (table false)
  and shifted = mux code (table true) in
  let is_letter = (plain >=:. Char.to_int 'a') &: (plain <=:. Char.to_int 'z') in
  let shift = left_shift.value |: right_shift.value in
  let upper = mux2 is_letter (shift ^: caps.value) shift in
  let ch =
    mux2
      (ctrl.value &: is_letter)
      (plain -:. (Char.to_int 'a' - 1))
      (mux2 upper shifted plain)
  in
  let ch =
    mux2 extended.value (mux2 (b ==:. 0x5A) (of_int ~width:8 10) (mux2 (b ==:. 0x4A) (of_int ~width:8 (Char.to_int '/')) (zero 8))) ch
  in
  let echo c = [ echo_valid <-- vdd; echo_data <-- c ] in
  compile
    [ (* The rest of "\b \b". *)
      when_
        (erasing.value <>:. 0)
        (echo (mux2 (erasing.value ==:. 2) (of_int ~width:8 (Char.to_int ' ')) (of_int ~width:8 8))
         @ [ erasing <-- erasing.value -:. 1 ])
    ; when_
        take_key
        [ if_ (b ==:. 0xF0) [ releasing <--. 1 ]
          @@ elif (b ==:. 0xE0) [ extended <--. 1 ]
               [ releasing <--. 0
               ; extended <--. 0
               ; if_ ((b ==:. 0x12) &: ~:(extended.value)) [ left_shift <-- ~:(releasing.value) ]
                 @@ elif (b ==:. 0x59) [ right_shift <-- ~:(releasing.value) ]
                 @@ elif (b ==:. 0x14) [ ctrl <-- ~:(releasing.value) ]
                 @@ elif releasing.value []
                 @@ elif (b ==:. 0x58) [ caps <-- ~:(caps.value) ]
                 @@ elif (msb b) []
                 @@ elif (ch ==:. 3)
                      (* Ctrl-C: the program's (Sys.Break), and the line so
                         far dropped, as a shell does *)
                      ([ interrupt <-- vdd; length <--. 0 ]
                       (* what follows on a line of its own *)
                       @ [ when_ (length.value <>:. 0) (echo (of_int ~width:8 10)) ])
                 @@ elif
                      (ch ==:. 8)
                      [ when_
                          (length.value <>:. 0)
                          (echo (of_int ~width:8 8) @ [ length <-- length.value -:. 1; erasing <--. 2 ])
                      ]
                 @@ elif
                      (ch ==:. 10)
                      (echo ch @ [ store <-- vdd; store_char <-- ch; length <-- length.value +:. 1; ready <--. 1 ])
                 @@ elif
                      ((ch ==:. 9) |: (ch >=:. 32))
                      [ when_
                          (length.value <:. 254)
                          (echo ch @ [ store <-- vdd; store_char <-- ch; length <-- length.value +:. 1 ])
                      ]
                      []
               ]
        ]
    ; when_
        (take &: available)
        [ read_at <-- read_at.value +:. 1
        ; when_
            (read_at.value +:. 1 ==: length.value)
            [ ready <--. 0; length <--. 0; read_at <--. 0 ]
        ]
    ];
  { O.interrupt = interrupt.value
  ; remaining = mux2 ready.value (length.value -: read_at.value) (zero 8)
  ; take_key
  ; echo_valid = echo_valid.value
  ; echo_data = echo_data.value
  ; value = mux2 available (of_int ~width:24 1 @: line.(0)) (zero 32)
  }
;;
