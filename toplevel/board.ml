(* The board's own: its 16 LEDs, 16 switches, 5 buttons, the 8-digit
   7-segment display and a tone on the audio output (Io_map's board
   registers). The LEDs and the display show the machine's state until a
   program writes them.

     Board.leds 0b1010;;           Board.led 3 true;;
     Board.switches ();;           Board.switch 2;;     Board.button `Up;;
     Board.display 0xCAFE;;        Board.beep 440 0.2;;  *)

external io_read : int -> int = "zinc_io_read"
external io_write : int -> int -> unit = "zinc_io_write"

(* Io_map *)
let leds_register = 0x0600
let switches_register = 0x0601
let buttons_register = 0x0602
let display_register = 0x0603
let tone_register = 0x0604
let clock_hz = 50_000_000

let leds n = io_write leds_register (n land 0xFFFF)
let read_leds () = io_read leds_register

let led n on =
  let l = read_leds () in
  leds (if on then l lor (1 lsl n) else l land lnot (1 lsl n))
;;

let switches () = io_read switches_register
let switch n = switches () land (1 lsl n) <> 0

type button =
  [ `Centre
  | `Up
  | `Left
  | `Right
  | `Down
  ]

let button (b : button) =
  let bit =
    match b with
    | `Centre -> 0
    | `Up -> 1
    | `Left -> 2
    | `Right -> 3
    | `Down -> 4
  in
  io_read buttons_register land (1 lsl bit) <> 0
;;

(* 8 hex digits (the low 31 bits of an int). *)
let display n = io_write display_register n

(* A square wave at [hz] until [silence] (0: silence). *)
let tone hz = io_write tone_register (if hz <= 0 then 0 else clock_hz / (2 * hz))
let silence () = tone 0

let wait seconds =
  let until = Sys.time () +. seconds in
  while Sys.time () < until do
    ()
  done
;;

(* A note of [hz] for [seconds]. *)
let beep hz seconds =
  tone hz;
  wait seconds;
  silence ()
;;
