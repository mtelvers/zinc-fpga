(* First bitstream: a free-running counter shown on the 16 LEDs.

   Each clock cycle the counter advances by [1 + SW], so the switches set the
   speed. The LEDs show the top 16 bits of the counter. At 100 MHz with all
   switches off and the default [led_shift] of 27, LED[0] toggles about every
   1.3 s. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a [@rtlname "CLK100MHZ"]
    ; cpu_resetn : 'a [@rtlname "CPU_RESETN"] (* the red CPU RESET button, active low *)
    ; sw : 'a [@bits 16] [@rtlname "SW"]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = { led : 'a [@bits 16] [@rtlname "LED"] } [@@deriving hardcaml]
end

let create ?(led_shift = 27) (i : _ I.t) : _ O.t =
  let width = led_shift + 16 in
  let spec = Reg_spec.create ~clock:i.clock ~clear:~:(i.cpu_resetn) () in
  let count =
    reg_fb spec ~width ~f:(fun count -> count +: (uresize i.sw width +:. 1))
  in
  { O.led = select count (width - 1) led_shift }
;;
