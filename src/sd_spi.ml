(* The microSD slot in SPI mode: a byte at a time, the SD protocol being
   the program's (board/sd.ml).

   SPI mode 0: the clock idles low, both sides take a bit on its rising edge
   and change on its falling edge, most significant bit first. (The card's
   bit is taken here at the falling edge, through a two-register
   synchroniser, so as it was two cycles before: at the rising edge when
   the clock is fast.) Writing the
   data register sends a byte and receives one; reading it gives 0x100 +
   the byte received once the transfer is over, or 0 until then. The
   control register's bit 0 selects the card (chip select low), and bit 1
   picks the fast clock: [fast_half] cycles per half period instead of
   [slow_half] (12.5 MHz or 390 kHz from 50 MHz; a card starts at 400 kHz
   at most). Reading it gives the card-detect pin in bit 0.

   The Nexys A7 powers the card while SD_RESET is low. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { miso : 'a (* SD_DAT[0] *)
    ; card_detect : 'a (* SD_CD *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { sck : 'a
    ; mosi : 'a (* SD_CMD *)
    ; cs_n : 'a (* SD_DAT[3] *)
    ; rdata : 'a [@bits 32] (* the I/O read the cycle before, if it was ours; else 0 *)
    }
  [@@deriving hardcaml]
end

(* The byte engine: send [byte] and receive one when [start] is high; [busy]
   until it's done (from the cycle after [start]). Shared with Sd_boot. *)
module Engine = struct
  type t =
    { busy : Signal.t
    ; received : Signal.t (* 8 bits: the last byte received *)
    ; sck : Signal.t
    ; mosi : Signal.t
    }

  let create ?(slow_half = 64) ?(fast_half = 2) spec ~start ~byte ~fast ~miso =
    let open Always in
    let miso = reg spec (reg spec miso) in
    let half_bits = Int.ceil_log2 (Int.max slow_half fast_half + 1) in
    let timer = Variable.reg spec ~width:half_bits in
    let busy = Variable.reg spec ~width:1 in
    let sck = Variable.reg spec ~width:1 in
    let bits_left = Variable.reg spec ~width:4 in
    let out = Variable.reg spec ~width:8 in
    let received = Variable.reg spec ~width:8 in
    let half =
      mux2 fast (of_int ~width:half_bits fast_half) (of_int ~width:half_bits slow_half)
    in
    compile
      [ if_
          start
          [ busy <--. 1; out <-- byte; bits_left <--. 8; timer <--. 0; sck <--. 0 ]
        @@ elif
             (busy.value &: (timer.value ==: half -:. 1))
             [ timer <--. 0
             ; if_
                 (~:(sck.value))
                 [ sck <--. 1 ]
                 [ (* Falling edge: take the card's bit (through the
                      synchroniser, as it was at the rising edge), then the
                      next bit out, or done. *)
                   sck <--. 0
                 ; received <-- sel_bottom received.value 7 @: miso
                 ; out <-- sll out.value 1
                 ; bits_left <-- bits_left.value -:. 1
                 ; when_ (bits_left.value ==:. 1) [ busy <--. 0 ]
                 ]
             ]
        @@ elif busy.value [ timer <-- timer.value +:. 1 ] []
      ];
    { busy = busy.value; received = received.value; sck = sck.value; mosi = msb out.value }
  ;;
end

let create ?slow_half ?fast_half ~clock ~clear (io : _ Io_port.t) (i : _ I.t) : _ O.t =
  let spec = Reg_spec.create ~clock ~clear () in
  let is a = io.addr ==:. a in
  let write_control = io.we &: is Io_map.sd_control in
  let start = io.we &: is Io_map.sd_data in
  let select = reg spec ~enable:write_control io.wdata.:(0) in
  let fast = reg spec ~enable:write_control io.wdata.:(1) in
  let card_detect = reg spec (reg spec i.card_detect) in
  let engine =
    Engine.create ?slow_half ?fast_half spec ~start ~byte:(sel_bottom io.wdata 8) ~fast ~miso:i.miso
  in
  let value =
    mux2
      (is Io_map.sd_control)
      (uresize card_detect 32)
      (mux2
         (is Io_map.sd_data)
         (mux2 (engine.busy |: start) (zero 32) (of_int ~width:24 1 @: engine.received))
         (zero 32))
  in
  { O.sck = engine.sck
  ; mosi = engine.mosi
  ; cs_n = ~:select
  ; rdata = reg spec ~enable:io.re value
  }
;;
