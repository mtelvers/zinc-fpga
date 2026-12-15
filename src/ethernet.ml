(* An Ethernet MAC for the Nexys A7's LAN8720A PHY, over RMII at 100 Mb/s:
   two bits each cycle of the 50 MHz clock, which is also the system clock.

   Receiving: a frame (after the preamble and start delimiter) is written
   into one of [slots] 2 KB slots and kept if its frame check sequence is
   right (the CRC-32 of the data and FCS leaves 0xDEBB20E3), it's 64 to
   2047 bytes, and the PHY flagged no error; with every slot full it's
   dropped. The program takes frames in order:
     rx (read)       0x10000 + the oldest frame's length, or 0 if none
     rx_data (read)  its next byte
     rx (write)      done with it
   With the filter on, only frames to [mac] or to broadcast are kept (the
   others aren't counted); with it off (as at reset), every frame is.
     mac0, mac1, mac2 (write)  the address, 16 bits each, first byte highest
     filter (write)            1: on, 0: off

   Sending: the program writes the frame's bytes (destination address to the
   end of the payload) and then its length; the MAC sends the preamble, the
   bytes, zeros up to the 60-byte minimum, the FCS, and waits the 96-bit
   gap.
     tx_data (write) the next byte
     tx (write)      send that many bytes (and start again from byte 0)
     tx (read)       1 while sending

   Counts (read): frames received, frames with a bad FCS, frames dropped.

   RMII's CRS_DV goes low and high on alternate dibits once the carrier has
   gone but data is still coming; two lows in a row end the frame. *)

open! Base
open Hardcaml
open Signal

let slots = 8
let slot_bits = 11 (* 2048 bytes *)

module I = struct
  type 'a t =
    { crs_dv : 'a
    ; rxd : 'a [@bits 2]
    ; rx_er : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { tx_en : 'a
    ; txd : 'a [@bits 2]
    ; rdata : 'a [@bits 32] (* the I/O read the cycle before, if it was ours; else 0 *)
    }
  [@@deriving hardcaml]
end

(* CRC-32 (reflected, polynomial 0xEDB88320) of [crc] after one more byte. *)
let crc_byte crc byte =
  let poly = of_int ~width:32 0xEDB88320 in
  let c = ref (crc ^: uresize byte 32) in
  for _ = 1 to 8 do
    c := mux2 (lsb !c) (srl !c 1 ^: poly) (srl !c 1)
  done;
  !c
;;

let create ~clock ~clear (io : _ Io_port.t) (i : _ I.t) : _ O.t =
  let spec = Reg_spec.create ~clock ~clear () in
  let is a = io.addr ==:. a in
  let open Always in
  (* Receive. The inputs are registered in the I/O blocks (for the timing
     in Clocking), then kept one more cycle to see two lows of CRS_DV. The
     input registers have no reset, which an I/O block's register would
     have to share, and say so in the Verilog too: in one build Vivado
     didn't pack them. *)
  let input s =
    Signal.add_attribute
      (reg (Reg_spec.create ~clock ()) s)
      (Rtl_attribute.create ~value:(String "TRUE") "IOB")
  in
  let crs = input i.crs_dv
  and rxd = input i.rxd
  and rx_er = reg spec i.rx_er in
  let crs_before = reg spec crs in
  let slot_index_bits = Int.ceil_log2 slots in
  let module Rx = struct
    type t =
      | Idle
      | Preamble
      | Data
    [@@deriving compare, enumerate, sexp_of]
  end
  in
  let rx_sm = State_machine.create (module Rx) spec in
  let shift = Variable.reg spec ~width:6 in
  let dibit = Variable.reg spec ~width:2 in
  let count = Variable.reg spec ~width:slot_bits in
  let crc = Variable.reg spec ~width:32 in
  let bad = Variable.reg spec ~width:1 in
  let write_slot = Variable.reg spec ~width:slot_index_bits in
  let read_slot = Variable.reg spec ~width:slot_index_bits in
  let read_pointer = Variable.reg spec ~width:slot_bits in
  let full = Array.init slots ~f:(fun _ -> Variable.reg spec ~width:1) in
  let lengths = Array.init slots ~f:(fun _ -> Variable.reg spec ~width:slot_bits) in
  let received = Variable.reg spec ~width:30 in
  let bad_fcs = Variable.reg spec ~width:30 in
  let dropped = Variable.reg spec ~width:30 in
  let byte_we = Variable.wire ~default:gnd in
  let mac_part a = reg spec ~enable:(io.we &: is a) (sel_bottom io.wdata 16) in
  let mac = concat_msb [ mac_part Io_map.eth_mac0; mac_part Io_map.eth_mac1; mac_part Io_map.eth_mac2 ] in
  let filter = reg spec ~enable:(io.we &: is Io_map.eth_filter) io.wdata.:(0) in
  let to_us = Variable.reg spec ~width:1 in
  let to_all = Variable.reg spec ~width:1 in
  let wanted = ~:filter |: to_us.value |: to_all.value in
  let byte = rxd @: shift.value in
  let slot_full = mux write_slot.value (Array.to_list (Array.map full ~f:(fun f -> f.value))) in
  let release = io.we &: is Io_map.eth_rx in
  let take_byte = io.re &: is Io_map.eth_rx_data in
  compile
    [ rx_sm.switch
        [ Idle, [ when_ (crs &: (rxd ==:. 1)) [ rx_sm.set_next Preamble ] ]
        ; ( Preamble
          , [ if_ (~:crs) [ rx_sm.set_next Idle ]
              @@ elif
                   (rxd ==:. 3)
                   [ dibit <--. 0
                   ; count <--. 0
                   ; to_us <--. 1
                   ; to_all <--. 1
                   ; crc <--. 0xFFFF_FFFF
                   ; bad <--. 0
                   ; rx_sm.set_next Data
                   ]
                   []
            ] )
        ; ( Data
          , [ if_
                (~:crs &: ~:crs_before)
                [ rx_sm.set_next Idle
                ; (* The end: keep it if it's whole and right. *)
                  if_
                    (bad.value
                     |: (count.value <:. 64)
                     |: (crc.value <>:. 0xDEBB_20E3)
                     |: ~:wanted)
                    [ when_
                        (~:(bad.value) &: wanted)
                        [ bad_fcs <-- bad_fcs.value +:. 1 ]
                    ]
                    [ if_
                        slot_full
                        [ dropped <-- dropped.value +:. 1 ]
                        [ received <-- received.value +:. 1
                        ; write_slot <-- write_slot.value +:. 1
                        ]
                    ]
                ]
                [ shift <-- sel_top byte 6
                ; dibit <-- dibit.value +:. 1
                ; when_ rx_er [ bad <--. 1 ]
                ; when_
                    (dibit.value ==:. 3)
                    [ byte_we <-- (~:(bad.value) &: ~:slot_full)
                    ; crc <-- crc_byte crc.value byte
                    ; count <-- count.value +:. 1
                    ; (* The destination, as it comes: ours, or broadcast? *)
                      when_
                        (count.value <:. 6)
                        [ when_
                            (byte
                             <>: mux
                                   (sel_bottom count.value 3)
                                   (List.init 6 ~f:(fun k ->
                                      mac.:[47 - (8 * k), 40 - (8 * k)])))
                            [ to_us <--. 0 ]
                        ; when_ (byte <>:. 0xFF) [ to_all <--. 0 ]
                        ]
                    ; when_ (count.value ==:. (1 lsl slot_bits) - 1) [ bad <--. 1 ]
                    ]
                ]
            ] )
        ]
    ; (* Slot bookkeeping: a frame kept fills its slot; the program's
         release empties the oldest. *)
      proc
        (List.init slots ~f:(fun n ->
           let keep =
             rx_sm.is Data
             &: ~:crs
             &: ~:crs_before
             &: ~:(bad.value)
             &: (count.value >=:. 64)
             &: (crc.value ==:. 0xDEBB_20E3)
             &: wanted
             &: ~:slot_full
             &: (write_slot.value ==:. n)
           in
           proc
             [ when_ keep [ full.(n) <--. 1; lengths.(n) <-- count.value -:. 4 ]
             ; when_
                 (release &: (read_slot.value ==:. n) &: full.(n).value)
                 [ full.(n) <--. 0 ]
             ]))
    ; when_
        release
        [ when_
            (mux read_slot.value (Array.to_list (Array.map full ~f:(fun f -> f.value))))
            [ read_slot <-- read_slot.value +:. 1 ]
        ; read_pointer <--. 0
        ]
    ; when_ take_byte [ read_pointer <-- read_pointer.value +:. 1 ]
    ];
  let rx_buffer =
    Ram.create
      ~name:"eth_rx"
      ~attributes:[ Rtl_attribute.Vivado.Ram_style.block ]
      ~collision_mode:Read_before_write
      ~size:(slots lsl slot_bits)
      ~write_ports:
        [| { write_clock = clock
           ; write_address = write_slot.value @: count.value
           ; write_enable = byte_we.value
           ; write_data = byte
           }
        |]
      ~read_ports:
        [| { read_clock = clock
           ; read_address = read_slot.value @: read_pointer.value
           ; read_enable = take_byte
           }
        |]
      ()
  in
  (* Send. *)
  let module Tx = struct
    type t =
      | Idle
      | Preamble
      | Data
      | Pad
      | Fcs
      | Gap
    [@@deriving compare, enumerate, sexp_of]
  end
  in
  let tx_sm = State_machine.create (module Tx) spec in
  let tx_write = Variable.reg spec ~width:slot_bits in
  let tx_length = Variable.reg spec ~width:slot_bits in
  let tx_index = Variable.reg spec ~width:slot_bits in
  let tx_dibit = Variable.reg spec ~width:2 in
  let tx_count = Variable.reg spec ~width:6 in
  let tx_byte = Variable.reg spec ~width:8 in
  let tx_crc = Variable.reg spec ~width:32 in
  let tx_en = Variable.reg spec ~width:1 in
  let txd = Variable.reg spec ~width:2 in
  let write_byte = io.we &: is Io_map.eth_tx_data in
  let send = io.we &: is Io_map.eth_tx &: tx_sm.is Idle in
  (* The buffer's next byte: the read address leads [tx_index] by one, so
     the byte for [tx_index] is there when it's needed. *)
  let tx_read_address = Variable.wire ~default:(zero slot_bits) in
  let tx_buffer =
    Ram.create
      ~name:"eth_tx"
      ~attributes:[ Rtl_attribute.Vivado.Ram_style.block ]
      ~collision_mode:Read_before_write
      ~size:(1 lsl slot_bits)
      ~write_ports:
        [| { write_clock = clock
           ; write_address = tx_write.value
           ; write_enable = write_byte
           ; write_data = sel_bottom io.wdata 8
           }
        |]
      ~read_ports:
        [| { read_clock = clock; read_address = tx_read_address.value; read_enable = vdd } |]
      ()
  in
  let next_byte = tx_buffer.(0) in
  (* Send a dibit of [tx_byte]; after the fourth, [after] (the next byte's
     choice). *)
  let send_dibit after =
    [ tx_en <--. 1
    ; txd <-- mux tx_dibit.value (List.init 4 ~f:(fun n -> tx_byte.value.:[(2 * n) + 1, 2 * n]))
    ; tx_dibit <-- tx_dibit.value +:. 1
    ; when_ (tx_dibit.value ==:. 3) after
    ]
  in
  let fcs = ~:(tx_crc.value) in
  compile
    [ when_ write_byte [ tx_write <-- tx_write.value +:. 1 ]
    ; tx_read_address <-- tx_index.value
    ; tx_sm.switch
        [ ( Idle
          , [ tx_en <--. 0
            ; when_
                send
                [ tx_length <-- sel_bottom io.wdata slot_bits
                ; tx_write <--. 0
                ; tx_index <--. 0
                ; tx_dibit <--. 0
                ; tx_count <--. 0
                ; tx_byte <--. 0x55
                ; tx_crc <--. 0xFFFF_FFFF
                ; tx_sm.set_next Preamble
                ]
            ] )
        ; ( Preamble
          , (* Seven 0x55s and the start delimiter, 0xD5. *)
            send_dibit
              [ tx_count <-- tx_count.value +:. 1
              ; tx_byte <-- mux2 (tx_count.value ==:. 6) (of_int ~width:8 0xD5) (of_int ~width:8 0x55)
              ; when_
                  (tx_count.value ==:. 7)
                  [ tx_byte <-- next_byte
                  ; tx_index <-- tx_index.value +:. 1
                  ; tx_count <--. 0
                  ; tx_sm.set_next Data
                  ]
              ] )
        ; ( Data
          , send_dibit
              [ tx_crc <-- crc_byte tx_crc.value tx_byte.value
              ; if_
                  (tx_index.value ==: tx_length.value)
                  [ tx_byte <--. 0
                  ; if_ (tx_length.value <:. 60) [ tx_sm.set_next Pad ] [ tx_sm.set_next Fcs ]
                  ]
                  [ tx_byte <-- next_byte; tx_index <-- tx_index.value +:. 1 ]
              ] )
        ; ( Pad
          , send_dibit
              [ tx_crc <-- crc_byte tx_crc.value tx_byte.value
              ; tx_index <-- tx_index.value +:. 1
              ; when_ (tx_index.value ==:. 59) [ tx_sm.set_next Fcs ]
              ] )
        ; ( Fcs
          , (* [tx_byte] isn't used: the FCS's bytes, least significant first. *)
            [ tx_en <--. 1
            ; txd
              <-- mux
                    (tx_count.value.:[1, 0] @: tx_dibit.value)
                    (List.init 16 ~f:(fun n -> fcs.:[(2 * n) + 1, 2 * n]))
            ; tx_dibit <-- tx_dibit.value +:. 1
            ; when_
                (tx_dibit.value ==:. 3)
                [ tx_count <-- tx_count.value +:. 1
                ; when_ (tx_count.value ==:. 3) [ tx_count <--. 0; tx_sm.set_next Gap ]
                ]
            ] )
        ; ( Gap
          , [ tx_en <--. 0
            ; txd <--. 0
            ; tx_count <-- tx_count.value +:. 1
            ; when_ (tx_count.value ==:. 47) [ tx_sm.set_next Idle ]
            ] )
        ]
    ];
  let current_full = mux read_slot.value (Array.to_list (Array.map full ~f:(fun f -> f.value))) in
  let current_length =
    mux read_slot.value (Array.to_list (Array.map lengths ~f:(fun l -> l.value)))
  in
  let value =
    mux2
      (is Io_map.eth_rx)
      (mux2 current_full (of_int ~width:32 0x10000 |: uresize current_length 32) (zero 32))
      (mux2
         (is Io_map.eth_tx)
         (uresize ~:(tx_sm.is Idle) 32)
         (mux2
            (is Io_map.eth_received)
            (uresize received.value 32)
            (mux2
               (is Io_map.eth_bad_fcs)
               (uresize bad_fcs.value 32)
               (mux2 (is Io_map.eth_dropped) (uresize dropped.value 32) (zero 32)))))
  in
  let was_data = reg spec ~enable:io.re (is Io_map.eth_rx_data) in
  { O.tx_en = tx_en.value
  ; txd = txd.value
  ; rdata =
      mux2 was_data (uresize rx_buffer.(0) 32) (reg spec ~enable:io.re value)
  }
;;
