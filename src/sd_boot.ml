(* Loading a program from the SD card, in hardware: bring the card up, find
   the boot image through the partition table, and stream it out a byte at
   a time. The board feeds the bytes to its command processor in place of
   the UART, so an image is just what the host would have sent: the bulk
   code and data writes and the register settings (tools/sd-format.sh,
   `zinc image`).

   The card (SPI mode; SD Physical Layer Simplified Specification): 80
   clocks deselected, CMD0, CMD8 (version 2 cards only), CMD55 + ACMD41
   with HCS until ready, CMD58 to check it's high capacity (SDHC or SDXC:
   blocks are addressed by number). Then single-block reads (CMD17):
   block 0, the MBR, for the first partition of type 0xDA; that partition's
   first block, the header ("ZINC", then the stream's length in bytes, big-
   endian); and the blocks after it, the stream.

   [error] when [finished]: 0 done; 1 no card (CMD0); 2 not a version 2
   card (CMD8); 3 never ready (ACMD41); 4 not high capacity; 5 a read
   refused (CMD17); 6 no data token; 7 no 0xDA partition; 8 no "ZINC"
   header; 9 stopped by the board (no progress). *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { start : 'a
    ; abort : 'a (* give up: deselect the card and finish, error 9 *)
    ; full : 'a (* the board can't take a byte now *)
    ; miso : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { active : 'a (* the loader has the card: its pins are ours *)
    ; sck : 'a
    ; mosi : 'a
    ; cs_n : 'a
    ; valid : 'a (* [byte] is the stream's next *)
    ; byte : 'a [@bits 8]
    ; finished : 'a
    ; error : 'a [@bits 4]
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Idle
    | Clocks
    | Cmd_send
    | Cmd_response
    | After_cmd0
    | After_cmd8
    | Acmd41
    | After_cmd55
    | After_acmd41
    | After_cmd58
    | Read_block
    | After_cmd17
    | Token
    | Data
    | Crc
    | After_block
    | Finished
  [@@deriving compare, enumerate, sexp_of]
end

(* What the block being read is for. *)
let phase_mbr = 0
let phase_header = 1
let phase_stream = 2

let create ?slow_half ?fast_half ?(acmd41_tries = 1_000_000) ~clock ~clear (i : _ I.t)
  : _ O.t
  =
  let spec = Reg_spec.create ~clock ~clear () in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let start_xfer = Variable.wire ~default:gnd in
  let tx = Variable.wire ~default:(ones 8) in
  let fast = Variable.reg spec ~width:1 in
  let engine =
    Sd_spi.Engine.create
      ?slow_half
      ?fast_half
      spec
      ~start:start_xfer.value
      ~byte:tx.value
      ~fast:fast.value
      ~miso:i.miso
  in
  (* A transfer in flight: [pending] from the start until the byte's in. *)
  let pending = Variable.reg spec ~width:1 in
  let got = pending.value &: ~:(engine.busy) in
  let rx = engine.received in
  let select = Variable.reg spec ~width:1 in
  let count = Variable.reg spec ~width:20 in
  let tries = Variable.reg spec ~width:20 in
  let command = Variable.reg spec ~width:48 in
  let r1 = Variable.reg spec ~width:8 in
  let after = Variable.reg spec ~width:3 in
  let phase = Variable.reg spec ~width:2 in
  let block = Variable.reg spec ~width:32 in
  let index = Variable.reg spec ~width:10 in
  let entry_type = Variable.reg spec ~width:8 in
  let found = Variable.reg spec ~width:1 in
  let partition = Variable.reg spec ~width:32 in
  let magic_ok = Variable.reg spec ~width:1 in
  let length = Variable.reg spec ~width:32 in
  let error = Variable.reg spec ~width:4 in
  let valid = Variable.wire ~default:gnd in
  let active = Variable.reg spec ~width:1 in
  (* Start a transfer of [byte]. *)
  let xfer byte = [ start_xfer <-- vdd; tx <-- byte; pending <--. 1 ] in
  let fail code = [ error <--. code; select <--. 0; active <--. 0; sm.set_next Finished ] in
  (* Send command [cmd] with [arg]; its R1 response is then in [r1], and the
     state machine goes to [next]. *)
  let after_states =
    State.[ After_cmd0; After_cmd8; After_cmd55; After_acmd41; After_cmd58; After_cmd17 ]
  in
  let after_index s =
    Option.value_exn (List.findi after_states ~f:(fun _ s' -> State.compare s s' = 0)) |> fst
  in
  let send_command ~cmd ~arg ~crc next =
    [ command <-- concat_msb [ of_int ~width:8 (0x40 lor cmd); arg; of_int ~width:8 crc ]
    ; count <--. 0
    ; after <--. after_index next
    ; sm.set_next Cmd_send
    ]
  in
  let arg n = of_int ~width:32 n in
  (* The byte at [index] of a block, by phase. *)
  let byte_in_mbr =
    let off = index.value -:. 446 in
    let field = sel_bottom off 4 in
    [ when_
        ((index.value >=:. 446) &: (index.value <:. 510))
        [ when_ (field ==:. 4) [ entry_type <-- rx ]
        ; when_
            ((entry_type.value ==:. 0xDA) &: ~:(found.value) &: (field >=:. 8) &: (field <=:. 11))
            [ (* The first block, little-endian. *)
              partition <-- rx @: sel_top partition.value 24
            ; when_ (field ==:. 11) [ found <--. 1 ]
            ]
        ]
    ]
  in
  let byte_in_header =
    [ when_
        (index.value <:. 4)
        [ when_
            (rx <>: mux (sel_bottom index.value 2) (List.map [ 'Z'; 'I'; 'N'; 'C' ] ~f:(fun c -> of_int ~width:8 (Char.to_int c))))
            [ magic_ok <--. 0 ]
        ]
    ; when_
        ((index.value >=:. 4) &: (index.value <:. 8))
        [ length <-- sel_bottom length.value 24 @: rx ]
    ]
  in
  let begin_ =
    [ active <--. 1; select <--. 0; fast <--. 0; error <--. 0; count <--. 0; sm.set_next Clocks ]
  in
  compile
    [ when_ got [ pending <--. 0 ]
    ; sm.switch
        [ Idle, [ when_ i.start begin_ ]
        ; ( Clocks
          , (* 80 clocks with the card deselected. *)
            [ when_
                (~:(pending.value) &: ~:(engine.busy))
                [ if_
                    (count.value ==:. 10)
                    ([ select <--. 1; tries <--. 0 ] @ send_command ~cmd:0 ~arg:(arg 0) ~crc:0x95 After_cmd0)
                    (xfer (ones 8) @ [ count <-- count.value +:. 1 ])
                ]
            ] )
        ; ( Cmd_send
          , (* 0xFF, then the six bytes of the command. *)
            [ when_
                (~:(pending.value) &: ~:(engine.busy))
                [ if_
                    (count.value ==:. 7)
                    [ count <--. 0; sm.set_next Cmd_response ]
                    [ (if_ (count.value ==:. 0) (xfer (ones 8))
                         (xfer (sel_top command.value 8) @ [ command <-- sll command.value 8 ]))
                    ; count <-- count.value +:. 1
                    ]
                ]
            ] )
        ; ( Cmd_response
          , (* Up to 10 bytes until one has bit 7 clear. *)
            [ if_
                got
                [ if_
                    ((~:(msb rx)) |: (count.value ==:. 10))
                    [ r1 <-- rx
                    ; count <--. 0
                    ; switch
                        after.value
                        (List.mapi after_states ~f:(fun n s ->
                           of_int ~width:3 n, [ sm.set_next s ]))
                    ]
                    (xfer (ones 8) @ [ count <-- count.value +:. 1 ])
                ]
                [ when_ (~:(pending.value) &: ~:(engine.busy) &: (count.value ==:. 0))
                    (xfer (ones 8) @ [ count <--. 1 ])
                ]
            ] )
        ; ( After_cmd0
          , [ if_
                (r1.value ==:. 0x01)
                (send_command ~cmd:8 ~arg:(arg 0x1AA) ~crc:0x87 After_cmd8)
                [ if_
                    (tries.value ==:. 10)
                    (fail 1)
                    ([ tries <-- tries.value +:. 1 ]
                     @ send_command ~cmd:0 ~arg:(arg 0) ~crc:0x95 After_cmd0)
                ]
            ] )
        ; ( After_cmd8
          , (* The 4 bytes of R7 follow; ignore them. *)
            [ if_
                (r1.value <>:. 0x01)
                (fail 2)
                [ when_
                    (~:(pending.value) &: ~:(engine.busy))
                    [ if_
                        (count.value ==:. 4)
                        [ tries <--. 0; sm.set_next Acmd41 ]
                        (xfer (ones 8) @ [ count <-- count.value +:. 1 ])
                    ]
                ]
            ] )
        ; Acmd41, send_command ~cmd:55 ~arg:(arg 0) ~crc:0x01 After_cmd55
        ; ( After_cmd55
          , send_command ~cmd:41 ~arg:(of_int ~width:32 0x4000_0000) ~crc:0x01 After_acmd41 )
        ; ( After_acmd41
          , [ if_
                (r1.value ==:. 0)
                (send_command ~cmd:58 ~arg:(arg 0) ~crc:0x01 After_cmd58)
                [ if_
                    (tries.value ==:. acmd41_tries)
                    (fail 3)
                    [ tries <-- tries.value +:. 1; sm.set_next Acmd41 ]
                ]
            ] )
        ; ( After_cmd58
          , (* The OCR: its first byte's bit 6 is CCS, high capacity. *)
            [ when_
                (~:(pending.value) &: ~:(engine.busy))
                [ if_
                    (count.value ==:. 4)
                    [ phase <--. phase_mbr
                    ; block <--. 0
                    ; found <--. 0
                    ; fast <--. 1
                    ; sm.set_next Read_block
                    ]
                    (xfer (ones 8) @ [ count <-- count.value +:. 1 ])
                ]
            ; when_
                (got &: (count.value ==:. 1) &: ~:(rx.:(6)))
                (fail 4)
            ] )
        ; Read_block, send_command ~cmd:17 ~arg:block.value ~crc:0x01 After_cmd17
        ; ( After_cmd17
          , [ if_
                (r1.value <>:. 0)
                (fail 5)
                [ count <--. 0; sm.set_next Token ]
            ] )
        ; ( Token
          , [ if_
                got
                [ if_
                    (rx ==:. 0xFE)
                    [ index <--. 0; magic_ok <--. 1; sm.set_next Data ]
                    [ if_ (count.value ==:. 0xF_FFFF) (fail 6) [ count <-- count.value +:. 1 ] ]
                ]
                [ when_ (~:(pending.value) &: ~:(engine.busy)) (xfer (ones 8)) ]
            ] )
        ; ( Data
          , [ if_
                got
                [ index <-- index.value +:. 1
                ; switch
                    phase.value
                    [ of_int ~width:2 phase_mbr, byte_in_mbr
                    ; of_int ~width:2 phase_header, byte_in_header
                    ; ( of_int ~width:2 phase_stream
                      , [ when_
                            (length.value <>:. 0)
                            [ valid <-- vdd; length <-- length.value -:. 1 ]
                        ] )
                    ]
                ; when_ (index.value ==:. 511) [ count <--. 0; sm.set_next Crc ]
                ]
                [ when_
                    (~:(pending.value)
                     &: ~:(engine.busy)
                     &: ~:((phase.value ==:. phase_stream) &: i.full))
                    (xfer (ones 8))
                ]
            ] )
        ; ( Crc
          , [ when_
                (~:(pending.value) &: ~:(engine.busy))
                [ if_
                    (count.value ==:. 2)
                    [ sm.set_next After_block ]
                    (xfer (ones 8) @ [ count <-- count.value +:. 1 ])
                ]
            ] )
        ; ( After_block
          , [ switch
                phase.value
                [ ( of_int ~width:2 phase_mbr
                  , [ if_
                        found.value
                        [ block <-- partition.value
                        ; phase <--. phase_header
                        ; length <--. 0
                        ; sm.set_next Read_block
                        ]
                        (fail 7)
                    ] )
                ; ( of_int ~width:2 phase_header
                  , [ if_
                        magic_ok.value
                        [ block <-- block.value +:. 1
                        ; phase <--. phase_stream
                        ; sm.set_next Read_block
                        ]
                        (fail 8)
                    ] )
                ; ( of_int ~width:2 phase_stream
                  , [ if_
                        (length.value ==:. 0)
                        [ error <--. 0; select <--. 0; active <--. 0; sm.set_next Finished ]
                        [ block <-- block.value +:. 1; sm.set_next Read_block ]
                    ] )
                ]
            ] )
        ; Finished, [ when_ i.start begin_ ]
        ]
    ; when_ i.abort (fail 9)
    ];
  { O.active = active.value
  ; sck = engine.sck
  ; mosi = engine.mosi
  ; cs_n = ~:(select.value)
  ; valid = valid.value
  ; byte = rx
  ; finished = sm.is Finished
  ; error = error.value
  }
;;
