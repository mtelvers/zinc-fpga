(* DDR2 trial: drive LiteDRAM's control bus and native user port from the
   host, over the UART, so that the host can run the DRAM initialisation and
   read leveling (what LiteX's BIOS does) and then test the memory.

   This sits in LiteDRAM's user clock domain (75 MHz) next to the generated
   [litedram_core]; fpga/ddr_top.v wires the two together and owns the DDR2
   pins. Packets are board.ml's: command (1 byte), address (4 bytes), data
   (4 bytes), big-endian.

   'W'  write control register: byte address [address], value [data] -> "k"
   'Q'  read control register at byte address [address]               -> 4 bytes
   'L'  set the low 32 bits of the write buffer to [data]
   'H'  set the high 32 bits of the write buffer to [data]
   'A'  write the 64-bit buffer to DRAM word [address] (8 bytes each)  -> "k"
   'E'  read DRAM word [address]                          -> 8 bytes, high first
   'S'  status: init_done, init_error, pll_locked in bits 0-2          -> 1 byte
   'P'  ping                                                          -> "DDR2" *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; uart_rx : 'a
    ; init_done : 'a
    ; init_error : 'a
    ; pll_locked : 'a
    ; wb_ack : 'a
    ; wb_dat_r : 'a [@bits 32]
    ; cmd_ready : 'a
    ; wdata_ready : 'a
    ; rdata_valid : 'a
    ; rdata_data : 'a [@bits 64]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { uart_tx : 'a
    ; led : 'a [@bits 16]
    ; wb_adr : 'a [@bits 30]
    ; wb_dat_w : 'a [@bits 32]
    ; wb_cyc : 'a
    ; wb_stb : 'a
    ; wb_we : 'a
    ; wb_sel : 'a [@bits 4]
    ; cmd_valid : 'a
    ; cmd_we : 'a
    ; cmd_addr : 'a [@bits 24]
    ; wdata_valid : 'a
    ; wdata_we : 'a [@bits 8]
    ; wdata_data : 'a [@bits 64]
    ; rdata_ready : 'a
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Receive
    | Command
    | Wishbone
    | Dram_cmd
    | Dram_wdata
    | Dram_rdata
    | Respond
    | Respond_wait
  [@@deriving compare, enumerate, sexp_of]
end

let create ?(clocks_per_bit = 37) ?(timeout = 7_500_000) (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let rx = Uart.Rx.create ~clocks_per_bit spec i.uart_rx in
  let sm = State_machine.create (module State) spec in
  let reg width = Variable.reg spec ~width in
  let packet = reg 72 in
  let received = reg 4 in
  let idle = reg (Int.ceil_log2 (timeout + 1)) in
  let wbuf = reg 64 in
  let wb_write = reg 1 in
  let dram_write = reg 1 in
  let response = reg 64 in
  let to_send = reg 4 in
  let send = Variable.wire ~default:gnd in
  let command = sel_top packet.value 8 in
  let address = packet.value.:[63, 32] in
  let data = packet.value.:[31, 0] in
  let tx = Uart.Tx.create ~clocks_per_bit spec ~send:send.value ~data:(sel_top response.value 8) in
  let char c = of_int ~width:8 (Char.to_int c) in
  let reply ~bytes value =
    [ response <-- sll (uresize value 64) (8 * (8 - bytes))
    ; to_send <--. bytes
    ; received <--. 0
    ; sm.set_next Respond
    ]
  in
  let done_ = [ received <--. 0; sm.set_next Receive ] in
  let known = [ 'W'; 'Q'; 'L'; 'H'; 'A'; 'E'; 'S'; 'P' ] in
  compile
    [ sm.switch
        [ ( Receive
          , [ idle <-- idle.value +:. 1
            ; when_ (idle.value ==:. timeout) [ received <--. 0; idle <--. 0 ]
            ; when_
                rx.valid
                [ packet <-- sel_bottom packet.value 64 @: rx.data
                ; received <-- received.value +:. 1
                ; idle <--. 0
                ; when_ (received.value ==:. 8) [ sm.set_next Command ]
                ]
            ] )
        ; ( Command
          , [ switch
                command
                [ char 'W', [ wb_write <--. 1; sm.set_next Wishbone ]
                ; char 'Q', [ wb_write <--. 0; sm.set_next Wishbone ]
                ; char 'L', [ wbuf <-- wbuf.value.:[63, 32] @: data ] @ done_
                ; char 'H', [ wbuf <-- data @: wbuf.value.:[31, 0] ] @ done_
                ; char 'A', [ dram_write <--. 1; sm.set_next Dram_cmd ]
                ; char 'E', [ dram_write <--. 0; sm.set_next Dram_cmd ]
                ; ( char 'S'
                  , reply ~bytes:1 (concat_msb [ zero 5; i.pll_locked; i.init_error; i.init_done ])
                  )
                ; char 'P', reply ~bytes:4 (concat_msb (List.map [ 'D'; 'D'; 'R'; '2' ] ~f:char))
                ]
            ; when_
                (List.fold known ~init:vdd ~f:(fun acc c -> acc &: (command <>: char c)))
                done_
            ] )
        ; (* Hold cyc and stb until the slave acknowledges. *)
          ( Wishbone
          , [ when_
                i.wb_ack
                [ if_ wb_write.value (reply ~bytes:1 (char 'k')) (reply ~bytes:4 i.wb_dat_r) ]
            ] )
        ; ( Dram_cmd
          , [ when_
                i.cmd_ready
                [ if_ dram_write.value [ sm.set_next Dram_wdata ] [ sm.set_next Dram_rdata ] ]
            ] )
        ; Dram_wdata, [ when_ i.wdata_ready (reply ~bytes:1 (char 'k')) ]
        ; Dram_rdata, [ when_ i.rdata_valid (reply ~bytes:8 i.rdata_data) ]
        ; ( Respond
          , [ if_
                (to_send.value ==:. 0)
                [ sm.set_next Receive ]
                [ when_ ~:(tx.busy) [ send <-- vdd; sm.set_next Respond_wait ] ]
            ] )
        ; ( Respond_wait
          , [ response <-- sll response.value 8
            ; to_send <-- to_send.value -:. 1
            ; sm.set_next Respond
            ] )
        ]
    ];
  let in_wishbone = sm.is Wishbone in
  { O.uart_tx = tx.tx
  ; led =
      concat_msb
        [ zero 8
        ; sm.is Dram_rdata
        ; sm.is Dram_wdata
        ; sm.is Dram_cmd
        ; in_wishbone
        ; zero 1
        ; i.pll_locked
        ; i.init_error
        ; i.init_done
        ]
  ; wb_adr = sel_bottom (srl address 2) 30
  ; wb_dat_w = data
  ; wb_cyc = in_wishbone
  ; wb_stb = in_wishbone
  ; wb_we = in_wishbone &: wb_write.value
  ; wb_sel = of_int ~width:4 0xF
  ; cmd_valid = sm.is Dram_cmd
  ; cmd_we = dram_write.value
  ; cmd_addr = sel_bottom address 24
  ; wdata_valid = sm.is Dram_wdata
  ; wdata_we = of_int ~width:8 0xFF
  ; wdata_data = wbuf.value
  ; rdata_ready = sm.is Dram_rdata
  }
;;
