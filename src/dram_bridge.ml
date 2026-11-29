(* From the core's clock domain to LiteDRAM's (fpga/zinc_ddr_top.v): one
   request at a time, either a 64-bit beat on the controller's native port
   (the caches' backing memory) or a 32-bit access to its control registers
   (the host's DDR2 initialisation and read leveling).

   The two sides hand over with toggles through two-flop synchronisers: the
   requester sets up its request registers, then flips [req]; the DRAM side
   sees the flip, does the access, sets up the answer and flips [ack]. Each
   side's registers are stable while the other reads them. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a (* the core's *)
    ; clear : 'a
    ; dram_clock : 'a (* LiteDRAM's user_clk *)
    ; dram_clear : 'a (* its user_rst *)
      (* The caches' backing port (Memory.O / Machine.O). *)
    ; mem_valid : 'a
    ; mem_we : 'a
    ; mem_addr : 'a [@bits 32] (* 64-bit beats *)
    ; mem_wdata : 'a [@bits 64]
      (* A control register access from the host: [csr_start] for one cycle. *)
    ; csr_start : 'a
    ; csr_we : 'a
    ; csr_addr : 'a [@bits 32] (* byte address *)
    ; csr_wdata : 'a [@bits 32]
      (* LiteDRAM, in its own domain. *)
    ; cmd_ready : 'a
    ; wdata_ready : 'a
    ; rdata_valid : 'a
    ; rdata_data : 'a [@bits 64]
    ; wb_ack : 'a
    ; wb_dat_r : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { mem_ready : 'a
    ; mem_rvalid : 'a
    ; mem_rdata : 'a [@bits 64]
    ; csr_done : 'a (* for one cycle; [csr_rdata] holds a read's value *)
    ; csr_rdata : 'a [@bits 32]
      (* To LiteDRAM. *)
    ; cmd_valid : 'a
    ; cmd_we : 'a
    ; cmd_addr : 'a [@bits 24]
    ; wdata_valid : 'a
    ; wdata_we : 'a [@bits 8]
    ; wdata_data : 'a [@bits 64]
    ; rdata_ready : 'a
    ; wb_adr : 'a [@bits 30]
    ; wb_dat_w : 'a [@bits 32]
    ; wb_cyc : 'a
    ; wb_stb : 'a
    ; wb_we : 'a
    ; wb_sel : 'a [@bits 4]
    }
  [@@deriving hardcaml]
end

module Core_state = struct
  type t =
    | Idle
    | Waiting
    | Answer (* mem_ready this cycle; a read's data the next *)
    | Read_data
  [@@deriving compare, enumerate, sexp_of]
end

module Dram_state = struct
  type t =
    | Idle
    | Command
    | Write_data
    | Read_data
    | Register
  [@@deriving compare, enumerate, sexp_of]
end

let create (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let dspec = Reg_spec.create ~clock:i.dram_clock ~clear:i.dram_clear () in
  let sync spec x = reg spec (reg spec x) in
  (* Core side: the request, held until answered. *)
  let csm = State_machine.create (module Core_state) spec in
  let req = Variable.reg spec ~width:1 in
  let is_csr = Variable.reg spec ~width:1 in
  let we = Variable.reg spec ~width:1 in
  let addr = Variable.reg spec ~width:32 in
  let wdata = Variable.reg spec ~width:64 in
  let ack_seen = Variable.reg spec ~width:1 in
  let csr_done = Variable.wire ~default:gnd in
  (* DRAM side: the answer. *)
  let dsm = State_machine.create (module Dram_state) dspec in
  let ack = Variable.reg dspec ~width:1 in
  let req_seen = Variable.reg dspec ~width:1 in
  let answer = Variable.reg dspec ~width:64 in
  let ack_synced = sync spec ack.value in
  let req_synced = sync dspec req.value in
  compile
    [ csm.switch
        [ ( Idle
          , [ if_
                i.csr_start
                [ is_csr <--. 1
                ; we <-- i.csr_we
                ; addr <-- i.csr_addr
                ; wdata <-- uresize i.csr_wdata 64
                ; req <-- ~:(req.value)
                ; csm.set_next Waiting
                ]
              @@ elif
                   i.mem_valid
                   [ is_csr <--. 0
                   ; we <-- i.mem_we
                   ; addr <-- i.mem_addr
                   ; wdata <-- i.mem_wdata
                   ; req <-- ~:(req.value)
                   ; csm.set_next Waiting
                   ]
                   []
            ] )
        ; ( Waiting
          , [ when_
                (ack_synced <>: ack_seen.value)
                [ ack_seen <-- ack_synced
                ; if_ is_csr.value [ csr_done <-- vdd; csm.set_next Idle ] [ csm.set_next Answer ]
                ]
            ] )
        ; Answer, [ if_ we.value [ csm.set_next Idle ] [ csm.set_next Read_data ] ]
        ; Read_data, [ csm.set_next Idle ]
        ]
    ; dsm.switch
        [ ( Idle
          , [ when_
                (req_synced <>: req_seen.value)
                [ req_seen <-- req_synced
                ; if_ is_csr.value [ dsm.set_next Register ] [ dsm.set_next Command ]
                ]
            ] )
        ; ( Command
          , [ when_
                i.cmd_ready
                [ if_ we.value [ dsm.set_next Write_data ] [ dsm.set_next Read_data ] ]
            ] )
        ; Write_data, [ when_ i.wdata_ready [ ack <-- ~:(ack.value); dsm.set_next Idle ] ]
        ; ( Read_data
          , [ when_
                i.rdata_valid
                [ answer <-- i.rdata_data; ack <-- ~:(ack.value); dsm.set_next Idle ]
            ] )
        ; ( Register
          , [ when_
                i.wb_ack
                [ answer <-- uresize i.wb_dat_r 64; ack <-- ~:(ack.value); dsm.set_next Idle ]
            ] )
        ]
    ];
  let in_register = dsm.is Register in
  { O.mem_ready = csm.is Answer
  ; mem_rvalid = csm.is Read_data
  ; mem_rdata = answer.value
  ; csr_done = csr_done.value
  ; csr_rdata = sel_bottom answer.value 32
  ; cmd_valid = dsm.is Command
  ; cmd_we = we.value
  ; cmd_addr = sel_bottom addr.value 24
  ; wdata_valid = dsm.is Write_data
  ; wdata_we = ones 8
  ; wdata_data = wdata.value
  ; rdata_ready = dsm.is Read_data
  ; wb_adr = sel_bottom (srl addr.value 2) 30
  ; wb_dat_w = sel_bottom wdata.value 32
  ; wb_cyc = in_register
  ; wb_stb = in_register
  ; wb_we = in_register &: we.value
  ; wb_sel = ones 4
  }
;;
