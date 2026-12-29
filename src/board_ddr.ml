(* The board with DDR2: the ZINC core with code and data caches in block RAM
   in front of the 128 MiB DDR2, through LiteDRAM (ddr/build), and the same
   UART protocol as Board. fpga/zinc_ddr_top.v instantiates this next to
   [litedram_core] and owns the DDR2 pins.

   Two clock domains: the core's 50 MHz (from our MMCM) and LiteDRAM's
   75 MHz user clock; Dram_bridge crosses between them. The host must
   initialise the DDR2 (bin/ddrtest.ml's sequence, through 'W' and 'Q')
   before loading a program: until then LiteDRAM holds the user port. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a [@rtlname "CLK100MHZ"]
    ; cpu_resetn : 'a [@rtlname "CPU_RESETN"]
    ; uart_rx : 'a [@rtlname "UART_TXD_IN"]
    ; ps2_clk : 'a [@rtlname "PS2_CLK"]
    ; ps2_data : 'a [@rtlname "PS2_DATA"]
    ; sd_cd : 'a [@rtlname "SD_CD"]
    ; sd_dat0 : 'a [@rtlname "SD_DAT0"]
    ; eth_crsdv : 'a [@rtlname "ETH_CRSDV"]
    ; eth_rxd : 'a [@bits 2] [@rtlname "ETH_RXD"]
    ; eth_rxerr : 'a [@rtlname "ETH_RXERR"]
    ; sw0 : 'a [@rtlname "SW0"]
    ; sw_hi : 'a [@bits 15] [@rtlname "SW_HI"]
    ; btn : 'a [@bits 5] [@rtlname "BTN"]
    ; dram_clock : 'a
    ; dram_clear : 'a
    ; init_done : 'a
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
    { board : 'a Board.O.t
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

(* 32K words each. A 64K-word data cache needs cascaded block RAMs, whose
   slower output left 0.016 ns of slack at 50 MHz, for no visible gain:
   the toplevel spends 1 s of a 31 s session in the core. *)
let memory = Machine.Cached { code_index_bits = 12; data_index_bits = 12 }

let create (i : _ I.t) : _ O.t =
  let clocking = Clocking.mhz_50 i.clock in
  let clock = clocking.clock in
  let reset =
    let free = Reg_spec.create ~clock () in
    reg free (reg free ~:(i.cpu_resetn &: clocking.locked))
  in
  let from_dram = Board.From_dram.Of_signal.wires () in
  let board, to_dram =
    Board.create_with
      ~clocks_per_bit:25
      ~timeout:5_000_000
      ~layout:Layout.ddr
      ~memory
      ~dram:from_dram
      { Board.I.clock
      ; cpu_resetn = i.cpu_resetn &: clocking.locked
      ; uart_rx = i.uart_rx
      ; ps2_clk = i.ps2_clk
      ; ps2_data = i.ps2_data
      ; sd_cd = i.sd_cd
      ; sd_dat0 = i.sd_dat0
      ; eth_crsdv = i.eth_crsdv
      ; eth_rxd = i.eth_rxd
      ; eth_rxerr = i.eth_rxerr
      ; sw0 = i.sw0
      ; sw_hi = i.sw_hi
      ; btn = i.btn
      }
  in
  (* The bridge's two halves hand over with toggles, so they must be reset
     together: CPU RESET (ours) and LiteDRAM's user_rst each reach both
     sides, through synchronisers. With ours alone, the DRAM side kept its
     toggles and the two disagreed: memory was unusable after CPU RESET. *)
  let bridge_clear =
    let free = Reg_spec.create ~clock () in
    reset |: reg free (reg free i.dram_clear)
  in
  let bridge_dram_clear =
    let dfree = Reg_spec.create ~clock:i.dram_clock () in
    i.dram_clear |: reg dfree (reg dfree reset)
  in
  let bridge =
    Dram_bridge.create
      { Dram_bridge.I.clock
      ; clear = bridge_clear
      ; dram_clock = i.dram_clock
      ; dram_clear = bridge_dram_clear
      ; mem_valid = to_dram.mem_valid
      ; mem_we = to_dram.mem_we
      ; mem_addr = to_dram.mem_addr
      ; mem_wdata = to_dram.mem_wdata
      ; csr_start = to_dram.csr_start
      ; csr_we = to_dram.csr_we
      ; csr_addr = to_dram.csr_addr
      ; csr_wdata = to_dram.csr_wdata
      ; cmd_ready = i.cmd_ready
      ; wdata_ready = i.wdata_ready
      ; rdata_valid = i.rdata_valid
      ; rdata_data = i.rdata_data
      ; wb_ack = i.wb_ack
      ; wb_dat_r = i.wb_dat_r
      }
  in
  let spec = Reg_spec.create ~clock () in
  Board.From_dram.Of_signal.assign
    from_dram
    { Board.From_dram.mem_ready = bridge.mem_ready
    ; mem_rvalid = bridge.mem_rvalid
    ; mem_rdata = bridge.mem_rdata
    ; csr_done = bridge.csr_done
    ; csr_rdata = bridge.csr_rdata
    ; init_done = reg spec (reg spec i.init_done)
    };
  { O.board = { board with eth_refclk = clocking.eth_refclk }
  ; cmd_valid = bridge.cmd_valid
  ; cmd_we = bridge.cmd_we
  ; cmd_addr = bridge.cmd_addr
  ; wdata_valid = bridge.wdata_valid
  ; wdata_we = bridge.wdata_we
  ; wdata_data = bridge.wdata_data
  ; rdata_ready = bridge.rdata_ready
  ; wb_adr = bridge.wb_adr
  ; wb_dat_w = bridge.wb_dat_w
  ; wb_cyc = bridge.wb_cyc
  ; wb_stb = bridge.wb_stb
  ; wb_we = bridge.wb_we
  ; wb_sel = bridge.wb_sel
  }
;;
