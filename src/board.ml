(* Top level for the Nexys A7: the ZINC core plus a UART loader.

   [create] is the logic, clocked by [clock]; [create_top] adds the clock
   generation used on the FPGA. The host talks to the board over the USB-UART with fixed 9-byte packets:

     command (1 byte) | address (4 bytes, big-endian) | data (4 bytes, big-endian)

   'C'  write code word [data] at [address]
   'D'  write data word [data] at [address]
   'R'  set register [address] to [data]: 0 sp, 1 heap, 2 env, 3 globals
        (the core's initial state), 4 the 7-segment display, 5 the heap pointer
        to resume a host call with, 6 the stdio register (Io_map: bit 0 of
        [data])
   'G'  start the core
   'K'  finish a host call with result [data]; with [address] 1, raise the
        exception [data] instead; with [address] 2, run the call again with
        [data] heap words reserved; with [address] 3, don't finish but set
        the core's global data pointer to [data] (caml_realloc_global);
        with [address] 4, collect, then run the call again (Gc.full_major); 5,
        Ctrl-C (Sys.Break); 6, the byte [data] as if from the keyboard; 7,
        the core standalone ([data] 1) or not, kept while the host talks
   'M'  read data word [address]                  -> 4 bytes
   'B'  read [data] data words from [address]     -> 4 bytes each (1..65535)
   'S'  status                                      -> 42 bytes:
        flags (bit 0 running, 1 halted, 2 unimplemented, 3 uncaught exception,
        4 out of memory, 5 waiting for a host call), opcode, pc, accu,
        instructions executed, cycles, garbage collections, the globals
        pointer (which the collector moves), sp, the heap pointer, and the
        heap words reserved for the current host call, and the C_CALL
        made last (arguments in the high 16 bits, the primitive id)
   'A'  await: the status once the core stops (or after 0.5 s), then the
        4 words at sp                                  -> 42 + 16 bytes
   'L'  load from the SD card (Sd_boot): its image is commands like these,
        run as if they'd come from the UART      -> 'k', or '0' + an error
   'J'  the board's own DDR2 bring-up (Ddr_init_hw): its result, with bit
        30 set once it has finished                    -> 4 bytes
   'P'  ping                                        -> "ZINC"
   'X'  reset the core, whatever it is doing (memory is left alone)
   'Y'  bulk code write: [data] words (1..65535) from [address] follow, 4 bytes
        each, big-endian, with no packet framing
   'Z'  the same for data
   'W'  write DDR2 controller register [address] (a byte address) -> "k"
   'Q'  read DDR2 controller register [address]                  -> 4 bytes
   'T'  why the last standalone run stopped (kept across the boot again):
        bit 31 set if one has, 30 uncaught, 29 unimplemented, 28 out of
        memory, 23-0 the pc                                -> 4 bytes

   Status flags bit 7: the board has DDR2 (code and data are cached in front
   of it; the host must initialise it with 'W' and 'Q' first); bit 6: the
   DDR2 is initialised. Each command waits for the memory to be idle (a
   cache miss can hold it for a while).

   Replies are big-endian too. Memory can only be written or read while the
   core is stopped. If a packet stops part-way (no byte for [timeout] cycles),
   the partial packet is discarded, so the host can always resynchronise.

   The 7-segment display shows the number of instructions executed, in hex,
   until the host sets it with 'R' 4. LED 0 is running, LED 1 halted, LED 2
   unimplemented opcode, LED 3 uncaught exception, and LEDs 15-8 the current
   opcode. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a [@rtlname "CLK100MHZ"]
    ; cpu_resetn : 'a [@rtlname "CPU_RESETN"]
    ; uart_rx : 'a [@rtlname "UART_TXD_IN"] (* named from the host's side *)
    ; ps2_clk : 'a [@rtlname "PS2_CLK"]
    ; ps2_data : 'a [@rtlname "PS2_DATA"]
    ; sd_cd : 'a [@rtlname "SD_CD"]
    ; sd_dat0 : 'a [@rtlname "SD_DAT0"] (* the card's data out in SPI mode *)
    ; eth_crsdv : 'a [@rtlname "ETH_CRSDV"]
    ; eth_rxd : 'a [@bits 2] [@rtlname "ETH_RXD"]
    ; eth_rxerr : 'a [@rtlname "ETH_RXERR"]
    ; sw0 : 'a [@rtlname "SW0"] (* up: boot from the SD card without a host *)
    ; sw_hi : 'a [@bits 15] [@rtlname "SW_HI"] (* SW15..SW1, the program's *)
    ; btn : 'a [@bits 5] [@rtlname "BTN"] (* down, right, left, up, centre *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { led : 'a [@bits 16] [@rtlname "LED"]
    ; uart_tx : 'a [@rtlname "UART_RXD_OUT"]
    ; an : 'a [@bits 8] [@rtlname "AN"]
    ; ca : 'a [@rtlname "CA"]
    ; cb : 'a [@rtlname "CB"]
    ; cc : 'a [@rtlname "CC"]
    ; cd : 'a [@rtlname "CD"]
    ; ce : 'a [@rtlname "CE"]
    ; cf : 'a [@rtlname "CF"]
    ; cg : 'a [@rtlname "CG"]
    ; dp : 'a [@rtlname "DP"]
    ; vga_r : 'a [@bits 4] [@rtlname "VGA_R"]
    ; vga_g : 'a [@bits 4] [@rtlname "VGA_G"]
    ; vga_b : 'a [@bits 4] [@rtlname "VGA_B"]
    ; vga_hs : 'a [@rtlname "VGA_HS"]
    ; vga_vs : 'a [@rtlname "VGA_VS"]
    ; sd_reset : 'a [@rtlname "SD_RESET"] (* low: the card is powered *)
    ; sd_sck : 'a [@rtlname "SD_SCK"]
    ; sd_cmd : 'a [@rtlname "SD_CMD"] (* data to the card in SPI mode *)
    ; sd_dat3 : 'a [@rtlname "SD_DAT3"] (* chip select in SPI mode *)
    ; eth_rstn : 'a [@rtlname "ETH_RSTN"]
    ; eth_txen : 'a [@rtlname "ETH_TXEN"]
    ; eth_txd : 'a [@bits 2] [@rtlname "ETH_TXD"]
    ; eth_refclk : 'a [@rtlname "ETH_REFCLK"] (* from the clocking, in create_top *)
    ; aud_pwm : 'a [@rtlname "AUD_PWM"] (* open drain, in the top level: 1 floats *)
    ; aud_sd : 'a [@rtlname "AUD_SD"] (* the amplifier on *)
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Receive
    | Bulk
    | Command
    | Peek_address
    | Peek_data
    | Register
    | Await
    | Respond
    | Respond_wait
  [@@deriving compare, enumerate, sexp_of]
end

let response_bytes = 42

(* What the board exchanges with a DDR2 bridge (Dram_bridge), if it has one:
   the caches' backing memory, and register accesses for the host. *)
module To_dram = struct
  type 'a t =
    { mem_valid : 'a
    ; mem_we : 'a
    ; mem_addr : 'a [@bits 32]
    ; mem_wdata : 'a [@bits 256]
    ; csr_start : 'a
    ; csr_we : 'a
    ; csr_addr : 'a [@bits 32]
    ; csr_wdata : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module From_dram = struct
  type 'a t =
    { mem_ready : 'a
    ; mem_rvalid : 'a
    ; mem_rdata : 'a [@bits 256]
    ; csr_done : 'a
    ; csr_rdata : 'a [@bits 32]
    ; init_done : 'a (* synchronised to the board's clock *)
    }
  [@@deriving hardcaml]
end

(* No DDR2: register accesses complete at once and read 0. *)
let no_dram =
  { From_dram.mem_ready = gnd
  ; mem_rvalid = gnd
  ; mem_rdata = zero 256
  ; csr_done = vdd
  ; csr_rdata = zero 32
  ; init_done = gnd
  }
;;

let create_with
  ?(clocks_per_bit = 868)
  ?(timeout = 10_000_000)
  ?(phy_reset_cycles = 500_000)
  ?(ddr_init_delay = 4_000_000)
  ?(load_watchdog = 100_000_000)
  ?(clock_hz = 50_000_000)
  ~layout
  ~memory
  ?dram
  (i : _ I.t)
  : _ O.t * _ To_dram.t
  =
  let has_dram = Option.is_some dram in
  let dram = Option.value dram ~default:no_dram in
  let open Always in
  (* The reset button (and, on the FPGA, the MMCM's LOCKED) is asynchronous
     to the clock. Synchronise it through two registers before it becomes
     the synchronous clear of every register in the design. Driving the clear
     straight from LOCKED was nextpnr's critical path: 30 ns of routing. *)
  let reset =
    let free = Reg_spec.create ~clock:i.clock () in
    reg free (reg free ~:(i.cpu_resetn))
  in
  let spec = Reg_spec.create ~clock:i.clock ~clear:reset () in
  let uart = Uart.Rx.create ~clocks_per_bit spec i.uart_rx in
  (* Bytes wait in a FIFO until the state machine takes them, so that none
     is lost while a command waits for memory (a cache miss on the DDR2 can
     take as long as a byte on the line). *)
  let rx_take = Variable.wire ~default:gnd in
  let rx_fifo =
    Fifo.create
      ~showahead:true
      ~capacity:32
      ~clock:i.clock
      ~clear:reset
      ~wr:uart.valid
      ~d:uart.data
      ~rd:rx_take.value
      ()
  in
  (* 'L': load from the SD card. The loader's bytes go through their own
     FIFO and replace the UART's as the commands' input until it has
     finished and they've all been taken; then the board answers with a
     byte: 'k', or '0' + the loader's error. *)
  let load_start = Variable.wire ~default:gnd in
  let from_sd = Variable.reg (Reg_spec.create ~clock:i.clock ~clear:reset ()) ~width:1 in
  let sd_take = Variable.wire ~default:gnd in
  let sd_fifo_full = Signal.wire 1 in
  (* A load that makes no progress for [load_watchdog] cycles is given up:
     the board answers 'M' if memory was busy all that while, else 'T'.
     Progress is a byte taken: a byte offered (valid) but held back, memory
     being stuck, isn't. *)
  let load_abort = Signal.wire 1 in
  let sd_boot =
    Sd_boot.create
      ~clock:i.clock
      ~clear:reset
      { start = load_start.value; abort = load_abort; full = sd_fifo_full; miso = i.sd_dat0 }
  in
  let sd_fifo =
    Fifo.create
      ~showahead:true
      ~capacity:32
      ~clock:i.clock
      ~clear:reset
      ~wr:sd_boot.valid
      ~d:sd_boot.byte
      ~rd:sd_take.value
      ()
  in
  sd_fifo_full <== sd_fifo.full;
  let uart_rx = { Uart.Rx.valid = ~:(rx_fifo.empty); data = rx_fifo.q } in
  let rx =
    { Uart.Rx.valid = mux2 from_sd.value ~:(sd_fifo.empty) uart_rx.valid
    ; data = mux2 from_sd.value sd_fifo.q uart_rx.data
    }
  in
  let sm = State_machine.create (module State) spec in
  let reg width = Variable.reg spec ~width in
  let packet = reg 72 in
  let received = reg 4 in
  let idle = reg (Int.ceil_log2 (timeout + 1)) in
  let init_sp = reg 32 in
  let init_heap = reg 32 in
  let init_env = reg 32 in
  let init_globals = reg 32 in
  let init_pc = reg 32 in
  let display = reg 32 in
  let display_set = reg 1 in
  let host_heap = reg 32 in
  let peek_addr = reg Layout.data_bits in
  let peek_left = reg 16 in
  let await_count = reg 25 in (* words still to send for 'M' or 'B' *)
  let response = reg (8 * response_bytes) in
  let to_send = reg 6 in
  let start = Variable.wire ~default:gnd in
  let host_continue = Variable.wire ~default:gnd in
  let host_raise = Variable.wire ~default:gnd in
  let host_retry = Variable.wire ~default:gnd in
  let core_reset = Variable.wire ~default:gnd in
  let code_we = Variable.wire ~default:gnd in
  let data_we = Variable.wire ~default:gnd in
  let host_set_globals = Variable.wire ~default:gnd in
  let host_collect = Variable.wire ~default:gnd in
  (* Bulk writes: the next address, words still to come, the word being
     assembled (bytes so far) and whether it waits to be written. *)
  let bulk_code = reg 1 in
  let bulk_addr = reg 32 in
  let bulk_left = reg 16 in
  let bulk_word = reg 32 in
  let bulk_bytes = reg 2 in
  let bulk_pending = reg 1 in
  let bulk_data = reg 32 in
  let peek_re = Variable.wire ~default:gnd in
  let csr_start = Variable.wire ~default:gnd in
  let stdio_set = Variable.wire ~default:gnd in
  (* Booting without a host (SW0 up when the DDR2 is ready, and nothing
     heard from the host): load from the card as 'L' would, then the
     console as stdio and start, the core standalone. 0 armed, 1 loading,
     2 done or disarmed (the host spoke first). *)
  let autoboot = reg 2 in
  let autoboot_error = reg 4 in
  (* Milliseconds since configuration (or reset), and their count when the
     boot from the card started the core: Io_map.boot_ms. *)
  let ms_cycles = clock_hz / 1000 in
  let ms_tick =
    Signal.reg_fb spec ~width:(Int.ceil_log2 ms_cycles) ~f:(fun c ->
      Signal.(mux2 (c ==:. ms_cycles - 1) (zero (width c)) (c +:. 1)))
  in
  let ms_since_reset =
    Signal.reg_fb spec ~width:32 ~f:(fun c -> Signal.(mux2 (ms_tick ==:. ms_cycles - 1) (c +:. 1) c))
  in
  let boot_ms = reg 32 in
  (* For 'V': the boot's load: bytes taken from the card, and whether the
     watchdog stopped it (bit 31) with memory busy (bit 30). *)
  let autoboot_taken = reg 24 in
  let autoboot_stalled = reg 1 in
  let autoboot_busy = reg 1 in
  let standalone = reg 1 in
  (* The host's Ctrl-C ('K' 5); and why the last standalone run stopped
     ('T'), kept across the boot again that follows: bit 31 set, 30
     uncaught, 29 unimplemented, 28 out of memory, 23-0 the pc. *)
  let host_interrupt = Variable.wire ~default:gnd in
  (* For testing without a keyboard ('K' 6, 'R' 8): a key's byte from the
     host, and standalone kept while the host talks to the board. *)
  let inject = Variable.wire ~default:gnd in
  let standalone_hold = reg 1 in
  let last_stop = reg 32 in
  let stdio_force = Variable.wire ~default:gnd in
  let sw0 = Signal.reg spec (Signal.reg spec i.sw0) in
  (* With DDR2, the board brings it up itself (Ddr_init_hw), starting
     [ddr_init_delay] cycles after reset; meanwhile 'W' and 'Q' mustn't be
     used. *)
  let ddr_init_owns = Signal.wire 1 in
  let ddr_init =
    if has_dram
    then (
      let bits = Int.ceil_log2 (ddr_init_delay + 1) in
      let count =
        Signal.reg_fb spec ~width:bits ~f:(fun c -> mux2 (c ==:. ddr_init_delay) c (c +:. 1))
      in
      let start = Signal.reg spec (count ==:. ddr_init_delay -  1) in
      Ddr_init_hw.create
        ~clock:i.clock
        ~clear:reset
        { start
        ; abort = csr_start.value
        ; csr_done = dram.csr_done
        ; csr_rdata = dram.csr_rdata
        })
    else
      { Ddr_init_hw.O.csr_start = gnd
      ; csr_we = gnd
      ; csr_addr = zero 32
      ; csr_wdata = zero 32
      ; active = gnd
      ; finished = gnd
      ; result = zero 32
      }
  in
  let send = Variable.wire ~default:gnd in
  let command = sel_top packet.value 8 in
  let address = packet.value.:[63, 32] in
  let data = packet.value.:[31, 0] in
  let io_rdata = Signal.wire 32 in
  let interrupt = Signal.wire 1 in
  let machine =
    Machine.create
      ~layout
      ~memory
      { Machine.I.clock = i.clock
      ; clear = reset |: core_reset.value
      ; start = start.value
      ; init_sp = init_sp.value
      ; init_heap = init_heap.value
      ; init_env = init_env.value
      ; init_globals = init_globals.value
      ; init_pc = init_pc.value
      ; load_code_we = code_we.value
      ; load_code_addr = sel_bottom (mux2 bulk_pending.value bulk_addr.value address) Layout.code_bits
      ; load_code_data = mux2 bulk_pending.value bulk_data.value data
      ; load_data_we = data_we.value
      ; load_data_addr = sel_bottom (mux2 bulk_pending.value bulk_addr.value address) Layout.data_bits
      ; load_data_data = mux2 bulk_pending.value bulk_data.value data
      ; peek_re = peek_re.value
      ; peek_addr = peek_addr.value
      ; mem_ready = dram.mem_ready
      ; mem_rvalid = dram.mem_rvalid
      ; mem_rdata = dram.mem_rdata
      ; host_set_globals = host_set_globals.value
      ; host_collect = host_collect.value
      ; host_continue = host_continue.value
      ; host_result = data
      ; host_heap = host_heap.value
      ; host_raise = host_raise.value
      ; host_retry = host_retry.value
      ; io_rdata
      ; standalone = standalone.value
      ; interrupt
      }
  in
  let core = machine.core in
  (* The Ethernet PHY is held in reset for [phy_reset_cycles] (10 ms at
     50 MHz) after ours, with its reference clock running: the LAN8720A
     wants 100 us or more, and released at once it once wedged until the
     board was power-cycled. Until the FPGA is configured, the pin's pull-up
     lets the PHY run without a clock; this resets it properly after. *)
  ddr_init_owns <== (ddr_init.active &: ~:(csr_start.value));
  let phy_out_of_reset =
    let bits = Int.ceil_log2 (phy_reset_cycles + 1) in
    let count =
      Signal.reg_fb spec ~width:bits ~f:(fun c -> mux2 (c ==:. phy_reset_cycles) c (c +:. 1))
    in
    Signal.reg spec (count ==:. phy_reset_cycles)
  in
  let io =
    Io.create ~clock:i.clock ~clear:reset core { ps2_clk = i.ps2_clk
      ; ps2_data = i.ps2_data
      ; sd_miso = i.sd_dat0
      ; sd_card_detect = i.sd_cd
      ; eth = { crs_dv = i.eth_crsdv; rxd = i.eth_rxd; rx_er = i.eth_rxerr }
      ; stdio_set = stdio_set.value
      ; stdio_value = lsb data |: stdio_force.value
      ; inject_valid = inject.value
      ; inject_byte = sel_bottom data 8
      ; boot_ms = boot_ms.value
      ; switches = i.sw_hi @: i.sw0
      ; buttons = i.btn
      }
  in
  io_rdata <== io.rdata;
  interrupt <== (io.interrupt |: host_interrupt.value);
  let tx = Uart.Tx.create ~clocks_per_bit spec ~send:send.value ~data:(sel_top response.value 8) in
  let steps = reg 32 in
  let cycles = reg 32 in
  let char c = of_int ~width:8 (Char.to_int c) in
  let reply ~bytes value =
    (* Left-align the reply in [response]; bytes go out from the top. *)
    let aligned = sll (uresize value (8 * response_bytes)) (8 * (response_bytes - bytes)) in
    [ response <-- aligned
    ; to_send <--. bytes
    ; sm.set_next Respond
    ]
  in
  let done_ = [ received <--. 0; sm.set_next Receive ] in
  let stalled =
    let bits = Int.ceil_log2 (load_watchdog + 1) in
    Signal.reg_fb spec ~width:bits ~f:(fun c ->
      mux2
        (~:(from_sd.value) |: sd_take.value)
        (zero bits)
        (mux2 (c ==:. load_watchdog) c (c +:. 1)))
    ==:. load_watchdog
  in
  load_abort <== stalled;
  let status =
    (concat_msb
    [ of_bool has_dram
    ; dram.init_done
    ; core.host_call
    ; core.out_of_memory
    ; core.uncaught
    ; core.unimplemented
    ; core.halted
    ; core.running
    ; core.opcode
    ; core.pc
    ; core.accu
    ; steps.value
    ; cycles.value
    ; core.collections
    ; core.globals
    ; core.sp
    ; core.heap
    ; core.host_reserved
    ; core.call
    ])
  in
  (* Memory ready for a boot: the DDR2 brought up, or without one, the same
     delay after reset. *)
  let memory_ready =
    if has_dram
    then ddr_init.finished &: ~:(msb ddr_init.result) &: dram.init_done
    else (
      let bits = Int.ceil_log2 (ddr_init_delay + 1) in
      Signal.reg_fb spec ~width:bits ~f:(fun c -> mux2 (c ==:. ddr_init_delay) c (c +:. 1))
      ==:. ddr_init_delay)
  in
  (* About a second more before the boot (12 times the bring-up's delay),
     as the host would take. *)
  let ddr_ready =
    let wait = 12 * ddr_init_delay in
    let bits = Int.ceil_log2 (wait + 1) in
    Signal.reg_fb spec ~width:bits ~f:(fun c ->
      mux2 (~:memory_ready) (zero bits) (mux2 (c ==:. wait) c (c +:. 1)))
    ==:. wait
  in
  compile
    [ (* Booting from the card without a host; the host's first byte
         disarms it, and any later one ends standalone running. *)
      if_
        uart_rx.valid
        [ when_ (autoboot.value ==:. 0) [ autoboot <--. 2 ]
        ; when_ ~:(standalone_hold.value) [ standalone <--. 0 ]
        ]
        [ when_
            ((autoboot.value ==:. 0)
             &: ddr_ready
             &: sw0
             &: sm.is Receive
             &: (received.value ==:. 0)
             &: ~:(from_sd.value))
            [ load_start <-- vdd; from_sd <--. 1; autoboot <--. 1; autoboot_taken <--. 0 ]
        ]
    ; when_ ((autoboot.value ==:. 1) &: sd_take.value) [ autoboot_taken <-- autoboot_taken.value +:. 1 ]
    ; (* With DDR2 (the toplevel's board), a standalone run that stops
         (exit, #quit, anything uncaught): boot again, from the card, as
         after a reset. *)
      when_
        (if has_dram
         then standalone.value &: ~:(standalone_hold.value) &: core.halted &: ~:(uart_rx.valid)
         else gnd)
        [ standalone <--. 0
        ; autoboot <--. 0
        ; last_stop
          <-- (vdd @: core.uncaught @: core.unimplemented @: core.out_of_memory @: zero 4)
              @: sel_bottom core.pc 24
        ]
    ; (* Performance counters, cleared on start. *)
      if_
        start.value
        [ steps <--. 0; cycles <--. 0 ]
        [ when_ core.running [ cycles <-- cycles.value +:. 1 ]
        ; when_ core.at_instruction [ steps <-- steps.value +:. 1 ]
        ]
    ; (* A bulk word is written as soon as memory is free; the next one is
         20 us of UART away. *)
      when_
        (bulk_pending.value &: ~:(machine.busy))
        [ if_ bulk_code.value [ code_we <-- vdd ] [ data_we <-- vdd ]
        ; bulk_pending <--. 0
        ; bulk_addr <-- bulk_addr.value +:. 1
        ]
    ; sm.switch
        [ ( Bulk
          , [ idle <-- idle.value +:. 1
            ; when_ (idle.value ==:. timeout) [ received <--. 0; idle <--. 0; sm.set_next Receive ]
            ; (* Not while a word waits for memory: from the SD card the next
                 can follow sooner than the DDR2 takes the last. *)
              when_
                (rx.valid &: ~:(bulk_pending.value))
                [ if_ from_sd.value [ sd_take <-- vdd ] [ rx_take <-- vdd ]
                ; bulk_word <-- sel_bottom bulk_word.value 24 @: rx.data
                ; bulk_bytes <-- bulk_bytes.value +:. 1
                ; idle <--. 0
                ; when_
                    (bulk_bytes.value ==:. 3)
                    [ bulk_data <-- sel_bottom bulk_word.value 24 @: rx.data
                    ; bulk_pending <--. 1
                    ; bulk_left <-- bulk_left.value -:. 1
                    ; when_ (bulk_left.value ==:. 1) [ received <--. 0; sm.set_next Receive ]
                    ]
                ]
            ] )
        ; ( Receive
          , [ when_
                (from_sd.value &: sd_boot.finished &: sd_fifo.empty &: (received.value ==:. 0))
                ([ from_sd <--. 0
                 ; when_
                     (autoboot.value ==:. 1)
                     [ autoboot <--. 2
                     ; autoboot_error <-- sd_boot.error
                     ; when_
                         (sd_boot.error ==:. 0)
                         [ stdio_set <-- vdd
                         ; stdio_force <-- vdd
                         ; standalone <--. 1
                         ; start <-- vdd
                         ; boot_ms <-- ms_since_reset
                         ]
                     ]
                 ]
                 @ reply
                     ~bytes:1
                     (mux2
                        (sd_boot.error ==:. 0)
                        (char 'k')
                        (char '0' +: uresize sd_boot.error 8)))
            ; idle <-- idle.value +:. 1
            ; when_ (idle.value ==:. timeout) [ received <--. 0; idle <--. 0 ]
            ; when_
                rx.valid
                [ if_ from_sd.value [ sd_take <-- vdd ] [ rx_take <-- vdd ]
                ; packet <-- sel_bottom packet.value 64 @: rx.data
                ; received <-- received.value +:. 1
                ; idle <--. 0
                ; when_ (received.value ==:. 8) [ sm.set_next Command ]
                ]
            ] )
        ; ( Command
          , [ when_ ~:(machine.busy) [ switch
                command
                [ char 'C', [ code_we <-- vdd ] @ done_
                ; char 'D', [ data_we <-- vdd ] @ done_
                ; ( char 'Y'
                  , [ bulk_code <--. 1
                    ; bulk_addr <-- address
                    ; bulk_left <-- sel_bottom data 16
                    ; bulk_bytes <--. 0
                    ; idle <--. 0
                    ; if_ (sel_bottom data 16 ==:. 0) done_ [ sm.set_next Bulk ]
                    ] )
                ; ( char 'Z'
                  , [ bulk_code <--. 0
                    ; bulk_addr <-- address
                    ; bulk_left <-- sel_bottom data 16
                    ; bulk_bytes <--. 0
                    ; idle <--. 0
                    ; if_ (sel_bottom data 16 ==:. 0) done_ [ sm.set_next Bulk ]
                    ] )
                ; ( char 'R'
                  , [ switch
                        (sel_bottom address 3)
                        [ of_int ~width:3 0, [ init_sp <-- data ]
                        ; of_int ~width:3 1, [ init_heap <-- data ]
                        ; of_int ~width:3 2, [ init_env <-- data ]
                        ; of_int ~width:3 3, [ init_globals <-- data ]
                        ; of_int ~width:3 4, [ display <-- data; display_set <--. 1 ]
                        ; of_int ~width:3 5, [ host_heap <-- data ]
                        ; of_int ~width:3 6, [ stdio_set <-- vdd ]
                        ; of_int ~width:3 7, [ init_pc <-- data ]
                        ]
                    ]
                    @ done_ )
                ; char 'G', [ start <-- vdd; display_set <--. 0 ] @ done_
                ; ( char 'K'
                  , [ switch
                        (sel_bottom address 3)
                        [ of_int ~width:3 0, [ host_continue <-- vdd ]
                        ; of_int ~width:3 1, [ host_raise <-- vdd ]
                        ; of_int ~width:3 2, [ host_retry <-- vdd ]
                        ; of_int ~width:3 3, [ host_set_globals <-- vdd ]
                        ; of_int ~width:3 4, [ host_collect <-- vdd ]
                        ; of_int ~width:3 5, [ host_interrupt <-- vdd ]
                        ; of_int ~width:3 6, [ inject <-- vdd ]
                        ; ( of_int ~width:3 7
                          , [ standalone_hold <-- lsb data; standalone <-- lsb data ] )
                        ]
                    ]
                    @ done_ )
                ; ( char 'M'
                  , [ peek_addr <-- sel_bottom address Layout.data_bits
                    ; peek_left <--. 1
                    ; received <--. 0
                    ; sm.set_next Peek_address
                    ] )
                ; ( char 'B'
                  , [ peek_addr <-- sel_bottom address Layout.data_bits
                    ; peek_left <-- sel_bottom data 16
                    ; received <--. 0
                    ; if_
                        (sel_bottom data 16 ==:. 0)
                        [ sm.set_next Receive ]
                        [ sm.set_next Peek_address ]
                    ] )
                ; char 'S', [ received <--. 0 ] @ reply ~bytes:response_bytes status
                ; ( char 'A'
                  , [ received <--. 0; await_count <--. 0; sm.set_next Await ] )
                ; char 'X', [ core_reset <-- vdd ] @ done_
                ; char 'L', [ load_start <-- vdd; from_sd <--. 1 ] @ done_
                ; char 'T', [ received <--. 0 ] @ reply ~bytes:4 last_stop.value
                ; (* debugging: the last firmware call's stub and return *)
                  char 'U', [ received <--. 0 ] @ reply ~bytes:8 (core.last_stub @: core.last_return)
                ; ( char 'V'
                  , [ received <--. 0 ]
                    @ reply
                        ~bytes:4
                        (autoboot_stalled.value @: autoboot_busy.value @: zero 6 @: autoboot_taken.value) )
                ; ( char 'J'
                  , [ received <--. 0 ]
                    @ reply
                        ~bytes:4
                        (ddr_init.result
                         |: sll (uresize ddr_init.finished 32) 30
                         (* and the boot without a host: SW0, standalone,
                            its stage, loading from the card; its load's
                            error *)
                         |: sll (uresize (sw0 @: standalone.value @: autoboot.value @: from_sd.value) 32) 19
                         |: sll (uresize autoboot_error.value 32) 4) )
                ; char 'W', [ csr_start <-- vdd; received <--. 0; sm.set_next Register ]
                ; char 'Q', [ csr_start <-- vdd; received <--. 0; sm.set_next Register ]
                ; ( char 'P'
                  , [ received <--. 0 ]
                    @ reply ~bytes:4 (concat_msb (List.map [ 'Z'; 'I'; 'N'; 'C' ] ~f:char)) )
                ]
            ; (* Unknown command: drop it. *)
              when_
                (List.fold
                   [ 'C'; 'D'; 'R'; 'G'; 'K'; 'M'; 'B'; 'S'; 'P'; 'X'; 'W'; 'Q'; 'Y'; 'Z'; 'A'; 'L'; 'J'; 'V'; 'T'; 'U' ]
                   ~init:vdd
                   ~f:(fun acc c -> acc &: (command <>: char c)))
                done_
            ] ] )
        ; (* 'A': the status once the core stops (or after a while, so the
             host hears from us), then the 4 words at sp: the arguments of
             most host calls. *)
          ( Await
          , [ await_count <-- await_count.value +:. 1
            ; when_
                ((~:(core.running) &: ~:(machine.busy)) |: (await_count.value ==:. 25_000_000))
                (reply ~bytes:response_bytes status
                 @ [ peek_addr <-- sel_bottom (core.sp -:. 1) Layout.data_bits
                   ; peek_left <--. 5
                   ])
            ] )
        ; ( Register
          , [ when_
                dram.csr_done
                [ if_
                    (command ==: char 'W')
                    (reply ~bytes:1 (char 'k'))
                    (reply ~bytes:4 dram.csr_rdata)
                ]
            ] )
        ; (* The peek address goes to the RAM this cycle; data is ready next. *)
          Peek_address, [ peek_re <-- vdd; sm.set_next Peek_data ]
        ; Peek_data, [ when_ ~:(machine.busy) (reply ~bytes:4 machine.peek_data) ]
        ; ( Respond
          , [ if_
                (to_send.value ==:. 0)
                [ (* Block reads: on to the next word, if any. *)
                  if_
                    (peek_left.value >:. 1)
                    [ peek_left <-- peek_left.value -:. 1
                    ; peek_addr <-- peek_addr.value +:. 1
                    ; sm.set_next Peek_address
                    ]
                    [ peek_left <--. 0; sm.set_next Receive ]
                ]
                [ when_ ~:(tx.busy) [ send <-- vdd; sm.set_next Respond_wait ] ]
            ] )
        ; ( Respond_wait
          , [ (* [tx.busy] rises the cycle after [send]. *)
              response <-- sll response.value 8
            ; to_send <-- to_send.value -:. 1
            ; sm.set_next Respond
            ] )
        ]
    ; when_
        stalled
        ([ from_sd <--. 0
         ; bulk_pending <--. 0
         ; when_ (autoboot.value ==:. 1) [ autoboot_stalled <--. 1; autoboot_busy <-- machine.busy ]
         ]
         @ reply ~bytes:1 (mux2 machine.busy (char 'M') (char 'T')))
    ];
  let shown =
    mux2 io.display_owned io.display (mux2 display_set.value display.value steps.value)
  in
  let seven = Seven_seg.create spec shown in
  let segment n = seven.seg.:(n) in
  ( { O.led =
        mux2
          io.leds_owned
          io.leds
          (concat_msb
             [ core.opcode
             ; sw0
             ; from_sd.value
             ; dram.init_done
             ; machine.busy
             ; core.uncaught
             ; core.unimplemented
             ; core.halted
             ; core.running
             ])
    ; uart_tx = tx.tx
    ; an = seven.an
    ; ca = segment 0
    ; cb = segment 1
    ; cc = segment 2
    ; cd = segment 3
    ; ce = segment 4
    ; cf = segment 5
    ; cg = segment 6
    ; dp = vdd
    ; vga_r = io.red
    ; vga_g = io.green
    ; vga_b = io.blue
    ; vga_hs = io.hsync
    ; vga_vs = io.vsync
    ; aud_pwm = io.tone
    ; aud_sd = io.tone_on
    ; sd_reset = gnd
    ; (* The SD card is the loader's while it's loading. *)
      sd_sck = mux2 sd_boot.active sd_boot.sck io.sd_sck
    ; sd_cmd = mux2 sd_boot.active sd_boot.mosi io.sd_mosi
    ; sd_dat3 = mux2 sd_boot.active sd_boot.cs_n io.sd_cs_n
    ; eth_rstn = phy_out_of_reset
    ; eth_txen = io.eth_tx_en
    ; eth_txd = io.eth_txd
    ; eth_refclk = gnd
    }
  , { To_dram.mem_valid = machine.mem_valid
    ; mem_we = machine.mem_we
    ; mem_addr = machine.mem_addr
    ; mem_wdata = machine.mem_wdata
    ; csr_start = csr_start.value |: ddr_init.csr_start
    ; (* The host's access wins (and stops the bring-up). *)
      csr_we = mux2 ddr_init_owns ddr_init.csr_we (command ==: char 'W')
    ; csr_addr = mux2 ddr_init_owns ddr_init.csr_addr address
    ; csr_wdata = mux2 ddr_init_owns ddr_init.csr_wdata data
    } )
;;

(* The block RAM board. *)
let create ?clocks_per_bit ?timeout ?ddr_init_delay (i : _ I.t) : _ O.t =
  fst
    (create_with ?clocks_per_bit ?timeout ?ddr_init_delay ~layout:Layout.bram ~memory:Machine.Bram i)
;;

(* The design as it goes on the FPGA: the logic above, clocked at 50 MHz from
   the MMCM and held in reset until the MMCM has locked. The UART runs at
   2 Mbaud: exactly 25 clocks per bit at 50 MHz. *)
let create_top (i : _ I.t) : _ O.t =
  let clocking = Clocking.mhz_50 i.clock in
  let o =
    create
      ~clocks_per_bit:25
      ~timeout:5_000_000
      { i with clock = clocking.clock; cpu_resetn = i.cpu_resetn &: clocking.locked }
  in
  { o with eth_refclk = clocking.eth_refclk }
;;
