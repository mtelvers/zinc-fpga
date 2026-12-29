(* The board's devices behind the core's I/O port (Io_map): a read
   ([io_re]) is answered the cycle after, in [rdata], and the answer holds
   until the next read; a write ([io_we]) takes effect at once.

   - the id and scratch registers
   - the text console on the VGA port (Console)
   - the keyboard: a PS/2 receiver (Ps2) and a FIFO of the bytes not read
     yet; reading the keyboard register takes the oldest
   - the microSD slot, in SPI mode (Sd_spi)
   - Ethernet: a MAC on the PHY's RMII (Ethernet). *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { ps2_clk : 'a
    ; ps2_data : 'a
    ; sd_miso : 'a
    ; sd_card_detect : 'a
    ; eth : 'a Ethernet.I.t [@rtlprefix "eth_"]
    ; stdio_set : 'a (* from the host: the stdio register <- [stdio_value] *)
    ; stdio_value : 'a
    ; inject_valid : 'a (* from the host: a byte as if from the keyboard *)
    ; inject_byte : 'a [@bits 8]
    ; boot_ms : 'a [@bits 32] (* the board's: Io_map.boot_ms *)
    ; switches : 'a [@bits 16]
    ; buttons : 'a [@bits 5]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { red : 'a [@bits 4]
    ; green : 'a [@bits 4]
    ; blue : 'a [@bits 4]
    ; hsync : 'a
    ; vsync : 'a
    ; sd_sck : 'a
    ; sd_mosi : 'a
    ; sd_cs_n : 'a
    ; eth_tx_en : 'a
    ; eth_txd : 'a [@bits 2]
    ; rdata : 'a [@bits 32]
    ; interrupt : 'a (* Ctrl-C on the keyboard, while the console is stdio *)
    ; leds : 'a [@bits 16]
    ; leds_owned : 'a
    ; display : 'a [@bits 32]
    ; display_owned : 'a
    ; tone : 'a (* the square wave's level *)
    ; tone_on : 'a
    }
  [@@deriving hardcaml]
end

let create ?(ps2_idle_cycles = 100_000) ~clock ~clear (core : _ Core.O.t) (i : _ I.t) : _ O.t
  =
  let spec = Reg_spec.create ~clock ~clear () in
  let is a = core.io_addr ==:. a in
  let scratch = reg spec ~enable:(core.io_we &: is Io_map.scratch) core.io_wdata in
  let stdio =
    reg
      spec
      ~enable:((core.io_we &: is Io_map.stdio) |: i.stdio_set)
      (mux2 i.stdio_set i.stdio_value (lsb core.io_wdata))
  in
  (* The board's: switches and buttons (synchronised), LEDs, the 7-segment
     display and a tone, the program's once it writes them. *)
  let sync x = reg spec (reg spec x) in
  let switches = sync i.switches
  and buttons = sync i.buttons in
  let leds = reg spec ~enable:(core.io_we &: is Io_map.leds) (sel_bottom core.io_wdata 16) in
  let leds_owned = reg_fb spec ~width:1 ~f:(fun o -> o |: (core.io_we &: is Io_map.leds)) in
  let display = reg spec ~enable:(core.io_we &: is Io_map.display) core.io_wdata in
  let display_owned = reg_fb spec ~width:1 ~f:(fun o -> o |: (core.io_we &: is Io_map.display)) in
  let half_period = reg spec ~enable:(core.io_we &: is Io_map.tone) (sel_bottom core.io_wdata 26) in
  let tone_count =
    reg_fb spec ~width:26 ~f:(fun c -> mux2 (c >=: half_period -:. 1) (zero 26) (c +:. 1))
  in
  let tone_on = half_period <>:. 0 in
  let tone_level =
    reg_fb spec ~width:1 ~f:(fun l -> mux2 (tone_on &: (tone_count >=: half_period -:. 1)) ~:l l)
  in
  let port = Io_port.of_core core in
  let echo_valid = Signal.wire 1
  and echo_data = Signal.wire 8 in
  let console = Console.create ~echo_valid ~echo_data ~clock ~clear port in
  let sd =
    Sd_spi.create ~clock ~clear port { miso = i.sd_miso; card_detect = i.sd_card_detect }
  in
  let key = Ps2.create ~idle_cycles:ps2_idle_cycles spec ~ps2_clk:i.ps2_clk ~ps2_data:i.ps2_data in
  let eth = Ethernet.create ~clock ~clear port i.eth in
  let editor_take = Signal.wire 1 in
  let take_key = (core.io_re &: is Io_map.keyboard) |: editor_take in
  let keys =
    Fifo.create
      ~showahead:true
      ~capacity:2048 (* typing ahead while the toplevel is busy: one block RAM *)
      ~clock
      ~clear
      ~wr:(key.valid |: i.inject_valid)
      ~d:(mux2 key.valid key.data i.inject_byte)
      ~rd:take_key
      ()
  in
  (* While the console is stdio, the line editor has the keyboard. *)
  let editor =
    Line_editor.create
      ~clock
      ~clear
      ~enable:stdio
      ~key_valid:~:(keys.empty)
      ~key_byte:keys.q
      ~take:(core.io_re &: is Io_map.tty_in)
  in
  editor_take <== editor.take_key;
  echo_valid <== editor.echo_valid;
  echo_data <== editor.echo_data;
  let value =
    mux2
      (is Io_map.id)
      (of_int ~width:32 Io_map.id_value)
      (mux2
         (is Io_map.scratch)
         scratch
         (mux2
            (is Io_map.keyboard)
            (mux2 keys.empty (zero 32) (of_int ~width:24 1 @: keys.q))
            (mux2
               (is Io_map.stdio)
               (uresize stdio 32)
               (mux2
                  (is Io_map.tty_in)
                  editor.value
                  (mux2
                     (is Io_map.tty_line)
                     (uresize editor.remaining 32)
                     (mux2
                        (is Io_map.boot_ms)
                        i.boot_ms
                        (mux2
                           (is Io_map.leds)
                           (uresize leds 32)
                           (mux2
                              (is Io_map.switches)
                              (uresize switches 32)
                              (mux2 (is Io_map.buttons) (uresize buttons 32) (zero 32))))))))))
  in
  { O.interrupt = editor.interrupt
  ; red = console.red
  ; green = console.green
  ; blue = console.blue
  ; hsync = console.hsync
  ; vsync = console.vsync
  ; sd_sck = sd.sck
  ; sd_mosi = sd.mosi
  ; sd_cs_n = sd.cs_n
  ; eth_tx_en = eth.tx_en
  ; eth_txd = eth.txd
  ; rdata = reg spec ~enable:core.io_re value |: console.rdata |: sd.rdata |: eth.rdata
  ; leds
  ; leds_owned
  ; display
  ; display_owned
  ; tone = tone_level
  ; tone_on
  }
;;
