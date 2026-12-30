# ZINC on FPGA

A CPU whose instruction set is OCaml bytecode, written in
[Hardcaml](https://github.com/janestreet/hardcaml) for the Digilent Nexys
A7-100T. It runs the unmodified OCaml 5.5.2 toplevel, with code and heap in
the board's DDR2.

It's a computer in its own right, like the 1980s micros with BASIC built
in but with OCaml: from the microSD card it boots in ten seconds to an
OCaml prompt on a VGA screen and USB keyboard, with an editor, files,
lessons, OCaml's `Graphics` (320x200, 16 colours), the board's LEDs,
switches, display and sound, and the network: DHCP, TCP, DNS, NTP and HTTP
(Eio and cohttp-eio, on ZINC's own Eio backend), all in OCaml.
[`docs/tour.md`](docs/tour.md) walks through it.

The name comes from Xavier Leroy's 1990 report *The ZINC experiment: an
economical implementation of the ML language*, which introduced the abstract
machine that `ocamlrun` still implements.

The write-up is at
[tunbury.org](https://www.tunbury.org/2026/12/02/zinc-fpga/).

## How it fits together

- **The core** (`src/core.ml`) is a multi-cycle state machine implementing
  every instruction `ocamlc` emits, except the debugger's `EVENT` and `BREAK`. It
  includes closures and partial application, exceptions, effect handlers
  (fibers), objects, a copying garbage collector, and `caml_hash` and
  `caml_compare` in hardware. Values are 32-bit, as on 32-bit OCaml.
- **Lockstep checking** (`sim/`, `test/`): every test program runs in
  Cyclesim and is compared, instruction by instruction, with the trace from
  `ocamlrund` (`OCAMLRUNPARAM=t=2`). The reference is OCaml 5.5.2's runtime
  built for i686 (`tools/build-ocamlrund-i686.sh`), because the standard
  library depends on the word size.
- **The host** (`host/`, `bin/zinc.ml`) loads a bytecode executable into the
  board over a 2 Mbaud UART. It also runs, in OCaml, any C primitive the
  hardware doesn't implement: the core pauses, the host reads the arguments
  from the board's memory, writes the result and resumes the core.
- **Two board designs**: `board` keeps code and data in block RAM, and
  `zinc_ddr` puts them in DDR2 behind write-back caches. DDR2 uses
  [LiteDRAM](https://github.com/enjoy-digital/litedram). The generated core
  is in `ddr/build/gateware/`, and the host does the initialisation and read
  leveling (`host/ddr_init.ml`).

## Devices

The board's devices are reached through two primitives of ZINC's own:

```ocaml
external io_read : int -> int = "zinc_io_read"
external io_write : int -> int -> unit = "zinc_io_write"
```

They read and write 16-bit-addressed registers (`isa/io_map.ml`) on an I/O
port of the core. The hardware is in `src/`:

| | |
|---|---|
| `console.ml` | 80x25 characters of 8x16 (the console-setup VGA font) at 640x400, 70 Hz; 16 colours, hardware scrolling, a cursor |
| `ps2.ml` | the keyboard: the board presents a USB keyboard as PS/2; bytes wait in a FIFO |
| `sd_spi.ml` | the microSD slot in SPI mode, a byte at a time |
| `ethernet.ml` | a 100 Mb/s MAC on the PHY's RMII: 8 receive slots, a send buffer, FCS checked and added, an address filter |

`board/` is the OCaml side, a library for programs on the board: `Console`,
`Keyboard` (UK or US layout), `Sd` (start-up, block reads and writes),
`Fat` (FAT32, read only), `Net` (ARP, IPv4, ping, UDP, a DHCP client) and
`Tcp` (a small passive TCP). The programs:

| | |
|---|---|
| `selftest` | checks the registers, the console and the frame rate |
| `typewriter` | echoes what's typed on the screen |
| `keydump` | shows the keyboard bytes waiting and what they decode to |
| `sdinfo` | brings up the SD card and shows its partition table |
| `sdls` | lists the card's FAT32 partition and shows `config.txt` |
| `netping` | gets an address by DHCP and answers ping for a minute |
| `ethdiag` | counts the frames received, with and without the filter |
| `httpd` | serves a web page with live counts until a key is pressed |
| `ntptest` | sets the clock by NTP (DHCP's server, else pool.ntp.org) and shows UTC |
| `tcptest` | serves bodies of any size over the streaming TCP stack (`tcp_stack.ml`) for two minutes |

`eio/` has ZINC's Eio backend (`eio_zinc.ml`): Eio's fibres on the core's
effects, `Eio.Net` over the board's TCP stack, clocks from the core's time.
`eio/hello_cohttp.ml` is a cohttp-eio web server on it, hosted
(`tools/zinc-pi.sh run _build/default/eio/hello_cohttp.bc`) or standalone
from the SD card (`tools/zinc-pi.sh sd-write ...`).
`examples/README.md` has the two ways to use them: a program built on a
PC, or `#load` from the board's own toplevel (`tools/eio-lib.sh`).
`eio/hello_client.ml` is cohttp-eio's client: names looked up by DNS
(`board/dns.ml`), connections opened by the TCP stack.
Files are `Eio.Fs` through the standard library's channels: the host's
when hosted, the SD card's FAT32 standalone (`eio/fs_test.ml`). The server
lists and serves `www/`, and takes PUT and DELETE there (no authentication:
for a network you trust).

The library's C stubs (`tools/zinc_io.c`, with only the id and scratch
registers) let these programs link anywhere; the reference runtime has the
same two primitives, so test programs using them run in lockstep too.

## Building

Hardcaml v0.17 with OCaml 5.5.2. The scripts use
[day10](https://github.com/mtelvers/day10) to provide the opam dependencies.
Tests:

```
day10 exec --with-test . -- dune build @runtest
```

Bitstreams (Verilog from Hardcaml, then Vivado; the board is programmed from
the Raspberry Pi attached to it with openFPGALoader):

```
fpga/build.sh zinc_ddr          # or board, blinky, ddr_test
fpga/openxc7.sh board           # the open-source flow (Yosys + nextpnr)
```

openXC7 builds the block RAM designs; its DDR2 design doesn't work yet, so
`zinc_ddr` needs Vivado.

## Running

The host tool runs on the Pi, next to the board's serial port:

```
tools/zinc-pi.sh build                     # build zinc on the Pi
tools/zinc-pi.sh run prog.byte             # load and run a bytecode executable
```

The OCaml toplevel (`toplevel/`: OCaml's, built by `ocamlmktop` with a
`Zinc` module), given a copy of the standard library's `.cmi` files on the
Pi:

```
day10 exec . -- dune build toplevel
tools/zinc-pi.sh run _build/default/toplevel/ocaml-toplevel.byte
```

### Without a host

Written to the SD card, the toplevel runs on the board alone: SW0 up, then
CPU RESET, and it boots from the card onto the VGA screen and keyboard.

```
tools/zinc-pi.sh sd-write _build/default/toplevel/ocaml-toplevel.byte
```

It greets you with how long it took to boot; `Zinc.help ();;` shows what's
there, and six lessons travel in its image (`#use "lesson1.ml";;`: values
and functions, lists and recursion, effects, files and Marshal, pictures, the board).
OCaml's `Graphics` is built in, on a 320x200 bitmap of 16 colours with the
text console over it: `open Graphics;; open_graph "";; fill_circle 160 100
50;;`. `Board` drives the board's own: its LEDs, switches, buttons, 7-segment
display and a tone on the audio output (`Board.leds 0xFF;;`,
`Board.beep 440 0.5;;`); lesson 6 is about them. A simple
phrase takes about 20 ms. Files are the card's FAT32 partition's (readable
on a PC too), and `Zinc` has an editor and a few shell-like helpers:

```
# Zinc.edit "hello.ml";;      (* Ctrl-S save, Ctrl-Q quit, Ctrl-K cut a line *)
# #use "hello.ml";;
# Zinc.ls ();;  Zinc.cat "hello.ml";;  Zinc.rm "old.ml";;  Zinc.cd "dir";;
```

Ctrl-C interrupts (`Sys.Break`); `#quit` (or anything that stops the
program) boots it again. What would need the host raises `Failure "...:
not available without a host"`; the library functions it's often asked for
(maths, `Random`, files, float arrays, `Digest`...) are the firmware's
(`firmware/`). For testing a board without its keyboard, from the Pi:
`zinc type "..."` types (`\003` is Ctrl-C), `zinc hold 1|0` keeps it
standalone while the host talks to it, `zinc status` shows why the last
standalone run stopped.

The device programs, after `day10 exec . -- dune build board`:

```
tools/zinc-pi.sh run _build/default/board/httpd.bc
```

The scripts assume my setup: the ssh port and user for the Pi, the board's
serial device and the Vivado install path are set at the top of each script.

## Conformance

`conformance/run.sh` runs single-file tests from OCaml 5.5.2's test suite on
the board and compares them with the 32-bit reference runtime;
`conformance/results.md` has the results.
