# ZINC on FPGA

A CPU whose instruction set is OCaml bytecode, written in
[Hardcaml](https://github.com/janestreet/hardcaml) for the Digilent Nexys
A7-100T. It runs the unmodified OCaml 5.5.2 toplevel, with code and heap in
the board's DDR2.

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

openXC7 builds the block RAM designs, but DDR2 reads only work with Vivado's
bitstream.

## Running

The host tool runs on the Pi, next to the board's serial port:

```
tools/zinc-pi.sh build                     # build zinc on the Pi
tools/zinc-pi.sh run prog.byte             # load and run a bytecode executable
```

The OCaml toplevel, given a copy of the standard library's `.cmi` files on
the Pi:

```
OCAMLLIB=/path/to/stdlib tools/zinc-pi.sh run _build/ocaml-toplevel.byte
```

The scripts assume my setup: the ssh port and user for the Pi, the board's
serial device and the Vivado install path are set at the top of each script.

## Conformance

`conformance/run.sh` runs single-file tests from OCaml 5.5.2's test suite on
the board and compares them with the 32-bit reference runtime;
`conformance/results.md` has the results.
