#!/bin/bash
# Hardcaml -> Verilog -> Vivado bitstream -> board (via the Raspberry Pi).
#
#   fpga/build.sh DESIGN            generate, build and program
#   fpga/build.sh DESIGN --no-load  generate and build only
#
# DESIGN is blinky or board; constraints come from fpga/DESIGN.xdc.
#
# Bitstreams are loaded into the FPGA's configuration SRAM, which is lost at
# power-off. The factory demo in QSPI flash is left untouched.

set -eu

here=$(cd "$(dirname "$0")" && pwd)
design=${1:?usage: $0 DESIGN [--no-load]}
shift
root=$(dirname "$here")
out=$here/build/$design
pi_ssh="ssh -p 50022 mtelvers@localhost"
pi_scp="scp -P 50022"

: "${VIVADO_SETTINGS:=$HOME/Xilinx/2026.1/Vivado/settings64.sh}"

echo "== Generating Verilog"
(cd "$root" && day10 exec . -- dune exec --no-print-directory -- bin/generate.exe "$design") \
  > "$here/top.v"

echo "== Vivado"
# shellcheck disable=SC1090
. "$VIVADO_SETTINGS"
mkdir -p "$out"
(cd "$out" && vivado -mode batch -nojournal -log vivado.log \
  -source "$here/build.tcl" -tclargs "$here/top.v" "$here/$design.xdc" "$out")

if [ "${1:-}" = "--no-load" ]; then
  exit 0
fi

echo "== Programming the board"
$pi_scp "$out/top.bit" mtelvers@localhost:/tmp/top.bit
$pi_ssh openFPGALoader -b nexys_a7_100 /tmp/top.bit
