#!/bin/bash
# The core on its own, synthesised out of context: its LUTs, flip-flops and
# the post-synthesis estimate of its worst slack at 50 MHz. A few minutes,
# against a full build's twenty-five: for judging changes to the core.
#
#   tools/measure-core.sh [PART]      PART: core (default), fpu, fmt_float, powi,
#                                     or core-without PREFIX,PREFIX... (the
#                                     core with those states emptied)

set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(dirname "$here")
part=${1:-core}
spec=("$@"); [ ${#spec[@]} -eq 0 ] && spec=(core)
top=$part; [ "$part" = core-without ] && top=core
vivado=${VIVADO:-$HOME/Xilinx/2026.1/Vivado/bin/vivado}
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT

(cd "$root" && day10 exec . -- dune exec --no-print-directory -- bin/generate.exe part "${spec[@]}") > "$out/$part.v" 2>/dev/null
cat > "$out/synth.tcl" <<TCL
read_verilog $out/$part.v
synth_design -top $top -part xc7a100tcsg324-1 -mode out_of_context
create_clock -period 20.000 [get_ports clock]
report_utilization -file $out/util.rpt
report_timing_summary -file $out/timing.rpt
TCL
(cd "$out" && "$vivado" -mode batch -nojournal -log "$out/vivado.log" -source "$out/synth.tcl" > /dev/null 2>&1)
luts=$(awk -F'|' '/^\| Slice LUTs/ {gsub(/ /,"",$3); print $3; exit}' "$out/util.rpt")
ffs=$(awk -F'|' '/^\| Slice Registers/ {gsub(/ /,"",$3); print $3; exit}' "$out/util.rpt")
wns=$(awk '/Design Timing Summary/{f=1} f && /^ *-?[0-9]+\.[0-9]+/ {print $1; exit}' "$out/timing.rpt")
echo "${spec[*]}: $luts LUTs, $ffs flip-flops, estimated WNS $wns ns"
