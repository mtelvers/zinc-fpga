#!/bin/bash
# Conformance: run programs from OCaml 5.5.2's own test suite on the board
# and compare them with the 32-bit reference runtime.
#
#   conformance/run.sh [PATTERN]    e.g. conformance/run.sh 'basic/*'
#
# 1. Select tests: single-file programs with a bare "(* TEST *)" header, from
#    directories about the language and the standard library (not the type
#    checker, tools, native code, or unix/str/threads/dynlink/bigarray/C).
# 2. Compile each with ocamlc 5.5.2 (in the day10 container) and run it on
#    tools/i686/ocamlrun to record the expected stdout and exit status.
# 3. Run each on the board with zinc on the Pi (tools/zinc-pi.sh build first).
# 4. conformance/report.py classifies the results into conformance/results.md.

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
root=$(dirname "$here")
suite=${SUITE:-$HOME/opt/src/ocaml-5.5.2-i686/testsuite/tests}
work=$here/work
pi="ssh -p 50022 mtelvers@localhost"
pattern=${1:-'*/*'}
# The board's UART: the Digilent USB device's second interface (override
# with ZINC_SERIAL_DEVICE).
serial=${ZINC_SERIAL_DEVICE:-$($pi 'ls /dev/serial/by-id/usb-Digilent_Digilent_USB_Device_*-if01-port0 | head -1' < /dev/null)}
time_limit=${TIME_LIMIT:-600}

skip='^(typing-.*|tool-.*|lib-unix|lib-str|lib-threads|lib-systhreads|lib-dynlink.*|c-api|cxx-api|ephe-c-api|lib-bigarray.*|prim-bigstring|native-debugger|parallel|lib-domain|memory-model|statmemprof|lib-runtime-events|tsan|afl-.*|asmcomp|asmgen|arch-power|frame-pointers|flambda|compiler-libs|ast-invariants|parsetree|parsing|parse-errors|generated-parse-errors|printing-types|reproducibility|self-contained-toplevel|shapes|shape-index|typedtree|output-complete-obj|embedded|manual-intf-c|callback|gc-roots|runtime-C-exceptions|compaction|link-test|load_path|messages|lib-sync|atomic-locs|lf_skiplist|locale|fma)$'

rm -rf "$work" && mkdir -p "$work/src"
cd "$suite"
for f in $pattern.ml; do
  dir=${f%%/*}
  [[ $dir =~ $skip ]] && continue
  head -c 12 "$f" | grep -q '^(\* TEST \*)' || continue
  cp "$f" "$work/src/${dir}__$(basename "$f")"
done
echo "== $(ls "$work/src" | wc -l) tests selected"

echo "== Compiling"
(cd "$root" && day10 exec . -- sh -c '
  cd conformance/work/src
  for f in *.ml; do
    n=${f%.ml}
    if ocamlc -w -a "$f" -o "$n.byte" > "$n.compile" 2>&1; then :; else echo failed >> "$n.compile"; fi
  done') > /dev/null 2>&1

echo "== Reference runs (32-bit ocamlrun)"
for b in "$work"/src/*.byte; do
  n=${b%.byte}
  (cd "$work/src" && timeout 120 "$root/tools/i686/ocamlrun" "$b" > "$n.expected" 2> "$n.expected_err" < /dev/null; echo $? > "$n.expected_status") || true
done

echo "== Board runs (zinc on the Pi)"
tar -C "$work/src" -cf - $(cd "$work/src" && ls *.byte) | $pi "rm -rf conformance && mkdir conformance && tar -C conformance -xf -"
$pi "tty=\$(basename \$(readlink -f $serial));
     echo 1 | sudo -n tee /sys/bus/usb-serial/devices/\$tty/latency_timer >/dev/null;
     cd conformance;
     for b in *.byte; do
       n=\${b%.byte};
       ZINC_SERIAL='socat - $serial,b2000000,raw,echo=0' timeout $time_limit ~/zinc-host/_build/default/bin/zinc.exe run \$b > \$n.actual 2> \$n.actual_err < /dev/null;
       echo \$? > \$n.actual_status;
       pkill -x socat 2>/dev/null; sleep 0.3;
       echo \"\$n \$(cat \$n.actual_status)\";
     done" | tee "$work/progress.log"
$pi "cd conformance && tar -cf - *.actual *.actual_err *.actual_status" | tar -C "$work/src" -xf -

python3 "$here/report.py" "$work/src" > "$here/results.md"
head -30 "$here/results.md"
