#!/bin/bash
# Run the zinc host tool on the Raspberry Pi the board is plugged into, so
# that host calls go straight to the serial port instead of over ssh.
#
#   tools/zinc-pi.sh build                  copy the host sources to the Pi
#                                           (~/zinc-host) and build zinc there
#   tools/zinc-pi.sh run PROG.byte [ARG]...  run a program: copy it over and
#                                           run zinc there (ARGs as for zinc run)
#   tools/zinc-pi.sh ddrtest [WORDS]        DDR2 bring-up and memory test (needs
#                                           the ddr_test bitstream)
#   tools/zinc-pi.sh sd-write PROG.byte     make PROG.byte's boot image and write
#                                           it to the SD card in the board
#                                           (board/sdwrite.ml), for zinc run --sd
#
# The Pi needs the opam switch "zinc" (dune, base, stdio, ppx_jane) and socat.

set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
root=$(dirname "$here")
pi="ssh -p 50022 mtelvers@localhost"
pi_scp="scp -q -P 50022"
remote=zinc-host
# The standard library's .cmi files on the Pi (the compiler's version's):
# images carry OCAMLLIB's. The toplevel can't type anything without them
# ("Unbound module Stdlib"), so for it there's a default; other programs
# don't need them (OCAMLLIB still adds them if set).
stdlib_for() {
  case $(basename "$1") in
    ocaml-toplevel*) echo "${OCAMLLIB:-/home/mtelvers/zinc-stdlib}" ;;
    *) echo "${OCAMLLIB:-}" ;;
  esac
}
# The board's UART: the Digilent USB device's second interface (override
# with ZINC_SERIAL_DEVICE).
serial=${ZINC_SERIAL_DEVICE:-$($pi 'ls /dev/serial/by-id/usb-Digilent_Digilent_USB_Device_*-if01-port0 | head -1' < /dev/null)}

case "${1:-}" in
  build)
    # A standalone dune project with just what zinc needs: no Hardcaml. The
    # firmware is built here (the Pi has no ocamlc of the right version) and
    # copied over; zinc links it into images (ZINC_FIRMWARE, set by run).
    (cd "$root" && day10 exec . -- dune build firmware/firmware.byte toplevel/ocaml-toplevel.byte) > /dev/null
    tar -C "$root" -cf - isa host bin/zinc.ml bin/ddrtest.ml bin/serial.ml \
      | $pi "rm -rf $remote && mkdir -p $remote && tar -C $remote -xf -"
    $pi_scp "$root/_build/default/firmware/firmware.byte" "mtelvers@localhost:$remote/firmware.byte"
    # The board toplevel's own module (toplevel/): its .cmi goes in images.
    $pi_scp "$root/_build/default/toplevel/zinc.cmi" "mtelvers@localhost:$remote/zinc.cmi"
    $pi_scp "$root/_build/default/toplevel/graphics.cmi" "$root/_build/default/toplevel/zinc_keys.cmi" "$root/_build/default/toplevel/board.cmi" "mtelvers@localhost:$remote/"
    # The toplevel's lessons (#use "lesson1.ml"): in images beside the
    # standard library, where #use finds them.
    $pi "mkdir -p $remote/lessons" < /dev/null
    $pi_scp "$root"/toplevel/lessons/*.ml "mtelvers@localhost:$remote/lessons/"
    $pi "cd $remote && cat > dune-project <<'EOF'
(lang dune 3.11)
EOF
cat > bin/dune <<'EOF'
(executables
 (names zinc ddrtest)
 (libraries zinc_isa zinc_host unix base stdio)
 (preprocess
  (pps ppx_jane)))
EOF
opam exec --switch=zinc -- dune build --root . bin/zinc.exe bin/ddrtest.exe 2>&1 && ls -la _build/default/bin/zinc.exe"
    ;;
  run)
    shift
    byte=${1:?usage: $0 run PROG.byte [ARG]...}
    shift
    # Programs are kept on the Pi by content, so an unchanged one (the 28 MB
    # toplevel, say) isn't copied again; zinc keeps its image beside it.
    hash=$(sha256sum "$byte" | cut -c1-16)
    name=zinc-cache/$hash-$(basename "$byte")
    if ! $pi "mkdir -p zinc-cache && find zinc-cache -mtime +7 -delete && test -f $name" < /dev/null; then
      $pi_scp "$byte" "mtelvers@localhost:$name.part"
      $pi "mv $name.part $name" < /dev/null
    fi
    # The FTDI driver's default 16 ms latency timer delays every small read.
    $pi "tty=\$(basename \$(readlink -f $serial));
         echo 1 | sudo -n tee /sys/bus/usb-serial/devices/\$tty/latency_timer >/dev/null;
         ZINC_DEBUG=${ZINC_DEBUG:-} ZINC_PATH_MAP=${ZINC_PATH_MAP:-} OCAMLLIB=$(stdlib_for "$byte") ZINC_DEBUG_REIFY=${ZINC_DEBUG_REIFY:-} ZINC_PROFILE=${ZINC_PROFILE:-} ZINC_IMAGE=${ZINC_IMAGE:-} ZINC_INTERRUPT_AFTER=${ZINC_INTERRUPT_AFTER:-} ZINC_INTERRUPT_REPEAT=${ZINC_INTERRUPT_REPEAT:-} ZINC_FIRMWARE=\${ZINC_FIRMWARE-\$HOME/$remote/firmware.byte} ZINC_EXTRA_CMI=\"\$HOME/$remote/zinc.cmi \$HOME/$remote/graphics.cmi \$HOME/$remote/zinc_keys.cmi \$HOME/$remote/board.cmi \$(echo \$HOME/$remote/lessons/*.ml)\" ZINC_SERIAL='socat - $serial,b2000000,raw,echo=0' $remote/_build/default/bin/zinc.exe run $name $*;
         status=\$?; touch -c $name $name.image-*; exit \$status"
    ;;
  ddrtest)
    shift
    $pi "tty=\$(basename \$(readlink -f $serial));
         echo 1 | sudo -n tee /sys/bus/usb-serial/devices/\$tty/latency_timer >/dev/null;
         ZINC_SERIAL='socat - $serial,b2000000,raw,echo=0' $remote/_build/default/bin/ddrtest.exe $*"
    ;;
  sd-write)
    byte=${2:?usage: $0 sd-write PROG.byte}
    name=/tmp/zinc-$$-$(basename "$byte")
    $pi_scp "$byte" "mtelvers@localhost:$name"
    # The image holds the program's environment (getenv answers from it):
    # pass on the variables a run would.
    lib=$(stdlib_for "$byte")
    $pi "${lib:+OCAMLLIB=$lib} ZINC_FIRMWARE=\$HOME/$remote/firmware.byte ZINC_EXTRA_CMI=\"\$HOME/$remote/zinc.cmi \$HOME/$remote/graphics.cmi \$HOME/$remote/zinc_keys.cmi \$HOME/$remote/board.cmi \$(echo \$HOME/$remote/lessons/*.ml)\" $remote/_build/default/bin/zinc.exe image $name $name.img && rm -f $name" < /dev/null
    ZINC_IMAGE=$name.img "$0" run "$root/_build/default/board/sdwrite.bc"
    $pi "rm -f $name.img" < /dev/null
    ;;
  *)
    sed -n '2,17p' "$0"
    exit 2
    ;;
esac
