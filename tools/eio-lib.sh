#!/bin/bash
# A directory for the board's toplevel to #load Eio, cohttp-eio and ZINC's
# Eio backend from (copy it to the SD card, or use it hosted):
#
#   tools/eio-lib.sh DIR
#   # (toplevel)  #directory "DIR";;  #use "zinc_eio.ml";;  #mod_use "web.ml";;
#
# The libraries' .cma files in dependency order, without their debugging
# events (tools/strip_cma.ml: about a sixth of the size, so much less to
# read from the card), their .cmi files, the load script zinc_eio.ml, and
# examples/web.ml (Web.get, Web.serve).
set -euo pipefail
out=${1:?usage: $0 DIR}
root=$(cd "$(dirname "$0")/.." && pwd)
mkdir -p "$out"
out=$(cd "$out" && pwd)
cd "$root"
# Staged inside the repository (day10's container sees only that), then moved.
stage=.eio-lib-stage
rm -rf "$stage" && mkdir "$stage"
day10 exec . -- dune build board/zinc_board.cma eio/eio_zinc.cma tools/strip_cma.exe > /dev/null
day10 exec . -- bash -c '
set -euo pipefail
out=$1
{ ocamlfind query -r -predicates byte -format "%d/%a" cohttp-eio mtime optint fmt \
    | grep "\.cma$" | awk "!seen[\$0]++"
  echo _build/default/board/zinc_board.cma
  echo _build/default/eio/eio_zinc.cma; } > "$out/.cmas"
echo "(* Eio, cohttp-eio and ZINC'"'"'s Eio backend, for the board toplevel: #directory this directory, then #use \"zinc_eio.ml\";; (tools/eio-lib.sh) *)" > "$out/zinc_eio.ml"
while read -r f; do
  _build/default/tools/strip_cma.exe "$f" "$out/$(basename "$f")"
  cp -n "$(dirname "$f")"/*.cmi "$out/" 2>/dev/null || true
  echo "#load \"$(basename "$f")\";;" >> "$out/zinc_eio.ml"
done < "$out/.cmas"
rm "$out/.cmas"
cp _build/default/board/.zinc_board.objs/byte/*.cmi _build/default/eio/.eio_zinc.objs/byte/*.cmi "$out/"
' _ "$stage"
cp examples/web.ml "$stage/"
cp "$stage"/* "$out/" && rm -rf "$stage"
echo "$out: $(ls "$out" | wc -l) files, $(du -sh "$out" | cut -f1)"
