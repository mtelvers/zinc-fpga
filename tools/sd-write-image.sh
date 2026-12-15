#!/bin/bash
# Write a ZINC boot image (made by `zinc image PROG.byte IMAGE`) to the
# 0xDA partition of a card prepared by tools/sd-format.sh. Run on a Linux
# machine with the card in a reader; needs sudo.
#
#   tools/sd-write-image.sh /dev/sdX IMAGE
#

set -euo pipefail

dev=${1:?usage: $0 /dev/sdX IMAGE}
image=${2:?usage: $0 /dev/sdX IMAGE}
[ -b "$dev" ] || { echo "$dev: not a block device" >&2; exit 1; }
[ "$(head -c 4 "$image")" = ZINC ] || { echo "$image: not a ZINC image" >&2; exit 1; }
part=""
for p in $(lsblk -ln -o NAME "$dev" | tail -n +2); do
  if [ "$(lsblk -dn -o PARTTYPE "/dev/$p")" = 0xda ]; then part=/dev/$p; break; fi
done
[ -n "$part" ] || { echo "$dev: no partition of type 0xDA (see tools/sd-format.sh)" >&2; exit 1; }
size=$(stat -c %s "$image")
room=$(lsblk -bdn -o SIZE "$part")
[ "$size" -le "$room" ] || { echo "$image: $size bytes, more than $part's $room" >&2; exit 1; }
sudo dd if="$image" of="$part" bs=1M conv=fsync status=none
echo "wrote $image ($size bytes) to $part"
