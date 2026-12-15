#!/bin/bash
# Prepare a microSD card for ZINC (run on a Linux machine with the card in
# a reader; needs sudo, sfdisk and mkfs.vfat). EVERYTHING ON THE CARD IS
# LOST.
#
#   tools/sd-format.sh /dev/sdX
#
# Layout (an MBR partition table):
#   1  FAT32, 1 GiB, label ZINC: ordinary files (e.g. the toplevel's .cmi
#      files), read by board/fat.ml
#   2  type 0xDA ("non-FS data"), 256 MiB: the boot image, raw, as written
#      by tools/sd-write-image.sh (or by ZINC itself); the board's loader
#      finds it from the partition table
# Both start on 4 MiB boundaries, as cards prefer.

set -euo pipefail

dev=${1:?usage: $0 /dev/sdX}
[ -b "$dev" ] || { echo "$dev: not a block device" >&2; exit 1; }
name=$(basename "$dev")
if [ "$(lsblk -dn -o TYPE "$dev")" != disk ]; then
  echo "$dev: not a whole disk" >&2; exit 1
fi
if lsblk -n -o MOUNTPOINTS "$dev" | grep -q .; then
  echo "$dev: something on it is mounted; refusing" >&2; exit 1
fi
root=$(findmnt -n -o SOURCE /)
if [ "$(lsblk -n -o PKNAME "$root" 2>/dev/null)" = "$name" ]; then
  echo "$dev: holds the running system; refusing" >&2; exit 1
fi
lsblk -o NAME,SIZE,TYPE,TRAN,MODEL "$dev"
if [ "${ZINC_FORMAT_YES:-}" != 1 ]; then
  read -r -p "Erase $dev and format it for ZINC? Type yes: " answer
  [ "$answer" = yes ] || exit 1
fi

sudo wipefs -a -q "$dev"
sudo sfdisk -q "$dev" <<SFDISK
label: dos
start=8192, size=2097152, type=c
start=2105344, size=524288, type=da
SFDISK
sudo partprobe "$dev" 2>/dev/null || true
sleep 1
part1=$(lsblk -ln -o NAME "$dev" | sed -n 2p)
sudo mkfs.vfat -F 32 -n ZINC "/dev/$part1" > /dev/null
lsblk -o NAME,SIZE,TYPE,FSTYPE,LABEL "$dev"
sudo sfdisk -l "$dev" | tail -3
