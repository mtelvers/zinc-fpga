(* The SD card: bring it up, read its first block and show the partition
   table, and time reading some blocks. Reports to the host. *)

open Zinc_board

let le32 b o =
  Char.code (Bytes.get b o)
  lor (Char.code (Bytes.get b (o + 1)) lsl 8)
  lor (Char.code (Bytes.get b (o + 2)) lsl 16)
  lor (Char.code (Bytes.get b (o + 3)) lsl 24)
;;

let () =
  Printf.printf "card detect says %s\n%!" (if Sd.present () then "present" else "absent");
  match Sd.init () with
  | exception Sd.Error e -> Printf.printf "init failed: %s\n" e
  | hc ->
    Printf.printf "initialised: %s\n%!" (if hc then "SDHC/SDXC" else "standard capacity");
    let total = Sd.blocks () in
    Printf.printf "capacity: %d blocks (%d MB)\n%!" total (total / 2048);
    let b = Bytes.create Sd.block_size in
    Sd.read_block 0 b;
    Printf.printf
      "block 0 signature: %02x %02x\n"
      (Char.code (Bytes.get b 510))
      (Char.code (Bytes.get b 511));
    for p = 0 to 3 do
      let e = 446 + (16 * p) in
      let kind = Char.code (Bytes.get b (e + 4)) in
      if kind <> 0
      then
        Printf.printf
          "partition %d: type %#04x, first block %d, %d blocks\n"
          (p + 1)
          kind
          (le32 b (e + 8))
          (le32 b (e + 12))
    done;
    let n = 64 in
    let t0 = Sys.time () in
    for i = 0 to n - 1 do
      Sd.read_block i b
    done;
    let t = Sys.time () -. t0 in
    Printf.printf "%d blocks in %.2f s: %.0f KB/s\n" n t (float (n * 512) /. t /. 1024.)
;;
