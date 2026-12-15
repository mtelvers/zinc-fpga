(* Write a boot image to the SD card's 0xDA partition (see
   tools/sd-format.sh and Zinc_fpga.Sd_boot) with the card in the board:
   the image is read from the host, as a file named by ZINC_IMAGE, and each
   block is read back and compared after it's written.

     ZINC_IMAGE=prog.img zinc run sdwrite.bc

   (tools/zinc-pi.sh sd-write PROG.byte makes the image and does this.) *)

open Zinc_board

let le32 b o =
  Char.code (Bytes.get b o)
  lor (Char.code (Bytes.get b (o + 1)) lsl 8)
  lor (Char.code (Bytes.get b (o + 2)) lsl 16)
  lor ((Char.code (Bytes.get b (o + 3)) land 0x3F) lsl 24)
;;

let fail fmt = Printf.ksprintf (fun s -> prerr_endline ("sdwrite: " ^ s); exit 1) fmt

let () =
  let path =
    match Sys.getenv_opt "ZINC_IMAGE" with
    | Some p -> p
    | None -> fail "set ZINC_IMAGE to the image's file"
  in
  ignore (Sd.init ());
  let block = Bytes.create Sd.block_size in
  Sd.read_block 0 block;
  if Bytes.get block 510 <> '\x55' || Bytes.get block 511 <> '\xaa' then fail "no partition table";
  let partition =
    List.find_map
      (fun n ->
        let e = 446 + (16 * n) in
        if Char.code (Bytes.get block (e + 4)) = 0xDA
        then Some (le32 block (e + 8), le32 block (e + 12))
        else None)
      [ 0; 1; 2; 3 ]
  in
  let first, size =
    match partition with
    | Some p -> p
    | None -> fail "no partition of type 0xDA (see tools/sd-format.sh)"
  in
  let ic = open_in_bin path in
  let length = in_channel_length ic in
  if length mod Sd.block_size <> 0 then fail "%s: not whole blocks" path;
  if length / Sd.block_size > size then fail "%s: bigger than the partition" path;
  let chunk = Bytes.create (64 * Sd.block_size) in
  let check = Bytes.create Sd.block_size in
  let start = Io.frames () in
  let rec go at =
    if at < length
    then (
      let n = min (Bytes.length chunk) (length - at) in
      really_input ic chunk 0 n;
      if at = 0 && Bytes.sub_string chunk 0 4 <> "ZINC" then fail "%s: not a ZINC image" path;
      for k = 0 to (n / Sd.block_size) - 1 do
        let b = first + ((at / Sd.block_size) + k) in
        Sd.write_block ~off:(k * Sd.block_size) b chunk;
        Sd.read_block b check;
        (* As strings: the core compares those; Bytes' (<>) would be a C
           primitive it doesn't have. *)
        if not
             (String.equal
                (Bytes.sub_string chunk (k * Sd.block_size) Sd.block_size)
                (Bytes.unsafe_to_string check))
        then fail "block %d didn't read back as written" b
      done;
      Printf.printf "\r%d of %d KB%!" ((at + n) / 1024) (length / 1024);
      go (at + n))
  in
  go 0;
  close_in ic;
  let seconds = (Io.frames () - start) / Io.frames_per_second in
  Printf.printf
    "\nwrote %s (%d blocks) to blocks %d-%d, checked, in %d s\n"
    path
    (length / Sd.block_size)
    first
    (first + (length / Sd.block_size) - 1)
    seconds
;;
