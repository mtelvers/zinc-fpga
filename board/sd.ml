(* An SD card in SPI mode, a 512-byte block at a time, through the board's
   byte-at-a-time controller (src/sd_spi.ml).

   Start-up (the SD Physical Layer Simplified Specification, SPI mode):
   more than 74 clocks with the card deselected, CMD0 to enter SPI mode,
   CMD8 to check the voltage (and that it's a version 2 card), ACMD41 until
   the card has initialised (asking for high capacity), and CMD58 to learn
   whether it is: SDHC and SDXC cards address blocks, older cards bytes. *)

exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt
let block_size = 512

let transfer byte =
  Io.write Io.sd_data byte;
  let rec wait () =
    let v = Io.read Io.sd_data in
    if v = 0 then wait () else v land 0xFF
  in
  wait ()
;;

let select ~fast = Io.write Io.sd_control (if fast then 3 else 1)

let deselect ~fast =
  Io.write Io.sd_control (if fast then 2 else 0);
  (* A byte of clocks with the card deselected lets it release its data line. *)
  ignore (transfer 0xFF)
;;

let fast = ref false
let high_capacity = ref false

(* Card detect: the slot's switch. *)
let present () = Io.read Io.sd_control land 1 = 0

(* Send a command and return its first response byte (R1): bit 7 clear,
   bit 0 "idle", the others errors. Only CMD0 and CMD8 need a real CRC. The
   argument is four bytes, most significant first: ZINC's ints have 31 bits,
   and arguments can need 32. *)
let command_bytes cmd (a3, a2, a1, a0) =
  ignore (transfer 0xFF);
  let crc =
    match cmd with
    | 0 -> 0x95
    | 8 -> 0x87
    | _ -> 0x01
  in
  List.iter
    (fun b -> ignore (transfer b))
    [ 0x40 lor cmd; a3; a2; a1; a0; crc ];
  let rec response n =
    let r = transfer 0xFF in
    if r land 0x80 = 0 || n = 0 then r else response (n - 1)
  in
  response 8
;;

let bytes_of n = (n lsr 24) land 0xFF, (n lsr 16) land 0xFF, (n lsr 8) land 0xFF, n land 0xFF
let command cmd arg = command_bytes cmd (bytes_of arg)

let read_bytes n = List.init n (fun _ -> transfer 0xFF)

(* Bring the card up; true if it's high capacity. *)
let init () =
  fast := false;
  high_capacity := false;
  Io.write Io.sd_control 0;
  for _ = 1 to 10 do
    ignore (transfer 0xFF)
  done;
  select ~fast:false;
  let r = command 0 0 in
  if r <> 0x01
  then (
    deselect ~fast:false;
    error "CMD0: %#x (no card?)" r);
  let r = command 8 0x1AA in
  let v2 =
    if r land 0x04 <> 0
    then false
    else (
      let echo = read_bytes 4 in
      if List.nth echo 2 land 0xF <> 1 || List.nth echo 3 <> 0xAA
      then (
        deselect ~fast:false;
        error "CMD8: the card doesn't take 3.3 V");
      true)
  in
  let rec wait_ready tries =
    if tries = 0
    then (
      deselect ~fast:false;
      error "ACMD41: the card didn't become ready");
    ignore (command 55 0);
    (* HCS, bit 30: we can address blocks. *)
    let r = command_bytes 41 (if v2 then 0x40, 0, 0, 0 else 0, 0, 0, 0) in
    if r <> 0 then wait_ready (tries - 1)
  in
  wait_ready 100_000;
  if v2
  then (
    let r = command 58 0 in
    let ocr = read_bytes 4 in
    if r = 0 then high_capacity := List.hd ocr land 0x40 <> 0);
  if not !high_capacity then ignore (command 16 block_size);
  deselect ~fast:false;
  fast := true;
  !high_capacity
;;

(* The argument for [block]: its number, or for an older card its byte
   address, which can need 32 bits. *)
let address block =
  if !high_capacity
  then bytes_of block
  else (block lsr 15) land 0xFF, (block lsr 7) land 0xFF, (block lsl 1) land 0xFE, 0
;;

(* Read a block into [buf] at [off]. *)
let read_block ?(off = 0) block buf =
  select ~fast:!fast;
  let r = command_bytes 17 (address block) in
  if r <> 0
  then (
    deselect ~fast:!fast;
    error "CMD17 for block %d: %#x" block r);
  let rec token n =
    let t = transfer 0xFF in
    if t = 0xFE
    then ()
    else if t <> 0xFF || n = 0
    then (
      deselect ~fast:!fast;
      error "block %d: data token %#x" block t)
    else token (n - 1)
  in
  token 100_000;
  for n = 0 to block_size - 1 do
    Bytes.unsafe_set buf (off + n) (Char.unsafe_chr (transfer 0xFF))
  done;
  ignore (transfer 0xFF);
  ignore (transfer 0xFF);
  deselect ~fast:!fast
;;

(* The card's capacity in blocks, from its CSD register (CMD9): version 2
   (SDHC/SDXC) gives C_SIZE, the number of 512 KB units less one. *)
let blocks () =
  select ~fast:!fast;
  let r = command 9 0 in
  if r <> 0
  then (
    deselect ~fast:!fast;
    error "CMD9: %#x" r);
  let rec token n =
    let t = transfer 0xFF in
    if t = 0xFE then () else if n = 0 then error "CSD: no data" else token (n - 1)
  in
  token 100_000;
  let csd = Array.of_list (read_bytes 18) in
  deselect ~fast:!fast;
  if csd.(0) lsr 6 <> 1 then error "CSD version %d: not an SDHC/SDXC card" ((csd.(0) lsr 6) + 1);
  let c_size = ((csd.(7) land 0x3F) lsl 16) lor (csd.(8) lsl 8) lor csd.(9) in
  (c_size + 1) * 1024
;;

(* Write [buf] at [off] to a block. *)
let write_block ?(off = 0) block buf =
  select ~fast:!fast;
  let r = command_bytes 24 (address block) in
  if r <> 0
  then (
    deselect ~fast:!fast;
    error "CMD24 for block %d: %#x" block r);
  ignore (transfer 0xFF);
  ignore (transfer 0xFE);
  for n = 0 to block_size - 1 do
    ignore (transfer (Char.code (Bytes.unsafe_get buf (off + n))))
  done;
  ignore (transfer 0xFF);
  ignore (transfer 0xFF);
  let response = transfer 0xFF land 0x1F in
  let rec busy () = if transfer 0xFF = 0 then busy () in
  busy ();
  deselect ~fast:!fast;
  if response <> 0x05 then error "block %d: write refused (%#x)" block response
;;
