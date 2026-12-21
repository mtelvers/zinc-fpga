(* The SD card in SPI mode, a 512-byte block at a time, through the board's
   byte-at-a-time controller (Io_map's sd_control and sd_data): as
   board/sd.ml, for the firmware (no Printf; errors are Sys_error). *)

external io_read : int -> int = "zinc_io_read"
external io_write : int -> int -> unit = "zinc_io_write"

let sd_control = 0x0300
let sd_data = 0x0301
let block_size = 512
let fail message = raise (Sys_error ("SD card: " ^ message))

let transfer byte =
  io_write sd_data byte;
  let rec wait () =
    let v = io_read sd_data in
    if v = 0 then wait () else v land 0xFF
  in
  wait ()
;;

let fast = ref false
let high_capacity = ref false
let ready = ref false
let select () = io_write sd_control (if !fast then 3 else 1)

let deselect () =
  io_write sd_control (if !fast then 2 else 0);
  ignore (transfer 0xFF)
;;

let present () = io_read sd_control land 1 = 0

(* A command's first response byte (R1). Arguments are four bytes, most
   significant first (they can need 32 bits). *)
let command_bytes cmd a3 a2 a1 a0 =
  ignore (transfer 0xFF);
  let crc =
    match cmd with
    | 0 -> 0x95
    | 8 -> 0x87
    | _ -> 0x01
  in
  List.iter (fun b -> ignore (transfer b)) [ 0x40 lor cmd; a3; a2; a1; a0; crc ];
  let rec response n =
    let r = transfer 0xFF in
    if r land 0x80 = 0 || n = 0 then r else response (n - 1)
  in
  response 8
;;

let command cmd n =
  command_bytes cmd ((n lsr 24) land 0xFF) ((n lsr 16) land 0xFF) ((n lsr 8) land 0xFF) (n land 0xFF)
;;

let skip n =
  for _ = 1 to n do
    ignore (transfer 0xFF)
  done
;;

let init () =
  fast := false;
  high_capacity := false;
  if not (present ()) then fail "no card";
  io_write sd_control 0;
  skip 10;
  select ();
  if command 0 0 <> 0x01
  then (
    deselect ();
    fail "no answer");
  let r = command 8 0x1AA in
  let v2 =
    r land 0x04 = 0
    &&
    let _ = transfer 0xFF in
    let _ = transfer 0xFF in
    let a = transfer 0xFF in
    let b = transfer 0xFF in
    a land 0xF = 1 && b = 0xAA
  in
  let rec wait_ready tries =
    if tries = 0
    then (
      deselect ();
      fail "not ready");
    ignore (command 55 0);
    if command_bytes 41 (if v2 then 0x40 else 0) 0 0 0 <> 0 then wait_ready (tries - 1)
  in
  wait_ready 100_000;
  if v2 && command 58 0 = 0
  then (
    let ocr = transfer 0xFF in
    skip 3;
    high_capacity := ocr land 0x40 <> 0);
  if not !high_capacity then ignore (command 16 block_size);
  deselect ();
  fast := true;
  ready := true
;;

let address_command cmd block =
  if !high_capacity
  then command cmd block
  else command_bytes cmd ((block lsr 15) land 0xFF) ((block lsr 7) land 0xFF) ((block lsl 1) land 0xFE) 0
;;

let read_block block buf =
  if not !ready then init ();
  select ();
  if address_command 17 block <> 0
  then (
    deselect ();
    fail "read refused");
  let rec token n =
    let t = transfer 0xFF in
    if t = 0xFE
    then ()
    else if t <> 0xFF || n = 0
    then (
      deselect ();
      fail "no data")
    else token (n - 1)
  in
  token 100_000;
  for n = 0 to block_size - 1 do
    Bytes.unsafe_set buf n (Char.unsafe_chr (transfer 0xFF))
  done;
  skip 2;
  deselect ()
;;

let write_block block buf =
  if not !ready then init ();
  select ();
  if address_command 24 block <> 0
  then (
    deselect ();
    fail "write refused");
  ignore (transfer 0xFF);
  ignore (transfer 0xFE);
  for n = 0 to block_size - 1 do
    ignore (transfer (Char.code (Bytes.unsafe_get buf n)))
  done;
  skip 2;
  let response = transfer 0xFF land 0x1F in
  let rec busy () = if transfer 0xFF = 0 then busy () in
  busy ();
  deselect ();
  if response <> 0x05 then fail "write failed"
;;
