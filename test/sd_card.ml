(* A model of an SD card in SPI mode, for simulations: a high-capacity
   card whose blocks come from [disk] (missing blocks read as zeros). It
   answers CMD0, CMD8, CMD55 + ACMD41 (ready on the third try), CMD58 and
   CMD17 and CMD24 (a block written: the data token, 512 bytes and a CRC
   after the response, then "accepted" and a busy byte), and anything else
   with "illegal command".

   Call [step] each cycle with the pins as the host drives them; it returns
   the card's data out. Bits go in on the clock's rising edge and the next
   comes out on the falling edge, most significant first. *)

open! Base

type t =
  { disk : (int, string) Hashtbl.t
  ; mutable previous_sck : bool
  ; mutable in_byte : int
  ; mutable in_bits : int
  ; mutable out_byte : int
  ; mutable out_bit : int (* 7 to 0: the bit on the pin *)
  ; queue : int Queue.t (* bytes to send after [out_byte] *)
  ; command : int Queue.t
  ; mutable acmd41_tries : int
  ; mutable app : bool
  ; mutable reads : int
  ; mutable writing : int option (* CMD24's block: waiting for its data *)
  ; data : int Queue.t
  ; mutable writes : int
  }

let create disk =
  { disk
  ; previous_sck = false
  ; in_byte = 0
  ; in_bits = 0
  ; out_byte = 0xFF
  ; out_bit = 7
  ; queue = Queue.create ()
  ; command = Queue.create ()
  ; acmd41_tries = 0
  ; app = false
  ; reads = 0
  ; writing = None
  ; data = Queue.create ()
  ; writes = 0
  }
;;

let respond t bytes = List.iter bytes ~f:(Queue.enqueue t.queue)

let execute t =
  let b = Queue.to_array t.command in
  Queue.clear t.command;
  let cmd = b.(0) land 0x3F in
  let arg = (b.(1) lsl 24) lor (b.(2) lsl 16) lor (b.(3) lsl 8) lor b.(4) in
  let app = t.app in
  t.app <- false;
  (* One byte's wait (NCR), then the response. *)
  respond t [ 0xFF ];
  match cmd, app with
  | 0, _ -> respond t [ 0x01 ]
  | 8, _ -> respond t [ 0x01; 0x00; 0x00; 0x01; 0xAA ]
  | 55, _ ->
    t.app <- true;
    respond t [ 0x01 ]
  | 41, true ->
    t.acmd41_tries <- t.acmd41_tries + 1;
    respond t [ (if t.acmd41_tries >= 3 then 0x00 else 0x01) ]
  | 58, _ -> respond t [ 0x00; 0xC0; 0xFF; 0x80; 0x00 ]
  | 17, _ ->
    t.reads <- t.reads + 1;
    let data = Option.value (Hashtbl.find t.disk arg) ~default:"" in
    let data = data ^ String.make (512 - String.length data) '\000' in
    respond t ([ 0x00; 0xFF; 0xFF; 0xFE ] @ List.map (String.to_list data) ~f:Char.to_int @ [ 0x12; 0x34 ])
  | 24, _ ->
    t.writing <- Some arg;
    respond t [ 0x00 ]
  | _ -> respond t [ 0x05 ]
;;

(* A byte while a CMD24 waits for its data: the token, then 512 bytes and
   two of CRC. *)
let write_byte t block byte =
  if Queue.is_empty t.data && byte <> 0xFE
  then ()
  else (
    Queue.enqueue t.data byte;
    if Queue.length t.data = 1 + 512 + 2
    then (
      let b = Queue.to_array t.data in
      Queue.clear t.data;
      Hashtbl.set t.disk ~key:block ~data:(String.init 512 ~f:(fun i -> Char.of_int_exn b.(i + 1)));
      t.writes <- t.writes + 1;
      t.writing <- None;
      respond t [ 0x05; 0x00; 0xFF ]))
;;

let step t ~sck ~mosi ~cs_n =
  if cs_n
  then (
    (* Deselected: forget any partial byte. *)
    t.in_bits <- 0;
    t.previous_sck <- sck;
    true)
  else (
    if sck && not t.previous_sck
    then (
      t.in_byte <- ((t.in_byte lsl 1) lor Bool.to_int mosi) land 0xFF;
      t.in_bits <- t.in_bits + 1;
      if t.in_bits = 8
      then (
        t.in_bits <- 0;
        let byte = t.in_byte in
        match t.writing with
        | Some block -> write_byte t block byte
        | None ->
        if Queue.is_empty t.command && byte land 0xC0 = 0x40
        then Queue.enqueue t.command byte
        else if not (Queue.is_empty t.command)
        then (
          Queue.enqueue t.command byte;
          if Queue.length t.command = 6 then execute t)));
    if (not sck) && t.previous_sck
    then
      if t.out_bit = 0
      then (
        t.out_byte <- Option.value (Queue.dequeue t.queue) ~default:0xFF;
        t.out_bit <- 7)
      else t.out_bit <- t.out_bit - 1;
    t.previous_sck <- sck;
    (t.out_byte lsr t.out_bit) land 1 = 1)
;;

(* A disk with an MBR whose partition [partition] (1-4) has [kind] and
   starts at [first]; [blocks] are the other blocks' contents. *)
let disk ?(partition = 2) ?(kind = 0xDA) ?(first = 100) blocks =
  let mbr = Bytes.make 512 '\000' in
  let e = 446 + (16 * (partition - 1)) in
  Bytes.set mbr (e + 4) (Char.of_int_exn kind);
  for n = 0 to 3 do
    Bytes.set mbr (e + 8 + n) (Char.of_int_exn ((first lsr (8 * n)) land 0xFF))
  done;
  (* Something else in partition 1, as on a real card. *)
  if partition <> 1 then Bytes.set mbr (446 + 4) '\x0c';
  Bytes.set mbr 510 '\x55';
  Bytes.set mbr 511 '\xaa';
  let d = Hashtbl.create (module Int) in
  Hashtbl.set d ~key:0 ~data:(Bytes.to_string mbr);
  List.iter blocks ~f:(fun (k, s) -> Hashtbl.set d ~key:k ~data:s);
  d
;;

(* [image] (a header block and the stream's blocks) as blocks from
   [first]. *)
let image_blocks ~first image =
  List.init (String.length image / 512) ~f:(fun n ->
    first + n, String.sub image ~pos:(512 * n) ~len:512)
;;
