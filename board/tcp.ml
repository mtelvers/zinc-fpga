(* A small TCP server (RFC 9293), enough for short request and response
   exchanges such as HTTP with "Connection: close": passive opens only,
   data taken in order (anything else is dropped, and the peer sends it
   again), a response sent in [mss]-byte segments and then a FIN, and
   unacknowledged segments sent again after a second. The peer's window
   isn't checked: responses are expected to be small.

   Sequence numbers have 32 bits, more than ZINC's ints: they're Int64s
   (whose arithmetic the core does), and everything else counts from each
   side's initial number. *)

let mss = 1400

type connection =
  { peer : string
  ; peer_mac : string
  ; peer_port : int
  ; port : int
  ; peer_isn : int64
  ; isn : int64
  ; request : Buffer.t
  ; mutable received : int (* bytes of data taken *)
  ; mutable peer_fin : bool
  ; mutable response : string option
  ; mutable acked : int (* of ours: 1 for the SYN, then the data, then 1 for the FIN *)
  ; mutable sent_at : int (* frame count when last sent *)
  }

let connections : connection list ref = ref []
let served = ref 0

let mask32 = 0xFFFF_FFFFL
let get32 b o = Int64.(logor (shift_left (of_int (Net.get16 b o)) 16) (of_int (Net.get16 b (o + 2))))

let set32 b o v =
  Net.set16 b o (Int64.to_int (Int64.shift_right_logical v 16) land 0xFFFF);
  Net.set16 b (o + 2) (Int64.to_int v land 0xFFFF)
;;

(* [a - b] mod 2^32, as an int: offsets are small. *)
let diff a b = Int64.to_int (Int64.logand (Int64.sub a b) mask32)
let plus a n = Int64.logand (Int64.add a (Int64.of_int n)) mask32

let fin = 1
let syn = 2
let rst = 4
let psh = 8
let ack = 16

(* Send a segment of [c]: ours from offset [at] (1 is the first data byte),
   with [data] (already at 54 in Net.tx) of [length] bytes. *)
let segment ?(data_length = 0) c ~at ~flags =
  Net.ethernet ~dst:c.peer_mac ~ethertype:Net.ethertype_ipv4;
  let t = 34 in
  Net.set16 Net.tx t c.port;
  Net.set16 Net.tx (t + 2) c.peer_port;
  set32 Net.tx (t + 4) (plus c.isn at);
  set32 Net.tx (t + 8) (plus c.peer_isn (1 + c.received + if c.peer_fin then 1 else 0));
  Net.set8 Net.tx (t + 12) (5 lsl 4);
  Net.set8 Net.tx (t + 13) flags;
  Net.set16 Net.tx (t + 14) 4096;
  Net.set16 Net.tx (t + 16) 0;
  Net.set16 Net.tx (t + 18) 0;
  let length = 20 + data_length in
  Net.ipv4 ~src:!Net.ip ~dst:c.peer ~protocol:6 ~payload:length;
  let pseudo = Net.get16 Net.tx 26 + Net.get16 Net.tx 28 + Net.get16 Net.tx 30 + Net.get16 Net.tx 32 + 6 + length in
  Net.set16 Net.tx (t + 16) (Net.checksum ~sum:pseudo Net.tx t length);
  Net.send (34 + length)
;;

(* Send everything of ours from [acked]: the rest of the response, then
   the FIN. *)
let send_from c =
  match c.response with
  | None -> ()
  | Some r ->
    let total = String.length r in
    let rec go at =
      if at <= total
      then (
        let n = min mss (total - at + 1) in
        Net.put Net.tx 54 (String.sub r (at - 1) n);
        let last = at + n > total in
        segment c ~at ~flags:(ack lor psh lor if last then fin else 0) ~data_length:n;
        if not last then go (at + n))
      else if at = total + 1
      then segment c ~at ~flags:(ack lor fin)
    in
    go (max 1 c.acked);
    c.sent_at <- Io.frames ()
;;

let complete request =
  let n = String.length request in
  let rec find i = i + 3 < n && (String.sub request i 4 = "\r\n\r\n" || find (i + 1)) in
  find 0
;;

(* Handle a segment (Net.Tcp's) for [port]: [respond] makes a response from
   a whole request. *)
let handle ~port ~respond ~src ~src_mac ~offset ~length =
  let b = Net.rx in
  let dst_port = Net.get16 b (offset + 2) in
  if dst_port = port
  then (
    let src_port = Net.get16 b offset in
    let seq = get32 b (offset + 4)
    and ack_number = get32 b (offset + 8) in
    let header = (Net.get8 b (offset + 12) lsr 4) * 4 in
    let flags = Net.get8 b (offset + 13) in
    let data = offset + header
    and data_length = length - header in
    let mine c = String.equal c.peer src && c.peer_port = src_port in
    if flags land syn <> 0 && flags land ack = 0
    then (
      (* A new connection (or the same again): SYN-ACK. *)
      connections := List.filter (fun c -> not (mine c)) !connections;
      let c =
        { peer = src
        ; peer_mac = src_mac
        ; peer_port = src_port
        ; port
        ; peer_isn = seq
        ; isn = Int64.of_int (Random.bits ())
        ; request = Buffer.create 256
        ; received = 0
        ; peer_fin = false
        ; response = None
        ; acked = 0
        ; sent_at = Io.frames ()
        }
      in
      connections := c :: !connections;
      segment c ~at:0 ~flags:(syn lor ack))
    else
      match List.find_opt mine !connections with
      | None -> ()
      | Some c when flags land rst <> 0 ->
        connections := List.filter (fun c' -> c' != c) !connections
      | Some c ->
        if flags land ack <> 0 then c.acked <- max c.acked (diff ack_number c.isn);
        let offset_in = diff seq c.peer_isn - 1 in
        let fresh = offset_in = c.received && not c.peer_fin in
        if fresh && data_length > 0
        then (
          Buffer.add_string c.request (Bytes.sub_string b data data_length);
          c.received <- c.received + data_length);
        if fresh && flags land fin <> 0 then c.peer_fin <- true;
        if data_length > 0 || flags land fin <> 0 then segment c ~at:(max 1 c.acked) ~flags:ack;
        if c.response = None && complete (Buffer.contents c.request)
        then (
          c.response <- Some (respond (Buffer.contents c.request));
          incr served;
          send_from c);
        (* Done when our FIN is acknowledged. *)
        (match c.response with
         | Some r when c.acked >= String.length r + 2 ->
           connections := List.filter (fun c' -> c' != c) !connections
         | _ -> ()))
;;

(* Send again what hasn't been acknowledged after a second; give up on a
   connection after 30. *)
let tick () =
  let now = Io.frames () in
  List.iter
    (fun c ->
      if now - c.sent_at > 30 * Io.frames_per_second
      then connections := List.filter (fun c' -> c' != c) !connections
      else if c.response <> None && now - c.sent_at > Io.frames_per_second
      then send_from c)
    !connections
;;
