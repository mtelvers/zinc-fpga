(* TCP (RFC 9293) for streams, non-blocking, for an event loop (the Eio
   backend, eio/): listening for connections, and on each a byte stream
   each way with flow control, retransmission (go-back-N from the oldest
   unacknowledged byte, after [rto] seconds) and closing either way. Out of
   order segments are kept (up to 16) until the gap is filled. Connections
   both ways: listened for, and opened (once ARP gives the next hop's MAC).
   A connection is given up after [give_up] seconds without a word while
   something of ours waits for an answer; an idle one is kept.

   [poll] takes the frames received (Net, which answers ARP and pings),
   sends what's due and runs the timers; anything that changes a
   connection or a listener wakes its waiters. Sequence numbers have 32
   bits, more than ZINC's ints: they're Int64s; the rest counts from each
   side's initial number.

   The poll also hands UDP datagrams to the handlers for their ports (the
   DNS client, Dns). *)

let mss = 1400
let buffer_size = 65535

(* The window we offer: no more than the MAC's receive slots (8) hold, as
   frames come faster than the core takes them; and the segment size we
   ask for (without it the peer assumes 536). *)
let max_window = 7 * 1460
let our_mss = 1460
let rto = 1.0
let give_up = 60.0
let connect_timeout = 20.0

type state =
  | Syn_sent
  | Syn_received
  | Established
  | Closed

type conn =
  { peer : string
  ; mutable peer_mac : string (* "" until ARP answers *)
  ; peer_port : int
  ; port : int
  ; mutable irs : int64 (* the peer's initial sequence number *)
  ; iss : int64 (* ours *)
  ; mutable state : state
  ; (* Receiving: the bytes in order so far, those not read yet. *)
    rx : Buffer.t
  ; mutable rx_read : int (* of rx, read already *)
  ; mutable received : int
  ; mutable peer_fin : bool
  ; mutable ahead : (int * string * bool) list (* out of order: offset, data, FIN *)
  ; (* Sending: from the oldest unacknowledged byte (offset [una]), what's
       still to be acknowledged or sent. Offsets count data bytes from 0. *)
    tx : Buffer.t
  ; mutable una : int
  ; mutable tx_start : int (* the offset of tx's first byte (<= una) *)
  ; mutable next : int (* offset of the next byte to send *)
  ; mutable fin_wanted : bool
  ; mutable fin_sent : bool
  ; mutable fin_acked : bool
  ; mutable peer_window : int
  ; mutable sent_at : float
  ; mutable heard_at : float
  ; mutable reset : bool
  ; mutable waiters : (unit -> unit) list
  ; opened_at : float
  }

type listener =
  { lport : int
  ; backlog : conn Queue.t
  ; mutable lwaiters : (unit -> unit) list
  ; mutable open_ : bool
  }

let connections : conn list ref = ref []
let listeners : listener list ref = ref []
let now () = Sys.time ()

(* {1 Sequence numbers} *)

let mask32 = 0xFFFF_FFFFL
let get32 b o = Int64.(logor (shift_left (of_int (Net.get16 b o)) 16) (of_int (Net.get16 b (o + 2))))

let set32 b o v =
  Net.set16 b o (Int64.to_int (Int64.shift_right_logical v 16) land 0xFFFF);
  Net.set16 b (o + 2) (Int64.to_int v land 0xFFFF)
;;

(* [a - b] mod 2^32, as an int, and as a signed one (for "before"): both
   small in use (ZINC's ints have 31 bits). *)
let diff a b = Int64.to_int (Int64.logand (Int64.sub a b) mask32)

let sdiff a b =
  let d = Int64.logand (Int64.sub a b) mask32 in
  Int64.to_int (if d >= 0x8000_0000L then Int64.sub d 0x1_0000_0000L else d)
;;

let plus a n = Int64.logand (Int64.add a (Int64.of_int n)) mask32
let fin = 1
let syn = 2
let rst = 4
let psh = 8
let ack = 16

(* {1 Waking} *)

let wake c =
  let ws = c.waiters in
  c.waiters <- [];
  List.iter (fun f -> f ()) ws
;;

let wake_listener l =
  let ws = l.lwaiters in
  l.lwaiters <- [];
  List.iter (fun f -> f ()) ws
;;

let on_change c f = c.waiters <- f :: c.waiters
let on_accept l f = l.lwaiters <- f :: l.lwaiters

(* {1 Sending segments} *)

let tx_end c = c.tx_start + Buffer.length c.tx

let rx_window c = max 0 (min max_window (buffer_size - (Buffer.length c.rx - c.rx_read)))

(* Our sequence number for data offset [at]: after the SYN. *)
let seq_of c at = plus c.iss (1 + at)

(* The next byte we expect: after their SYN, the data and their FIN. *)
let ack_of c = plus c.irs (1 + c.received + if c.peer_fin then 1 else 0)

(* A segment from [seq], with [data_length] bytes already at 54 in Net.tx. *)
let segment ?(data_length = 0) c ~seq ~flags =
  Net.ethernet ~dst:c.peer_mac ~ethertype:Net.ethertype_ipv4;
  let t = 34 in
  Net.set16 Net.tx t c.port;
  Net.set16 Net.tx (t + 2) c.peer_port;
  set32 Net.tx (t + 4) seq;
  set32 Net.tx (t + 8) (if flags land ack <> 0 then ack_of c else 0L);
  (* A SYN carries our MSS (an option: 4 more header bytes; no data). *)
  let header = if flags land syn <> 0 then 24 else 20 in
  Net.set8 Net.tx (t + 12) ((header / 4) lsl 4);
  if header = 24
  then (
    Net.set8 Net.tx (t + 20) 2;
    Net.set8 Net.tx (t + 21) 4;
    Net.set16 Net.tx (t + 22) our_mss);
  Net.set8 Net.tx (t + 13) flags;
  Net.set16 Net.tx (t + 14) (min 0xFFFF (rx_window c));
  Net.set16 Net.tx (t + 16) 0;
  Net.set16 Net.tx (t + 18) 0;
  let length = header + data_length in
  Net.ipv4 ~src:!Net.ip ~dst:c.peer ~protocol:6 ~payload:length;
  let pseudo =
    Net.get16 Net.tx 26 + Net.get16 Net.tx 28 + Net.get16 Net.tx 30 + Net.get16 Net.tx 32 + 6 + length
  in
  Net.set16 Net.tx (t + 16) (Net.checksum ~sum:pseudo Net.tx t length);
  Net.send (34 + length)
;;

let send_ack c = segment c ~seq:(seq_of c c.next) ~flags:ack

(* Send what's due: data from [next] within the peer's window, then our
   FIN once everything is sent. *)
let output c =
  if c.state = Established
  then (
    let buffered = tx_end c in
    let limit = c.una + max 1 c.peer_window in
    let sent = ref false in
    while c.next < buffered && c.next < limit do
      let n = min mss (min (buffered - c.next) (limit - c.next)) in
      Buffer.blit c.tx (c.next - c.tx_start) Net.tx 54 n;
      segment c ~seq:(seq_of c c.next) ~flags:(ack lor psh) ~data_length:n;
      c.next <- c.next + n;
      sent := true
    done;
    if c.fin_wanted && (not c.fin_sent) && c.next = buffered
    then (
      segment c ~seq:(seq_of c c.next) ~flags:(ack lor fin);
      c.fin_sent <- true;
      sent := true);
    if !sent then c.sent_at <- now ())
;;

(* {1 Connections' end} *)

let forget c =
  c.state <- Closed;
  connections := List.filter (fun c' -> c' != c) !connections;
  wake c
;;

let finished c = c.fin_acked && c.peer_fin

let new_conn ~peer ~peer_mac ~peer_port ~port ~irs ~window state =
  { peer
  ; peer_mac
  ; peer_port
  ; port
  ; irs
  ; iss = Int64.of_int (Random.bits ())
  ; state
  ; rx = Buffer.create 1024
  ; rx_read = 0
  ; received = 0
  ; peer_fin = false
  ; ahead = []
  ; tx = Buffer.create 1024
  ; una = 0
  ; tx_start = 0
  ; next = 0
  ; fin_wanted = false
  ; fin_sent = false
  ; fin_acked = false
  ; peer_window = window
  ; sent_at = now ()
  ; heard_at = now ()
  ; reset = false
  ; waiters = []
  ; opened_at = now ()
  }
;;

(* {1 Receiving segments} *)

(* Take data at offset [at] if it reaches the next byte expected (the part
   not had already); and a FIN after it. *)
let accept c at payload fin_flag =
  let len = String.length payload in
  if c.peer_fin || at > c.received || at + len < c.received
  then false
  else (
    let skip = c.received - at in
    if len > skip
    then (
      Buffer.add_substring c.rx payload skip (len - skip);
      c.received <- at + len);
    if fin_flag then c.peer_fin <- true;
    true)
;;

(* Then whatever was waiting ahead and now fits. *)
let rec drain c =
  let progressed = ref false in
  c.ahead
  <- List.filter
       (fun (at, payload, fin_flag) ->
         if accept c at payload fin_flag
         then (
           progressed := true;
           false)
         else at + String.length payload > c.received)
       c.ahead;
  if !progressed then drain c
;;

let segment_received ~src ~src_mac ~offset ~length =
  let b = Net.rx in
  let src_port = Net.get16 b offset
  and dst_port = Net.get16 b (offset + 2) in
  let seq = get32 b (offset + 4)
  and ack_number = get32 b (offset + 8) in
  let header = (Net.get8 b (offset + 12) lsr 4) * 4 in
  let flags = Net.get8 b (offset + 13) in
  let window = Net.get16 b (offset + 14) in
  let data = offset + header
  and data_length = length - header in
  let mine c = c.port = dst_port && c.peer_port = src_port && String.equal c.peer src in
  match List.find_opt mine !connections with
  | None ->
    if flags land syn <> 0 && flags land ack = 0
    then (
      match List.find_opt (fun l -> l.lport = dst_port && l.open_) !listeners with
      | None -> ()
      | Some _ ->
        let c =
          new_conn ~peer:src ~peer_mac:src_mac ~peer_port:src_port ~port:dst_port ~irs:seq ~window
            Syn_received
        in
        connections := c :: !connections;
        segment c ~seq:c.iss ~flags:(syn lor ack))
  | Some c when flags land rst <> 0 ->
    c.reset <- true;
    forget c
  | Some c when flags land syn <> 0 ->
    if c.state = Syn_sent && flags land ack <> 0 && sdiff ack_number c.iss = 1
    then (
      (* Our SYN answered: open. *)
      c.irs <- seq;
      c.state <- Established;
      c.peer_window <- window;
      c.heard_at <- now ();
      send_ack c;
      wake c)
    else if c.state = Syn_received
    then (* Their SYN again (our SYN-ACK lost): again. *)
      segment c ~seq:c.iss ~flags:(syn lor ack)
    else if c.state = Established
    then (* Our ACK of their SYN-ACK lost: again. *)
      send_ack c
  | Some c ->
    c.heard_at <- now ();
    c.peer_window <- window;
    if flags land ack <> 0
    then (
      let acked = sdiff ack_number c.iss in
      (* acked: 1 for our SYN, then the data, then 1 for the FIN *)
      if c.state = Syn_received && acked >= 1
      then (
        c.state <- Established;
        match List.find_opt (fun l -> l.lport = c.port && l.open_) !listeners with
        | Some l ->
          Queue.push c l.backlog;
          wake_listener l
        | None -> forget c);
      let data_acked = min (acked - 1) (tx_end c) in
      if data_acked > c.una
      then (
        c.una <- data_acked;
        if c.next < c.una then c.next <- c.una;
        (* The acknowledged bytes dropped now and then, not on each ACK. *)
        let drop = c.una - c.tx_start in
        if drop > 16384 || drop = Buffer.length c.tx
        then (
          let rest = Buffer.sub c.tx drop (Buffer.length c.tx - drop) in
          Buffer.clear c.tx;
          Buffer.add_string c.tx rest;
          c.tx_start <- c.una);
        wake c);
      if c.fin_sent && acked >= 1 + tx_end c + 1 && c.una = tx_end c
      then (
        c.fin_acked <- true;
        wake c));
    if c.state = Established
    then (
      let at = sdiff seq c.irs - 1 in
      let fin_flag = flags land fin <> 0 in
      if (not c.peer_fin) && (data_length > 0 || fin_flag) && rx_window c >= data_length
      then (
        let payload = if data_length > 0 then Bytes.sub_string b data data_length else "" in
        if accept c at payload fin_flag
        then (
          drain c;
          wake c)
        else if at > c.received
                && List.length c.ahead < 16
                && not (List.exists (fun (a, _, _) -> a = at) c.ahead)
        then c.ahead <- (at, payload, fin_flag) :: c.ahead);
      if data_length > 0 || flags land fin <> 0 then send_ack c;
      output c);
    if finished c then forget c
;;

(* {1 The API} *)

let listen port =
  let l = { lport = port; backlog = Queue.create (); lwaiters = []; open_ = true } in
  listeners := l :: !listeners;
  l
;;

(* Open a connection to [peer] (4 bytes) [port]: Syn_sent, then
   Established, or Closed (reset: refused; else no answer in
   [connect_timeout] seconds). *)
let next_port = ref 0

let connect peer peer_port =
  if !next_port = 0 then next_port := 49152 + Random.int 16000;
  let port = !next_port in
  next_port := if port >= 65000 then 49152 else port + 1;
  let peer_mac = Option.value (Net.mac_of peer) ~default:"" in
  let c = new_conn ~peer ~peer_mac ~peer_port ~port ~irs:0L ~window:mss Syn_sent in
  connections := c :: !connections;
  if peer_mac = "" then Net.arp_request peer else segment c ~seq:c.iss ~flags:syn;
  c
;;

let close_listener l =
  l.open_ <- false;
  listeners := List.filter (fun l' -> l' != l) !listeners;
  wake_listener l
;;

let accept l = if Queue.is_empty l.backlog then None else Some (Queue.pop l.backlog)

type read =
  | Data of int
  | Eof
  | Would_block

(* Up to [len] bytes into [buf] at [off]. *)
let recv c buf off len =
  let available = Buffer.length c.rx - c.rx_read in
  if available > 0
  then (
    let n = min len available in
    Buffer.blit c.rx c.rx_read buf off n;
    c.rx_read <- c.rx_read + n;
    if c.rx_read > 16384
    then (
      (* Compact, and tell the peer of the room. *)
      let rest = Buffer.sub c.rx c.rx_read (Buffer.length c.rx - c.rx_read) in
      Buffer.clear c.rx;
      Buffer.add_string c.rx rest;
      c.rx_read <- 0;
      if c.state = Established then send_ack c);
    Data n)
  else if c.peer_fin || c.state = Closed
  then Eof
  else Would_block
;;

(* How much of [s] (from [off], [len] bytes) is taken: as much as the
   buffer has room for. *)
let send c s off len =
  if c.state = Closed || c.fin_wanted
  then raise (Sys_error "TCP: connection closed")
  else (
    let n = min len (buffer_size - (tx_end c - c.una)) in
    Buffer.add_substring c.tx s off n;
    output c;
    n)
;;

(* No more to send: a FIN after the data. *)
let shutdown_send c =
  if not c.fin_wanted
  then (
    c.fin_wanted <- true;
    output c)
;;

(* Done with it: the FIN after the data; it goes once the peer's FIN has
   come and ours is acknowledged (or after [give_up] seconds of silence). *)
let close c = shutdown_send c

(* {1 The loop's work} *)

(* UDP handlers, by local port: given the source, its port, and the
   payload's place in Net.rx. *)
let udp_handlers : (int * (src:string -> src_port:int -> offset:int -> length:int -> unit)) list ref =
  ref []
;;

(* Whether something of ours waits for an answer. *)
let outstanding c =
  match c.state with
  | Syn_sent | Syn_received -> true
  | Established -> c.next > c.una || (c.fin_sent && not c.fin_acked)
  | Closed -> false
;;

let poll () =
  let rec frames k =
    if k > 0
    then (
      match Net.receive () with
      | None -> ()
      | Some n ->
        (match Net.handle n with
         | Net.Tcp { src; src_mac; offset; length } -> segment_received ~src ~src_mac ~offset ~length
         | Net.Udp { src; src_port; dst_port; offset; length } ->
           (match List.assoc_opt dst_port !udp_handlers with
            | Some f -> f ~src ~src_port ~offset ~length
            | None -> ())
         | _ -> ());
        frames (k - 1))
  in
  frames 32;
  let t = now () in
  List.iter
    (fun c ->
      if c.state = Syn_sent && c.peer_mac = ""
      then (
        (* ARP may have answered: the SYN now. *)
        match Net.mac_of c.peer with
        | Some m ->
          c.peer_mac <- m;
          segment c ~seq:c.iss ~flags:syn;
          c.sent_at <- t
        | None -> ());
      if c.state = Syn_sent && t -. c.opened_at > connect_timeout
      then forget c
      else if t -. c.heard_at > give_up && (outstanding c || c.fin_acked)
      then (
        c.reset <- not c.fin_acked;
        forget c)
      else if t -. c.sent_at > rto
      then (
        match c.state with
        | Syn_sent ->
          (match Net.mac_of c.peer with
           | Some m when c.peer_mac = "" -> c.peer_mac <- m
           | _ -> ());
          if c.peer_mac = "" then Net.arp_request c.peer else segment c ~seq:c.iss ~flags:syn;
          c.sent_at <- t
        | Syn_received ->
          segment c ~seq:c.iss ~flags:(syn lor ack);
          c.sent_at <- t
        | Established ->
          (* go back to the oldest unacknowledged byte *)
          if c.next > c.una || (c.fin_sent && not c.fin_acked)
          then (
            c.next <- c.una;
            c.fin_sent <- false;
            output c)
        | Closed -> ()))
    !connections
;;
