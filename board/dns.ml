(* A DNS client (RFC 1035), non-blocking, for the event loop: A records
   from the server DHCP gave, over UDP through Tcp_stack's poll. [query]
   sends; the answer (or its absence) arrives in the query, whose waiters
   are woken. The caller asks again after a timeout. *)

type answer =
  | Pending
  | Addresses of string list (* 4-byte IPv4 addresses; [] when none *)

type query =
  { id : int
  ; name : string
  ; port : int
  ; mutable answer : answer
  ; mutable waiters : (unit -> unit) list
  }

let queries : query list ref = ref []
let on_answer q f = q.waiters <- f :: q.waiters

(* A name in [b] at [o] (labels or a pointer): where it ends. *)
let rec skip_name b o =
  let n = Net.get8 b o in
  if n = 0 then o + 1 else if n land 0xC0 = 0xC0 then o + 2 else skip_name b (o + 1 + n)
;;

let received q ~offset ~length =
  let b = Net.rx in
  let ancount = Net.get16 b (offset + 6) in
  let rcode = Net.get8 b (offset + 3) land 0xF in
  let rec answers k o acc =
    if k = 0 || o >= offset + length
    then List.rev acc
    else (
      let o = skip_name b o in
      let typ = Net.get16 b o
      and rdlength = Net.get16 b (o + 8) in
      let rdata = o + 10 in
      let acc = if typ = 1 && rdlength = 4 then Net.sub b rdata 4 :: acc else acc in
      answers (k - 1) (rdata + rdlength) acc)
  in
  let addresses =
    if rcode <> 0
    then []
    else (
      let o = skip_name b (offset + 12) + 4 in
      try answers ancount o [] with _ -> [])
  in
  q.answer <- Addresses addresses;
  Tcp_stack.udp_handlers := List.filter (fun (p, _) -> p <> q.port) !Tcp_stack.udp_handlers;
  queries := List.filter (fun q' -> q' != q) !queries;
  let ws = q.waiters in
  q.waiters <- [];
  List.iter (fun f -> f ()) ws
;;

(* Send a question for [name]'s A records; the same query again resends it. *)
let send q =
  let p = 42 in
  Net.set16 Net.tx p q.id;
  Net.set16 Net.tx (p + 2) 0x0100 (* recursion desired *);
  Net.set16 Net.tx (p + 4) 1;
  Net.set16 Net.tx (p + 6) 0;
  Net.set16 Net.tx (p + 8) 0;
  Net.set16 Net.tx (p + 10) 0;
  let o =
    List.fold_left
      (fun o label ->
        let n = String.length label in
        Net.set8 Net.tx o n;
        Net.put Net.tx (o + 1) label;
        o + 1 + n)
      (p + 12)
      (String.split_on_char '.' q.name |> List.filter (fun l -> l <> ""))
  in
  Net.set8 Net.tx o 0;
  Net.set16 Net.tx (o + 1) 1 (* A *);
  Net.set16 Net.tx (o + 3) 1 (* IN *);
  let length = o + 5 - p in
  let server = !Net.dns_server in
  match Net.mac_of server with
  | None -> Net.arp_request server
  | Some m ->
    Net.ethernet ~dst:m ~ethertype:Net.ethertype_ipv4;
    Net.udp ~src:!Net.ip ~dst:server ~src_port:q.port ~dst_port:53 ~payload:length
;;

let next_port = ref 0

let query name =
  if !next_port = 0 then next_port := 40000 + Random.int 8000;
  let port = !next_port in
  next_port := if port >= 48999 then 40000 else port + 1;
  let q = { id = Random.bits () land 0xFFFF; name; port; answer = Pending; waiters = [] } in
  queries := q :: !queries;
  Tcp_stack.udp_handlers
  := ( port
     , fun ~src:_ ~src_port ~offset ~length ->
         if src_port = 53 && length >= 12 && Net.get16 Net.rx offset = q.id && q.answer = Pending
         then received q ~offset ~length )
     :: !Tcp_stack.udp_handlers;
  send q;
  q
;;

(* Stop waiting for [q]: its port freed. *)
let cancel q =
  Tcp_stack.udp_handlers := List.filter (fun (p, _) -> p <> q.port) !Tcp_stack.udp_handlers;
  queries := List.filter (fun q' -> q' != q) !queries
;;
