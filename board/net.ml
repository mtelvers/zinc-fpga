(* Ethernet, ARP, IPv4, ICMP echo and a DHCP client, enough to be on a
   network and answer ping. Frames go through the board's MAC
   (src/ethernet.ml).

   IPv4 addresses are 4-byte strings: ZINC's ints have 31 bits. Numbers in
   packets are read and written a byte at a time (the standard library's
   16- and 32-bit accessors would each be a host call). *)

(* A locally administered address: 02:00:5a:1c:00:01. *)
let mac = "\x02\x00\x5a\x1c\x00\x01"
let broadcast_mac = "\xff\xff\xff\xff\xff\xff"
let ip = ref "\000\000\000\000"
let netmask = ref "\000\000\000\000"
let router = ref "\000\000\000\000"
let dns_server = ref "\000\000\000\000"
let ntp_server = ref "\000\000\000\000" (* DHCP's, if it gave one *)

let string_of_ip a =
  Printf.sprintf "%d.%d.%d.%d" (Char.code a.[0]) (Char.code a.[1]) (Char.code a.[2]) (Char.code a.[3])
;;

let string_of_mac m =
  String.concat ":" (List.init 6 (fun i -> Printf.sprintf "%02x" (Char.code m.[i])))
;;

(* Counts, for reports. *)
let arp_replies = ref 0
let pings = ref 0

(* Bytes. *)
let get8 b o = Char.code (Bytes.unsafe_get b o)
let set8 b o v = Bytes.unsafe_set b o (Char.unsafe_chr (v land 0xFF))
let get16 b o = (get8 b o lsl 8) lor get8 b (o + 1)

let set16 b o v =
  set8 b o (v lsr 8);
  set8 b (o + 1) v
;;

let sub b o n = Bytes.sub_string b o n
let put b o s = Bytes.blit_string s 0 b o (String.length s)

(* The Internet checksum of [n] bytes from [o], starting from [sum]. *)
let checksum ?(sum = 0) b o n =
  let rec go s i =
    if i + 1 < n
    then go (s + get16 b (o + i)) (i + 2)
    else if i < n
    then s + (get8 b (o + i) lsl 8)
    else s
  in
  let s = go sum 0 in
  let rec fold s = if s > 0xFFFF then fold ((s land 0xFFFF) + (s lsr 16)) else s in
  lnot (fold s) land 0xFFFF
;;

(* Have the MAC keep only frames to [mac] and to broadcast. *)
let filter () =
  let part k = (Char.code mac.[k] lsl 8) lor Char.code mac.[k + 1] in
  Io.write Io.eth_mac0 (part 0);
  Io.write Io.eth_mac1 (part 2);
  Io.write Io.eth_mac2 (part 4);
  Io.write Io.eth_filter 1
;;

(* Frames. *)
let rx = Bytes.create 2048
let tx = Bytes.create 2048

(* The next frame received, into [rx]: its length. *)
let receive () =
  match Io.read Io.eth_rx with
  | 0 -> None
  | v ->
    let n = min (v land 0xFFFF) (Bytes.length rx) in
    Io.read_bytes Io.eth_rx_data rx 0 n;
    Io.write Io.eth_rx 0;
    Some n
;;

let send n =
  while Io.read Io.eth_tx <> 0 do
    ()
  done;
  Io.write_bytes Io.eth_tx_data tx 0 n;
  Io.write Io.eth_tx n
;;

(* An Ethernet header in [tx]. *)
let ethernet ~dst ~ethertype =
  put tx 0 dst;
  put tx 6 mac;
  set16 tx 12 ethertype
;;

let ethertype_ipv4 = 0x0800
let ethertype_arp = 0x0806

(* An IPv4 header in [tx] at 14, for [payload] bytes after it. *)
let ipv4 ~src ~dst ~protocol ~payload =
  set8 tx 14 0x45;
  set8 tx 15 0;
  set16 tx 16 (20 + payload);
  set16 tx 18 0;
  set16 tx 20 0x4000 (* don't fragment *);
  set8 tx 22 64;
  set8 tx 23 protocol;
  set16 tx 24 0;
  put tx 26 src;
  put tx 30 dst;
  set16 tx 24 (checksum tx 14 20)
;;

(* UDP in [tx] after the IPv4 header, its payload already at 42. *)
let udp ~src ~dst ~src_port ~dst_port ~payload =
  ipv4 ~src ~dst ~protocol:17 ~payload:(8 + payload);
  set16 tx 34 src_port;
  set16 tx 36 dst_port;
  set16 tx 38 (8 + payload);
  set16 tx 40 0;
  (* The checksum covers a pseudo-header: addresses, protocol, length. *)
  let pseudo =
    get16 tx 26 + get16 tx 28 + get16 tx 30 + get16 tx 32 + 17 + 8 + payload
  in
  let c = checksum ~sum:pseudo tx 34 (8 + payload) in
  set16 tx 40 (if c = 0 then 0xFFFF else c);
  send (42 + payload)
;;

(* {1 ARP: addresses' MACs} *)

let arp_cache : (string * string) list ref = ref []

let learn address m =
  arp_cache := (address, m) :: List.filter (fun (a, _) -> not (String.equal a address)) !arp_cache
;;

(* Where a packet for [address] goes first: itself on our subnet, else the
   router. *)
let next_hop address =
  let on_link =
    let rec go i =
      i = 4
      || (Char.code address.[i] land Char.code !netmask.[i] = Char.code !ip.[i] land Char.code !netmask.[i]
          && go (i + 1))
    in
    go 0
  in
  if on_link then address else !router
;;

(* The MAC for [address] if known (through [next_hop]). *)
let mac_of address = List.assoc_opt (next_hop address) !arp_cache

(* Ask who has [address]'s next hop. *)
let arp_request address =
  ethernet ~dst:broadcast_mac ~ethertype:ethertype_arp;
  set16 tx 14 1;
  set16 tx 16 ethertype_ipv4;
  set8 tx 18 6;
  set8 tx 19 4;
  set16 tx 20 1;
  put tx 22 mac;
  put tx 28 !ip;
  put tx 32 "\000\000\000\000\000\000";
  put tx 38 (next_hop address);
  send 42
;;

(* Answer what needs answering in the frame in [rx]: ARP requests for our
   address, and pings. Return the frame's kind for the caller. *)
type frame =
  | Arp
  | Ping
  | Tcp of
      { src : string
      ; src_mac : string
      ; offset : int (* the TCP header's, in [rx] *)
      ; length : int (* header and data *)
      }
  | Udp of
      { src : string
      ; src_port : int
      ; dst_port : int
      ; offset : int (* the payload's, in [rx] *)
      ; length : int
      }
  | Other

let handle n =
  let for_us = String.equal (sub rx 0 6) mac || String.equal (sub rx 0 6) broadcast_mac in
  if n < 14 || not for_us
  then Other
  else (
    let ethertype = get16 rx 12 in
    if ethertype = ethertype_arp && n >= 42 && get16 rx 20 = 2
    then (
      (* A reply: remembered. *)
      learn (sub rx 28 4) (sub rx 22 6);
      Arp)
    else if ethertype = ethertype_arp
       && n >= 42
       && get16 rx 20 = 1
       && String.equal (sub rx 38 4) !ip
       && !ip <> "\000\000\000\000"
    then (
      learn (sub rx 28 4) (sub rx 22 6);
      (* An ARP request for our address: reply. *)
      let sender_mac = sub rx 22 6
      and sender_ip = sub rx 28 4 in
      ethernet ~dst:sender_mac ~ethertype:ethertype_arp;
      set16 tx 14 1;
      set16 tx 16 ethertype_ipv4;
      set8 tx 18 6;
      set8 tx 19 4;
      set16 tx 20 2;
      put tx 22 mac;
      put tx 28 !ip;
      put tx 32 sender_mac;
      put tx 38 sender_ip;
      send 42;
      incr arp_replies;
      Arp)
    else if ethertype = ethertype_ipv4 && n >= 34 && get8 rx 14 = 0x45
    then (
      let total = get16 rx 16 in
      let protocol = get8 rx 23 in
      let src = sub rx 26 4
      and dst = sub rx 30 4 in
      let to_us = String.equal dst !ip || String.equal dst "\255\255\255\255" in
      if protocol = 1 && String.equal dst !ip && total <= n - 14 && get8 rx 34 = 8
      then (
        (* An echo request: the same back as a reply. *)
        let icmp = total - 20 in
        ethernet ~dst:(sub rx 6 6) ~ethertype:ethertype_ipv4;
        Bytes.blit rx 34 tx 34 icmp;
        set8 tx 34 0;
        set16 tx 36 0;
        set16 tx 36 (checksum tx 34 icmp);
        ipv4 ~src:!ip ~dst:src ~protocol:1 ~payload:icmp;
        send (34 + icmp);
        incr pings;
        Ping)
      else if protocol = 6 && String.equal dst !ip && total <= n - 14 && total >= 40
      then Tcp { src; src_mac = sub rx 6 6; offset = 34; length = total - 20 }
      else if protocol = 17 && to_us && total <= n - 14 && total >= 28
      then
        Udp
          { src
          ; src_port = get16 rx 34
          ; dst_port = get16 rx 36
          ; offset = 42
          ; length = get16 rx 38 - 8
          }
      else Other)
    else Other)
;;

(* DHCP (RFC 2131): DISCOVER, OFFER, REQUEST, ACK. *)
exception No_address

let dhcp_message ~xid ~kind ~options =
  let p = 42 in
  Bytes.fill tx p 240 '\000';
  set8 tx p 1 (* BOOTREQUEST *);
  set8 tx (p + 1) 1;
  set8 tx (p + 2) 6;
  put tx (p + 4) xid;
  set16 tx (p + 10) 0x8000 (* reply by broadcast: we have no address yet *);
  put tx (p + 28) mac;
  put tx (p + 236) "\099\130\083\099" (* the magic cookie *);
  let o = ref (p + 240) in
  let option code value =
    set8 tx !o code;
    set8 tx (!o + 1) (String.length value);
    put tx (!o + 2) value;
    o := !o + 2 + String.length value
  in
  option 53 (String.make 1 (Char.chr kind));
  option 55 "\001\003\006\042" (* netmask, router, DNS, NTP *);
  List.iter (fun (c, v) -> option c v) options;
  set8 tx !o 255;
  let payload = !o + 1 - p in
  ethernet ~dst:broadcast_mac ~ethertype:ethertype_ipv4;
  udp
    ~src:"\000\000\000\000"
    ~dst:"\255\255\255\255"
    ~src_port:68
    ~dst_port:67
    ~payload
;;

(* The DHCP options in the reply at [offset] in [rx]. *)
let dhcp_options offset length =
  let rec go o acc =
    if o >= offset + length
    then acc
    else (
      let code = get8 rx o in
      if code = 255
      then acc
      else if code = 0
      then go (o + 1) acc
      else (
        let len = get8 rx (o + 1) in
        go (o + 2 + len) ((code, sub rx (o + 2) len) :: acc)))
  in
  go (offset + 240) []
;;

(* Wait up to [seconds] for a DHCP reply of [kind] to [xid]: the offered
   address and the options. Other frames are handled meanwhile. *)
let dhcp_wait ~xid ~kind ~seconds =
  let deadline = Io.frames () + (seconds * Io.frames_per_second) in
  let rec go () =
    if Io.frames () > deadline
    then None
    else (
      match receive () with
      | None -> go ()
      | Some n ->
        (match handle n with
         | Udp { src_port = 67; dst_port = 68; offset; length; _ }
           when length >= 240 && String.equal (sub rx (offset + 4) 4) xid ->
           let options = dhcp_options offset length in
           if List.assoc_opt 53 options = Some (String.make 1 (Char.chr kind))
           then Some (sub rx (offset + 16) 4, options)
           else go ()
         | _ -> go ()))
  in
  go ()
;;

let dhcp ?(tries = 4) () =
  let rec attempt k =
    if k = 0 then raise No_address;
    let xid = String.init 4 (fun _ -> Char.chr (Random.int 256)) in
    dhcp_message ~xid ~kind:1 ~options:[];
    match dhcp_wait ~xid ~kind:2 ~seconds:3 with
    | None -> attempt (k - 1)
    | Some (offered, options) ->
      let server = Option.value (List.assoc_opt 54 options) ~default:"" in
      dhcp_message ~xid ~kind:3 ~options:[ 50, offered; 54, server ];
      (match dhcp_wait ~xid ~kind:5 ~seconds:3 with
       | None -> attempt (k - 1)
       | Some (address, options) ->
         ip := address;
         Option.iter (fun m -> netmask := m) (List.assoc_opt 1 options);
         Option.iter (fun r -> router := String.sub r 0 4) (List.assoc_opt 3 options);
         Option.iter (fun d -> dns_server := String.sub d 0 4) (List.assoc_opt 6 options);
         Option.iter (fun t -> ntp_server := String.sub t 0 4) (List.assoc_opt 42 options))
  in
  Random.self_init ();
  filter ();
  attempt tries
;;
