(* The time of day from the network: SNTP (RFC 4330) over UDP, through
   Tcp_stack's poll. The server is DHCP's (option 42) if it gave one, else
   pool.ntp.org (DNS). One exchange gives the offset between the core's
   clock (Sys.time: cycles since it started, from the board's crystal) and
   UTC; [now] is then Sys.time () plus it, in seconds since 1970.

   [sync] waits for it (for programs without Eio); [request] doesn't (the
   Eio backend waits on its [waiters]). Times are floats: NTP's seconds
   since 1900 don't fit ZINC's 31-bit ints. *)

let offset : float option ref = ref None
let synced () = Option.is_some !offset

(* Seconds since 1970, if synced. *)
let now () = Option.map (fun o -> Sys.time () +. o) !offset

let port = 123
let unix_epoch = 2208988800.0 (* 1970 - 1900, in seconds *)
let two32 = 4294967296.0

(* A 64-bit NTP timestamp at [o] in [b]: seconds since 1900. *)
let timestamp b o =
  let u32 o = (float_of_int (Net.get16 b o) *. 65536.0) +. float_of_int (Net.get16 b (o + 2)) in
  u32 o +. (u32 (o + 4) /. two32)
;;

let put_timestamp b o t =
  let secs = Float.of_int (int_of_float (t /. 65536.0)) *. 65536.0 in
  let hi = int_of_float (t /. 65536.0) land 0xFFFF in
  let lo = int_of_float (t -. secs) land 0xFFFF in
  Net.set16 b o hi;
  Net.set16 b (o + 2) lo;
  let frac = (t -. Float.of_int (int_of_float t)) *. 65536.0 in
  Net.set16 b (o + 4) (int_of_float frac land 0xFFFF);
  Net.set16 b (o + 6) 0
;;

type answer =
  | Pending
  | Offset of float
  | Refused (* a kiss of death, or nonsense *)

type request =
  { server : string
  ; local_port : int
  ; sent_at : float (* Sys.time () when sent, also our transmit timestamp *)
  ; mutable answer : answer
  ; mutable waiters : (unit -> unit) list
  }

let on_answer r f = r.waiters <- f :: r.waiters

(* The firmware's clock too, for files' times. *)
external set_firmware_clock : float -> unit = "zinc_set_clock"

let finish r a =
  r.answer <- a;
  (match a with
   | Offset o ->
     offset := Some o;
     set_firmware_clock o
   | Pending | Refused -> ());
  Tcp_stack.udp_handlers := List.filter (fun (p, _) -> p <> r.local_port) !Tcp_stack.udp_handlers;
  let ws = r.waiters in
  r.waiters <- [];
  List.iter (fun f -> f ()) ws
;;

(* The reply in Net.rx at [offset]: the clock offset from the four
   timestamps (ours as sent and received, the server's as received and
   sent), checked against what we sent. *)
let received r ~offset:o ~length =
  let b = Net.rx in
  let t3 = Sys.time () in
  if length >= 48
  then (
    let mode = Net.get8 b o land 7
    and stratum = Net.get8 b (o + 1) in
    let originate = timestamp b (o + 24) in
    if mode <> 4 || stratum = 0 || Float.abs (originate -. r.sent_at) > 1e-3
    then finish r Refused
    else (
      let t1 = timestamp b (o + 32) -. unix_epoch
      and t2 = timestamp b (o + 40) -. unix_epoch
      and t0 = r.sent_at in
      finish r (Offset (((t1 -. t0) +. (t2 -. t3)) /. 2.0))))
;;

let next_port = ref 0

(* Ask [server] (4 bytes): the answer arrives in the request. *)
let request server =
  if !next_port = 0 then next_port := 49000 + Random.int 1000;
  let local_port = !next_port in
  next_port := if local_port >= 49999 then 49000 else local_port + 1;
  let r = { server; local_port; sent_at = Sys.time (); answer = Pending; waiters = [] } in
  Tcp_stack.udp_handlers
  := ( local_port
     , fun ~src ~src_port ~offset ~length ->
         if src_port = port && String.equal src server && r.answer = Pending
         then received r ~offset ~length )
     :: !Tcp_stack.udp_handlers;
  let p = 42 in
  Bytes.fill Net.tx p 48 '\000';
  Net.set8 Net.tx p 0x23 (* version 4, client *);
  (* Our transmit timestamp: the server sends it back as the originate. *)
  put_timestamp Net.tx (p + 40) r.sent_at;
  (match Net.mac_of server with
   | None -> Net.arp_request server
   | Some m ->
     Net.ethernet ~dst:m ~ethertype:Net.ethertype_ipv4;
     Net.udp ~src:!Net.ip ~dst:server ~src_port:local_port ~dst_port:port ~payload:48);
  r
;;

let cancel r =
  Tcp_stack.udp_handlers := List.filter (fun (p, _) -> p <> r.local_port) !Tcp_stack.udp_handlers
;;

(* {1 Waiting, without Eio} *)

(* Poll the network until [f ()] or [seconds] pass. *)
let poll_until ~seconds f =
  let deadline = Sys.time () +. seconds in
  while (not (f ())) && Sys.time () < deadline do
    Tcp_stack.poll ()
  done;
  f ()
;;

let resolve name =
  let rec ask k =
    if k = 0
    then None
    else (
      let q = Dns.query name in
      if poll_until ~seconds:1.0 (fun () -> q.answer <> Dns.Pending)
      then (
        match q.answer with
        | Dns.Addresses (a :: _) -> Some a
        | _ -> None)
      else (
        Dns.cancel q;
        ask (k - 1)))
  in
  ask 4
;;

let default_pool = "pool.ntp.org"

(* The server to ask: DHCP's, else the pool's (looked up). *)
let server () =
  if not (String.equal !Net.ntp_server "\000\000\000\000")
  then Some !Net.ntp_server
  else resolve default_pool
;;

(* Sync, trying a few times (a request is resent after a second: the first
   may go only as far as ARP). The offset, if it worked. *)
let sync ?server:s () =
  match (match s with Some s -> Some s | None -> server ()) with
  | None -> None
  | Some server ->
    let rec attempt k =
      if k = 0
      then None
      else (
        let r = request server in
        if poll_until ~seconds:1.0 (fun () -> r.answer <> Pending)
        then (
          match r.answer with
          | Offset o -> Some o
          | Pending | Refused -> None)
        else (
          cancel r;
          attempt (k - 1)))
    in
    attempt 4
;;

(* {1 Dates} *)

(* Seconds since 1970 as UTC (year, month, day, hour, minute, second):
   days to a date as in Howard Hinnant's civil_from_days. *)
let utc t =
  let days = int_of_float (Float.of_int (int_of_float (t /. 86400.0))) in
  let days = if Float.of_int days *. 86400.0 > t then days - 1 else days in
  let secs = int_of_float (t -. (Float.of_int days *. 86400.0)) in
  let z = days + 719468 in
  let era = (if z >= 0 then z else z - 146096) / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let y = yoe + (era * 400) in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = if mp < 10 then mp + 3 else mp - 9 in
  (if m <= 2 then y + 1 else y), m, d, secs / 3600, secs / 60 mod 60, secs mod 60
;;

let to_string t =
  let y, mo, d, h, mi, s = utc t in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d UTC" y mo d h mi s
;;
