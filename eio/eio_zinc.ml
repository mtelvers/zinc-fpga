(* An Eio backend for ZINC: one domain, fibres on the core's effects, and
   the board's devices: TCP (board/tcp_stack.ml) for Eio.Net, the core's
   time for the clocks, the console for stdout, and files (Eio.Fs) through
   the standard library's channels and Sys: the host's files when hosted,
   the SD card's (the firmware's FAT32) standalone.

   The scheduler is Eio_mock's with I/O: when no fibre can run, but some
   wait (on the network or a clock), it polls the TCP stack and the
   sleepers until one can; with none waiting, it's done. A waiting fibre
   registers a wake function (Tcp_stack.on_change, on_accept, or a
   sleeper); a wake, or cancelling the fibre, puts it back on the run
   queue, once. *)

open Zinc_board
module Fiber_context = Eio.Private.Fiber_context
(* Eio_utils' Suspended, Lf_queue and Posix_path, without Eio_utils: it
   links domain-local-await and thread-table, whose 64-bit mixing constant
   ZINC can't hold, so that the toplevel couldn't #load it. One domain:
   the run queue is a plain double-ended list. *)
module Suspended = struct
  type 'a t =
    { fiber : Fiber_context.t
    ; k : ('a, [ `Exit_scheduler ]) Effect.Deep.continuation
    }

  let continue t v =
    Eio.Private.Trace.fiber (Fiber_context.tid t.fiber);
    Effect.Deep.continue t.k v
  ;;

  let discontinue t ex =
    Eio.Private.Trace.fiber (Fiber_context.tid t.fiber);
    Effect.Deep.discontinue t.k ex
  ;;
end

module Lf_queue = struct
  type 'a t =
    { mutable front : 'a list
    ; mutable back : 'a list (* reversed *)
    }

  let create () = { front = []; back = [] }
  let push t x = t.back <- x :: t.back
  let push_head t x = t.front <- x :: t.front

  let pop t =
    match t.front with
    | x :: rest ->
      t.front <- rest;
      Some x
    | [] ->
      (match List.rev t.back with
       | [] -> None
       | x :: rest ->
         t.back <- [];
         t.front <- rest;
         Some x)
  ;;
end

module Posix_path = struct
  let is_relative = function
    | "" -> true
    | x -> x.[0] <> '/'
  ;;

  let concat a b =
    let l = String.length a in
    if l = 0 || a.[l - 1] = '/' then a ^ b else a ^ "/" ^ b
  ;;

  let join p1 p2 =
    match p1, p2 with
    | p1, "" -> concat p1 p2
    | _, p2 when not (is_relative p2) -> p2
    | ".", p2 -> p2
    | p1, p2 -> concat p1 p2
  ;;

  let split p =
    let rec skip_slashes i = if i > 0 && p.[i - 1] = '/' then skip_slashes (i - 1) else i in
    let rec skip_step i = if i > 0 && p.[i - 1] <> '/' then skip_step (i - 1) else i in
    let base_end = skip_slashes (String.length p) in
    if base_end = 0
    then None
    else (
      let base_start = skip_step base_end in
      let base =
        if base_start = 0 && base_end = String.length p
        then p
        else String.sub p base_start (base_end - base_start)
      in
      if base_start = 0
      then Some ("", base)
      else (
        match skip_slashes base_start with
        | 0 -> Some ("/", base)
        | dir_end -> Some (String.sub p 0 dir_end, base)))
  ;;
end

exception Deadlock_detected

type exit = [ `Exit_scheduler ]

type t =
  { run_q : (unit -> exit) Lf_queue.t
  ; mutable waiting : int
  ; mutable sleepers : (float * (unit -> unit)) list
  }

let sched = { run_q = Lf_queue.create (); waiting = 0; sleepers = [] }
let now () = Sys.time ()

(* Wake the sleepers whose time has come. *)
let wake_sleepers t =
  if t.sleepers <> []
  then (
    let n = now () in
    let due, rest = List.partition (fun (at, _) -> at <= n) t.sleepers in
    t.sleepers <- rest;
    List.iter (fun (_, wake) -> wake ()) due)
;;

(* Time spent polling the network, for reports. *)
let poll_time = ref 0.0
let polls = ref 0

let poll t =
  let t0 = Sys.time () in
  Tcp_stack.poll ();
  poll_time := !poll_time +. (Sys.time () -. t0);
  incr polls;
  wake_sleepers t
;;

(* Run the next fibre that can run; poll now and then even when there are
   some, so the network isn't starved. *)
let pops = ref 0

let rec schedule t : exit =
  incr pops;
  if !pops land 63 = 0 && t.waiting > 0 then poll t;
  match Lf_queue.pop t.run_q with
  | Some f -> f ()
  | None ->
    if t.waiting = 0
    then `Exit_scheduler
    else (
      poll t;
      schedule t)
;;

(* Suspend this fibre until [register]'s wake function is called. *)
let await register =
  Eio.Private.Suspend.enter "zinc" (fun ctx enqueue ->
    let fired = ref false in
    sched.waiting <- sched.waiting + 1;
    let wake r =
      if not !fired
      then (
        fired := true;
        sched.waiting <- sched.waiting - 1;
        enqueue r)
    in
    Fiber_context.set_cancel_fn ctx (fun ex -> wake (Error ex));
    register (fun () -> wake (Ok ())))
;;

(* {1 Clocks: the core's time} *)

let sleep_until_s at =
  if at > now () then await (fun wake -> sched.sleepers <- (at, wake) :: sched.sleepers)
;;

module Mono_clock = struct
  type t = unit
  type time = Mtime.t

  let now () = Mtime.of_uint64_ns (Int64.of_float (now () *. 1e9))
  let sleep_until () at = sleep_until_s (Int64.to_float (Mtime.to_uint64_ns at) /. 1e9)
end

(* The wall clock: UTC once synced by NTP (Ntp, sync_clock), seconds since
   the core started until then. *)
let wall_offset () = Option.value !Ntp.offset ~default:0.0

module Wall_clock = struct
  type t = unit
  type time = float

  let now () = now () +. wall_offset ()
  let sleep_until () at = sleep_until_s (at -. wall_offset ())
end

let mono_clock : Mtime.t Eio.Time.clock_ty Eio.Resource.t =
  Eio.Resource.T ((), Eio.Time.Pi.clock (module Mono_clock))
;;

let clock : float Eio.Time.clock_ty Eio.Resource.t =
  Eio.Resource.T ((), Eio.Time.Pi.clock (module Wall_clock))
;;

(* {1 The network} *)

type Eio.Exn.Backend.t += Reset

let () =
  Eio.Exn.Backend.register_pp (fun f -> function
    | Reset ->
      Format.pp_print_string f "Reset";
      true
    | _ -> false)
;;

let reset () = raise (Eio.Net.err (Connection_reset Reset))
let sockaddr (c : Tcp_stack.conn) = `Tcp (Eio.Net.Ipaddr.of_raw c.peer, c.peer_port)

module Stream = struct
  type t = Tcp_stack.conn
  type tag = [ `Generic ]

  let read_methods = []

  let rec single_read c buf =
    let len = min (Cstruct.length buf) 4096 in
    let b = Bytes.create len in
    match Tcp_stack.recv c b 0 len with
    | Tcp_stack.Data n ->
      Cstruct.blit_from_bytes b 0 buf 0 n;
      n
    | Eof -> if c.Tcp_stack.reset then reset () else raise End_of_file
    | Would_block ->
      await (Tcp_stack.on_change c);
      single_read c buf
  ;;

  let rec single_write c bufs =
    match List.filter (fun b -> Cstruct.length b > 0) bufs with
    | [] -> 0
    | first :: _ as bufs ->
      if c.Tcp_stack.reset || c.state = Tcp_stack.Closed then reset ();
      let s = Cstruct.to_string first in
      (match Tcp_stack.send c s 0 (String.length s) with
       | 0 ->
         await (Tcp_stack.on_change c);
         single_write c bufs
       | n -> n)
  ;;

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  let shutdown c = function
    | `Send | `All -> Tcp_stack.shutdown_send c
    | `Receive -> ()
  ;;

  let setsockopt _ _ _ = ()
  let getsockopt _ _ = invalid_arg "Eio_zinc: getsockopt"
  let close c = Tcp_stack.close c
end

let stream_handler = Eio.Net.Pi.stream_socket (module Stream)

module Listening = struct
  type t =
    { listener : Tcp_stack.listener
    ; addr : Eio.Net.Sockaddr.stream
    }

  type tag = [ `Generic ]

  let rec accept t ~sw =
    match Tcp_stack.accept t.listener with
    | Some c ->
      Eio.Switch.on_release sw (fun () -> Tcp_stack.close c);
      Eio.Resource.T (c, stream_handler), sockaddr c
    | None ->
      if not t.listener.open_ then invalid_arg "Eio_zinc: accept on a closed socket";
      await (Tcp_stack.on_accept t.listener);
      accept t ~sw
  ;;

  let close t = Tcp_stack.close_listener t.listener
  let listening_addr t = t.addr
  let setsockopt _ _ _ = ()
  let getsockopt _ _ = invalid_arg "Eio_zinc: getsockopt"
end

let listening_handler = Eio.Net.Pi.listening_socket (module Listening)

module Network = struct
  type t = unit
  type tag = [ `Generic ]

  let listen () ~reuse_addr:_ ~reuse_port:_ ~backlog:_ ~sw (addr : Eio.Net.Sockaddr.stream) =
    match addr with
    | `Tcp (_, port) ->
      let listener = Tcp_stack.listen port in
      let t = { Listening.listener; addr } in
      Eio.Switch.on_release sw (fun () -> Listening.close t);
      Eio.Resource.T (t, listening_handler)
    | `Unix _ -> invalid_arg "Eio_zinc: no Unix sockets"
  ;;

  let connect () ~bind_to:_ ~options:_ ~sw (addr : Eio.Net.Sockaddr.stream) =
    match addr with
    | `Unix _ -> invalid_arg "Eio_zinc: no Unix sockets"
    | `Tcp (ip, port) ->
      let ip = (ip :> string) in
      if String.length ip <> 4 then invalid_arg "Eio_zinc: no IPv6";
      let c = Tcp_stack.connect ip port in
      let rec opened () =
        match c.state with
        | Tcp_stack.Established -> ()
        | Closed ->
          raise
            (Eio.Net.err
               (Connection_failure (if c.reset then Refused Reset else Timeout)))
        | Syn_sent | Syn_received ->
          await (Tcp_stack.on_change c);
          opened ()
      in
      (try opened () with
       | ex ->
         if c.state <> Closed then Tcp_stack.close c;
         raise ex);
      Eio.Switch.on_release sw (fun () -> Tcp_stack.close c);
      Eio.Resource.T (c, stream_handler)
  ;;
  let datagram_socket () ~reuse_addr:_ ~reuse_port:_ ~sw:_ _ = failwith "Eio_zinc: UDP (not yet)"

  (* A name's IPv4 addresses from DNS: asked up to 4 times, a second
     apart; a query waiting for ARP goes again after 50 ms (20 times at
     most) without counting. *)
  let resolve name =
    let arp_waits = ref 20 in
    let rec ask k =
      if k = 0
      then []
      else (
        let arp = Net.mac_of !Net.dns_server = None && !arp_waits > 0 in
        if arp then decr arp_waits;
        let q = Dns.query name in
        let wait = if arp then 0.05 else 1.0 in
        let k = if arp then k + 1 else k in
        await (fun wake ->
          Dns.on_answer q wake;
          sched.sleepers <- (now () +. wait, wake) :: sched.sleepers);
        match q.answer with
        | Dns.Addresses a -> a
        | Pending ->
          Dns.cancel q;
          ask (k - 1))
    in
    ask 4
  ;;

  let getaddrinfo () ~service host =
    let port =
      match service with
      | "http" -> 80
      | "https" -> 443
      | s -> (try int_of_string s with _ -> 0)
    in
    let quad =
      match String.split_on_char '.' host |> List.map int_of_string with
      | [ a; b; c; d ] as l when List.for_all (fun x -> x >= 0 && x < 256) l ->
        Some (String.init 4 (fun i -> Char.chr (List.nth [ a; b; c; d ] i)))
      | _ | (exception _) -> None
    in
    let addresses =
      match quad with
      | Some a -> [ a ]
      | None when host = "localhost" -> [ !Net.ip ]
      | None -> resolve host
    in
    List.map (fun a -> `Tcp (Eio.Net.Ipaddr.of_raw a, port)) addresses
  ;;

  let getnameinfo () _ = failwith "Eio_zinc: getnameinfo"
end

(* Set the wall clock by NTP: DHCP's server, else pool.ntp.org; asked up
   to 4 times, a second apart. Whether it worked. *)
let sync_clock ?server () =
  let server =
    match server with
    | Some s -> Some s
    | None ->
      if not (String.equal !Net.ntp_server "\000\000\000\000")
      then Some !Net.ntp_server
      else (
        match Network.resolve Ntp.default_pool with
        | a :: _ -> Some a
        | [] -> None)
  in
  match server with
  | None -> false
  | Some server ->
    let rec attempt k =
      if k = 0
      then false
      else (
        let r = Ntp.request server in
        await (fun wake ->
          Ntp.on_answer r wake;
          sched.sleepers <- (now () +. 1.0, wake) :: sched.sleepers);
        match r.answer with
        | Ntp.Offset _ -> true
        | Refused -> false
        | Pending ->
          Ntp.cancel r;
          attempt (k - 1))
    in
    attempt 4
;;

let net : [ `Generic ] Eio.Net.ty Eio.Resource.t =
  Eio.Resource.T ((), Eio.Net.Pi.network (module Network))
;;

(* {1 Files} *)

type Eio.Exn.Backend.t += Sys_err of string

let () =
  Eio.Exn.Backend.register_pp (fun f -> function
    | Sys_err m ->
      Format.fprintf f "Sys_error %S" m;
      true
    | _ -> false)
;;

let contains m sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length m && (String.sub m i n = sub || go (i + 1)) in
  go 0
;;

(* Sys_error as Eio's errors, by its message. *)
let fs_call f =
  try f () with
  | Sys_error m ->
    let e = Sys_err m in
    raise
      (Eio.Fs.err
         (if contains m "No such file" || contains m "not found"
          then Not_found e
          else if contains m "exists"
          then Already_exists e
          else if contains m "ermission" || contains m "not permitted"
          then Permission_denied e
          else Not_found e))
;;

let unsupported what = raise (Eio.Fs.err (Permission_denied (Sys_err (what ^ ": not supported"))))

let stat_of kind size : Eio.File.Stat.t =
  { dev = 0L
  ; ino = 0L
  ; kind
  ; perm = (if kind = `Directory then 0o755 else 0o644)
  ; nlink = 1L
  ; uid = 0L
  ; gid = 0L
  ; rdev = 0L
  ; size = Optint.Int63.of_int64 size
  ; blksize = 512L
  ; blocks = Int64.div (Int64.add size 511L) 512L
  ; atime = 0.0
  ; mtime = 0.0
  ; ctime = 0.0
  }
;;

let int63 = Optint.Int63.of_int64
let int64 = Optint.Int63.to_int64

module File_in = struct
  type t =
    { ic : In_channel.t
    ; mutable closed : bool
    }

  let read_methods = []

  let single_read t buf =
    let len = min (Cstruct.length buf) 4096 in
    let b = Bytes.create len in
    match In_channel.input t.ic b 0 len with
    | 0 when len > 0 -> raise End_of_file
    | n ->
      Cstruct.blit_from_bytes b 0 buf 0 n;
      n
  ;;

  let pread t ~file_offset bufs =
    match List.filter (fun b -> Cstruct.length b > 0) bufs with
    | [] -> 0
    | b :: _ ->
      let pos = In_channel.pos t.ic in
      In_channel.seek t.ic (int64 file_offset);
      Fun.protect ~finally:(fun () -> In_channel.seek t.ic pos) (fun () -> single_read t b)
  ;;

  let stat t = stat_of `Regular_file (In_channel.length t.ic)

  let seek t off whence =
    let base =
      match whence with
      | `Set -> 0L
      | `Cur -> In_channel.pos t.ic
      | `End -> In_channel.length t.ic
    in
    let target = Int64.add base (int64 off) in
    In_channel.seek t.ic target;
    int63 target
  ;;

  let close t =
    if not t.closed
    then (
      t.closed <- true;
      In_channel.close t.ic)
  ;;
end

module File_out = struct
  type t =
    { oc : Out_channel.t
    ; mutable closed : bool
    }

  let single_write t bufs =
    List.fold_left
      (fun n b ->
        Out_channel.output_string t.oc (Cstruct.to_string b);
        n + Cstruct.length b)
      0
      bufs
  ;;

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let read_methods = []
  let single_read _ _ = invalid_arg "Eio_zinc: reading a file opened for writing"
  let pread _ ~file_offset:_ _ = invalid_arg "Eio_zinc: reading a file opened for writing"

  let pwrite t ~file_offset bufs =
    let pos = Out_channel.pos t.oc in
    Out_channel.seek t.oc (int64 file_offset);
    Fun.protect ~finally:(fun () -> Out_channel.seek t.oc pos) (fun () -> single_write t bufs)
  ;;

  let stat t =
    Out_channel.flush t.oc;
    stat_of `Regular_file (Out_channel.length t.oc)
  ;;

  let seek t off whence =
    Out_channel.flush t.oc;
    let base =
      match whence with
      | `Set -> 0L
      | `Cur -> Out_channel.pos t.oc
      | `End -> Out_channel.length t.oc
    in
    let target = Int64.add base (int64 off) in
    Out_channel.seek t.oc target;
    int63 target
  ;;

  let sync t = Out_channel.flush t.oc

  let truncate t size =
    Out_channel.flush t.oc;
    if int64 size <> Out_channel.length t.oc then unsupported "truncate"
  ;;

  let close t =
    if not t.closed
    then (
      t.closed <- true;
      Out_channel.close t.oc)
  ;;
end

let file_in_handler = Eio.File.Pi.ro (module File_in)
let file_out_handler = Eio.File.Pi.rw (module File_out)

module rec Dir : sig
  include Eio.Fs.Pi.DIR

  val v : string -> t
  val close : t -> unit
end = struct
  (* A directory: paths are taken from [root] ("" for as given). *)
  type t = { root : string }

  let v root = { root }
  let close _ = ()

  let resolve t p =
    match t.root, p with
    | "", "" -> "."
    | "", p -> p
    | r, "" -> r
    | r, p -> if Filename.is_relative p then Filename.concat r p else p
  ;;

  let open_in t ~sw ~follow:_ p =
    let f = fs_call (fun () -> { File_in.ic = In_channel.open_bin (resolve t p); closed = false }) in
    Eio.Switch.on_release sw (fun () -> File_in.close f);
    Eio.Resource.T (f, file_in_handler)
  ;;

  let open_out t ~sw ~follow:_ ~append ~create p =
    let flags, perm =
      match create with
      | `Never -> [], 0o644
      | `If_missing perm -> [ Open_creat ], perm
      | `Or_truncate perm -> [ Open_creat; Open_trunc ], perm
      | `Exclusive perm -> [ Open_creat; Open_excl ], perm
    in
    let flags = (Open_wronly :: Open_binary :: flags) @ if append then [ Open_append ] else [] in
    let f =
      fs_call (fun () -> { File_out.oc = Out_channel.open_gen flags perm (resolve t p); closed = false })
    in
    Eio.Switch.on_release sw (fun () -> File_out.close f);
    Eio.Resource.T (f, file_out_handler)
  ;;

  let mkdir t ~perm p = fs_call (fun () -> Sys.mkdir (resolve t p) perm)

  let open_subtree t ~sw:_ p =
    let path = resolve t p in
    if not (fs_call (fun () -> Sys.is_directory path))
    then raise (Eio.Fs.err (Not_found (Sys_err (path ^ ": Not a directory"))));
    Eio.Resource.T (v path, Lazy.force Dir_handler.v)
  ;;

  let read_dir t p = fs_call (fun () -> Array.to_list (Sys.readdir (resolve t p)))

  let kind_of path : Eio.File.Stat.kind =
    if Sys.is_directory path then `Directory else `Regular_file
  ;;

  let with_dir_entries t p f =
    let path = resolve t p in
    let names = read_dir t p in
    f (List.to_seq (List.map (fun n -> kind_of (Filename.concat path n), n) names))
  ;;

  let stat t ~follow:_ p =
    let path = resolve t p in
    fs_call (fun () ->
      if Sys.is_directory path
      then stat_of `Directory 0L
      else In_channel.with_open_bin path (fun ic -> stat_of `Regular_file (In_channel.length ic)))
  ;;

  let unlink t p = fs_call (fun () -> Sys.remove (resolve t p))
  let rmdir t p = fs_call (fun () -> Sys.rmdir (resolve t p))

  let rename t p dir2 p2 =
    match Eio.Path.native (dir2, p2) with
    | Some target -> fs_call (fun () -> Sys.rename (resolve t p) target)
    | None -> unsupported "rename to another backend's directory"
  ;;

  let read_link _ _ = unsupported "read_link"
  let symlink ~link_to:_ _ _ = unsupported "symlink"
  let chmod _ ~follow:_ ~perm:_ _ = unsupported "chmod"
  let chown ~follow:_ ?uid:_ ?gid:_ _ _ = unsupported "chown"
  let sync_dir _ _ = ()
  let pp f t = Format.pp_print_string f (if t.root = "" then "<zinc fs>" else t.root)
  let native t p = Some (resolve t p)
  let split = Posix_path.split
  let join = Posix_path.join
end

and Dir_handler : sig
  val v : (Dir.t, [ `Dir | `Close ]) Eio.Resource.handler Lazy.t
end = struct
  let v =
    lazy
      (Eio.Resource.handler [ H (Eio.Fs.Pi.Dir, (module Dir)); H (Eio.Resource.Close, Dir.close) ])
  ;;
end

let fs : [ `Dir | `Close ] Eio.Path.t = Eio.Resource.T (Dir.v "", Lazy.force Dir_handler.v), ""

(* {1 The console} *)

module Console_sink = struct
  type t = unit

  let single_write () bufs =
    List.fold_left
      (fun n b ->
        Console.output_string (Cstruct.to_string b);
        n + Cstruct.length b)
      0
      bufs
  ;;

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
end

let stdout : Eio.Flow.sink_ty Eio.Resource.t =
  Eio.Resource.T ((), Eio.Flow.Pi.sink (module Console_sink))
;;

(* {1 Running} *)

type stdenv =
  < net : [ `Generic ] Eio.Net.ty Eio.Resource.t
  ; clock : float Eio.Time.clock_ty Eio.Resource.t
  ; mono_clock : Mtime.t Eio.Time.clock_ty Eio.Resource.t
  ; stdout : Eio.Flow.sink_ty Eio.Resource.t
  ; fs : [ `Dir | `Close ] Eio.Path.t
  ; cwd : [ `Dir | `Close ] Eio.Path.t
  ; stderr : Eio.Flow.sink_ty Eio.Resource.t
  ; debug : Eio.Debug.t
  ; backend_id : string >

let stdenv : stdenv =
  object
    method net = net
    method clock = clock
    method mono_clock = mono_clock
    method stdout = stdout
    method fs = fs
    method cwd = fs
    method stderr = stdout
    method debug = Eio.Private.Debug.v
    method backend_id = "zinc"
  end
;;

let rec fork t ~new_fiber:fiber fn =
  Effect.Deep.match_with
    fn
    ()
    { retc =
        (fun () ->
          Fiber_context.destroy fiber;
          schedule t)
    ; exnc =
        (fun ex ->
          let bt = Printexc.get_raw_backtrace () in
          Fiber_context.destroy fiber;
          Printexc.raise_with_backtrace ex bt)
    ; effc =
        (fun (type a) (e : a Effect.t) : ((a, exit) Effect.Deep.continuation -> exit) option ->
          match e with
          | Eio.Private.Effects.Suspend f ->
            Some
              (fun k ->
                let k = { Suspended.k; fiber } in
                f fiber (fun result ->
                  Lf_queue.push t.run_q (fun () ->
                    Fiber_context.clear_cancel_fn fiber;
                    match result with
                    | Ok v -> Suspended.continue k v
                    | Error ex -> Suspended.discontinue k ex));
                schedule t)
          | Eio.Private.Effects.Fork (new_fiber, f) ->
            Some
              (fun k ->
                let k = { Suspended.k; fiber } in
                Lf_queue.push_head t.run_q (Suspended.continue k);
                fork t ~new_fiber f)
          | Eio.Private.Effects.Get_context -> Some (fun k -> Effect.Deep.continue k fiber)
          | _ -> None)
    }
;;

(* What a run interrupted (Ctrl-C in the toplevel, say) left behind: fibres
   queued or waiting, and wake functions for them in the network's tables.
   Each run starts from none. *)
let reset () =
  let rec drain () =
    match Lf_queue.pop sched.run_q with
    | Some _ -> drain ()
    | None -> ()
  in
  drain ();
  sched.waiting <- 0;
  sched.sleepers <- [];
  List.iter (fun (c : Tcp_stack.conn) -> c.waiters <- []) !Tcp_stack.connections;
  List.iter (fun (l : Tcp_stack.listener) -> l.lwaiters <- []) !Tcp_stack.listeners;
  List.iter (fun (q : Dns.query) -> q.waiters <- []) !Dns.queries;
  Tcp_stack.udp_handlers := []
;;

let run main =
  reset ();
  let result = ref None in
  let (`Exit_scheduler : exit) =
    fork sched ~new_fiber:(Fiber_context.make_root ()) (fun () -> result := Some (main stdenv))
  in
  match !result with
  | None -> raise Deadlock_detected
  | Some x -> x
;;
