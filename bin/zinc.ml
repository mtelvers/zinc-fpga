(* zinc: run OCaml bytecode on the ZINC core on the Nexys A7.

     zinc run prog.byte [--sd] [--console] [--global N]...
     zinc image prog.byte prog.img
     zinc ping

   [--console] makes the board's console and keyboard the program's stdin,
   stdout and stderr (for the channel primitives the core does itself;
   the rest still come here). [--sd] loads the program from the SD card's
   boot image instead of over
   the UART (it must be [prog.byte]'s: see [zinc image] and
   tools/sd-write-image.sh); [image] makes that image, for the DDR2
   board.

   The board's UART is reached by running a command that copies stdin to the
   serial port and the serial port to stdout: by default
   'socat - /dev/ttyUSB1,b2000000,raw,echo=0' for a board plugged into this
   machine; set ZINC_SERIAL to override it (tools/zinc-pi.sh does, running
   zinc on the Raspberry Pi the board is plugged into).

   ZINC_DEBUG=1 logs every host call; ZINC_PROFILE=1 reports where the time
   went. *)

open! Base
open Zinc_isa
open Zinc_host

let with_board = Serial.with_board

(* The first ping can be lost if the board was mid-packet; the board drops
   partial packets after a pause, so wait and try again. *)
let connect link =
  let rec attempt n =
    if Protocol.ping link
    then ()
    else if n = 0
    then failwith "board didn't answer ping (is the board bitstream loaded?)"
    else (
      Unix.sleepf 0.2;
      attempt (n - 1))
  in
  attempt 3
;;

(* The host's file system for the program. ZINC_PATH_MAP=FROM=TO rewrites
   paths starting with FROM (e.g. where the toplevel was built to find its
   standard library) to start with TO instead. *)
let unix_system () =
  let map_path =
    match Option.bind (Sys.getenv "ZINC_PATH_MAP") ~f:(String.lsplit2 ~on:'=') with
    | None -> Fn.id
    | Some (from, into) ->
      fun p ->
        (match String.chop_prefix p ~prefix:from with
         | Some rest -> into ^ rest
         | None -> p)
  in
  let fds = Hashtbl.create (module Int) in
  Hashtbl.set fds ~key:0 ~data:Unix.stdin;
  Hashtbl.set fds ~key:1 ~data:Unix.stdout;
  Hashtbl.set fds ~key:2 ~data:Unix.stderr;
  let next = ref 3 in
  let fd n = Hashtbl.find_exn fds n in
  let flag = function
    | "rdonly" -> Some Unix.O_RDONLY
    | "wronly" -> Some Unix.O_WRONLY
    | "append" -> Some Unix.O_APPEND
    | "creat" -> Some Unix.O_CREAT
    | "trunc" -> Some Unix.O_TRUNC
    | "excl" -> Some Unix.O_EXCL
    | "nonblock" -> Some Unix.O_NONBLOCK
    | _ -> None
  in
  { Host_calls.open_file =
      (fun path ~flags ->
        let path = map_path path in
        match Unix.openfile path (List.filter_map flags ~f:flag) 0o644 with
        | d ->
          let n = !next in
          Int.incr next;
          Hashtbl.set fds ~key:n ~data:d;
          Ok n
        | exception Unix.Unix_error (e, _, _) -> Error (path ^ ": " ^ Unix.error_message e))
  ; read =
      (fun ~fd:n ~len ->
        if n = 0 then Stdio.Out_channel.flush Stdio.stdout;
        let b = Bytes.create len in
        let got = try Unix.read (fd n) b 0 len with Unix.Unix_error _ -> 0 in
        Bytes.To_string.sub b ~pos:0 ~len:got)
  ; seek = (fun ~fd:n pos -> ignore (Unix.lseek (fd n) pos Unix.SEEK_SET : int))
  ; size = (fun ~fd:n -> (Unix.fstat (fd n)).st_size)
  ; close =
      (fun ~fd:n ->
        Option.iter (Hashtbl.find fds n) ~f:Unix.close;
        Hashtbl.remove fds n)
  ; file_exists = (fun p -> Stdlib.Sys.file_exists (map_path p))
  ; is_directory = (fun p -> Stdlib.Sys.is_directory (map_path p))
  ; read_directory = (fun p -> Array.to_list (Stdlib.Sys.readdir (map_path p)))
  ; getcwd = Unix.getcwd
  ; time = Unix.gettimeofday
  ; isatty = (fun ~fd:n -> Unix.isatty (fd n))
  ; change =
      (fun change ->
        try
          Ok
            (match change with
             | Mkdir (p, perm) -> Stdlib.Sys.mkdir (map_path p) perm
             | Rmdir p -> Stdlib.Sys.rmdir (map_path p)
             | Remove p -> Stdlib.Sys.remove (map_path p)
             | Rename (a, b) -> Stdlib.Sys.rename (map_path a) (map_path b))
        with
        | Sys_error msg -> Error msg)
  }
;;

(* Exit statuses for what the core can't do yet (the program's own statuses
   and 2 for an uncaught exception pass through unchanged). *)
module Exit_status = struct
  let unimplemented_opcode = 120
  let unsupported_primitive = 121
end

(* ZINC_DEBUG=1: log every host call. *)
(* An environment variable that is set and not empty (zinc-pi.sh passes them
   all through, empty if unset). *)
let flag name =
  match Sys.getenv name with
  | None | Some "" -> false
  | Some _ -> true
;;

let debug = flag "ZINC_DEBUG"

(* [byte]'s image for [layout], kept in [byte].image-KEY and used again
   while that's newer than [byte]: building the toplevel's takes seconds on
   the Pi. *)
(* What the program sees of the environment: ours, but only the variables
   that matter to OCaml programs and to ours (ZINC_*, e.g. sdwrite's
   ZINC_IMAGE), so that images (which hold it) stay the same from run to
   run. *)
let environment () =
  { Host_calls.board_environment with
    getenv =
      Array.to_list (Unix.environment ())
      |> List.filter_map ~f:(String.lsplit2 ~on:'=')
      |> List.filter ~f:(fun (name, _) ->
        String.is_prefix name ~prefix:"OCAML"
        || String.is_prefix name ~prefix:"CAML"
        || String.is_prefix name ~prefix:"ZINC_"
        || List.mem [ "TERM"; "HOME" ] name ~equal:String.equal)
  }
;;

(* The files an image carries, for the core to read without the host: the
   compiled interfaces in OCAMLLIB (the toplevel's), by the paths a program
   would make of them. Directory listings in the core list these only. *)
(* The standard library's .cmi files (OCAMLLIB), and ZINC_EXTRA_CMI's (a
   space-separated list: the board toplevel's own modules, toplevel/), as if
   in the same directory. *)
let library_files () =
  match Sys.getenv "OCAMLLIB" with
  | None -> []
  | Some dir ->
    let extra =
      Option.value_map (Sys.getenv "ZINC_EXTRA_CMI") ~default:[] ~f:(fun s ->
        String.split s ~on:' ' |> List.filter ~f:(fun s -> not (String.is_empty s)))
    in
    ((try Stdlib.Sys.readdir dir with
      | Sys_error _ -> [||])
     |> Array.to_list
     |> List.filter ~f:(String.is_suffix ~suffix:".cmi")
     |> List.map ~f:(fun name -> name, Stdlib.Filename.concat dir name))
    @ List.map extra ~f:(fun path -> Stdlib.Filename.basename path, path)
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    |> List.map ~f:(fun (name, source) ->
      Stdlib.Filename.concat dir name, Stdio.In_channel.read_all source)
;;

(* The firmware (firmware/firmware.byte) to link into images, from
   ZINC_FIRMWARE; without it, images have none (the host or the core does
   those primitives). *)
let firmware_file () = Sys.getenv "ZINC_FIRMWARE"

let build ~layout byte =
  Static_answers.add
    ~environment:(environment ())
    ~files:(library_files ())
    (Image.create
       ~layout
       ?firmware:(Option.map (firmware_file ()) ~f:Bytecode_exe.read)
       (Bytecode_exe.read byte))
;;

let image_of ~(layout : Layout.t) byte =
  (* Keyed by the layout and the hardware's primitives too: an image built
     before a primitive moved into the core would still call the host. *)
  let key =
    Stdlib.Marshal.to_string
      ( layout
      , List.map Primitive.all ~f:Primitive.name
      , Primitive.Boxed.base
      , Primitive.Static.names
      , (environment ()).getenv
      , library_files ()
      , Primitive.Firmware.names
      , Option.map (firmware_file ()) ~f:Stdlib.Digest.file )
      []
  in
  let cache = Printf.sprintf "%s.image-%s" byte (Stdlib.Digest.to_hex (Stdlib.Digest.string key)) in
  let mtime f = (Unix.stat f).st_mtime in
  match
    if Stdlib.Sys.file_exists cache && Float.( >= ) (mtime cache) (mtime byte)
    then Some (Stdlib.In_channel.with_open_bin cache Stdlib.Marshal.from_channel : Image.t)
    else None
  with
  | Some image -> image
  | None ->
    let image = build ~layout byte in
    (try
       Stdlib.Out_channel.with_open_bin cache (fun oc ->
         Stdlib.Marshal.to_channel oc image [])
     with
     | Sys_error _ -> ());
    image
;;

let sd_errors =
  [ '1', "no card answered"
  ; '2', "the card isn't a version 2 card"
  ; '3', "the card never became ready"
  ; '4', "the card isn't high capacity (SDHC or SDXC)"
  ; '5', "the card refused a read"
  ; '6', "the card sent no data"
  ; '7', "no partition of type 0xDA"
  ; '8', "no ZINC image in the 0xDA partition"
  ; 'T', "the load stopped (no progress for 2 s)"
  ; 'M', "the load stopped: memory stayed busy for 2 s"
  ]
;;

let run ?(from_sd = false) ?(console = false) byte globals =
  with_board (fun link timeout ->
    connect link;
    (* A DDR2 board has the big layout, and its memory needs initialising
       once after power-on (or after loading its bitstream). *)
    let board = Protocol.status link in
    let layout = if board.has_dram then Layout.ddr else Layout.bram in
    (* The board brings its DDR2 up itself after a reset (about 0.1 s);
       older bitstreams leave it to us. *)
    let rec board_ready tries =
      let s = Protocol.status link in
      if s.dram_ready || tries = 0
      then s.dram_ready
      else (
        Unix.sleepf 0.1;
        board_ready (tries - 1))
    in
    if board.has_dram && not board.dram_ready
    then
      if board_ready 20
      then (
        match Protocol.ddr_init_result link with
        | Some (Ok lanes) ->
          Stdio.eprintf
            "[zinc] the board brought up its DDR2 (%s)\n%!"
            (String.concat
               ~sep:", "
               (List.mapi lanes ~f:(fun m (b, d) ->
                  Printf.sprintf "lane %d: bitslip %d, delay %d" m b d)))
        | Some (Error ()) | None -> ())
      else (
        Stdio.eprintf "[zinc] initialising the DDR2\n%!";
        Ddr_init.run ~verbose:false ~sleep_ms:(fun n -> Unix.sleepf (Float.of_int n /. 1000.)) link);
    let image = image_of ~layout byte in
    link.send Protocol.reset_core;
    let t0 = Unix.gettimeofday () in
    if from_sd
    then (
      timeout := 120.0;
      match Protocol.load_from_sd link with
      | 'k' -> ()
      | c ->
        failwith
          (Printf.sprintf
             "loading from the SD card: %s"
             (Option.value
                (List.Assoc.find sd_errors ~equal:Char.equal c)
                ~default:(Printf.sprintf "unexpected reply %C" c))))
    else Protocol.load link image;
    (* Everything just sent has to cross the serial line before the board can
       answer: allow for it (9 bytes per word, 10 bits per byte). *)
    let words = if from_sd then 0 else Array.length image.code + List.length image.data in
    timeout := 5.0 +. (Float.of_int (words * 9 * 10) /. 2_000_000.);
    if not (Protocol.ping link) then failwith "board didn't answer after loading";
    link.send (Protocol.set Stdio (Bool.to_int console));
    Stdio.eprintf
      "[zinc] loaded %s in %.2fs\n%!"
      (if from_sd then "from the SD card" else "over the UART")
      (Unix.gettimeofday () -. t0);
    timeout := 5.0;
    (* Program output goes straight to our stdout and stderr. *)
    let output =
      { Host_calls.write =
          (fun ~fd s -> Stdio.Out_channel.output_string (if fd = 2 then Stdio.stderr else Stdio.stdout) s)
      ; flush = (fun ~fd -> Stdio.Out_channel.flush (if fd = 2 then Stdio.stderr else Stdio.stdout))
      }
    in

    let host_calls = ref 0 in
    (* ZINC_PROFILE=1: where the time goes, by primitive. *)
    let profile = Hashtbl.create (module String) in
    let core_time = ref 0. in
    let core_cycles = ref 0 in
    let last_cycles = ref 0 in
    let resumed = ref (Unix.gettimeofday ()) in
    let profile_core dt = core_time := !core_time +. dt in
    let profile_call name dt bytes =
      Hashtbl.update profile name ~f:(function
        | None -> 1, dt, bytes
        | Some (n, t, b) -> n + 1, t +. dt, b + bytes)
    in
    let system = unix_system () in
    (* The program sees our environment variables (OCAMLLIB, say). *)
    let environment = environment () in
    Host_calls.State.reset ();
    (* Ctrl-C here is the board's (Sys.Break if the program catches it);
       ZINC_INTERRUPT_AFTER=s sends one s seconds in (for tests). *)
    let interrupt _ = Serial.interrupt_pending := true in
    Stdlib.Sys.set_signal Stdlib.Sys.sigint (Stdlib.Sys.Signal_handle interrupt);
    Option.iter
      (Option.filter (Sys.getenv "ZINC_INTERRUPT_AFTER") ~f:(fun s -> not (String.is_empty s)))
      ~f:(fun s ->
      (* ZINC_INTERRUPT_REPEAT=n: n of them, 50 ms apart, as a held key *)
      let repeat =
        Option.value_map (Sys.getenv "ZINC_INTERRUPT_REPEAT") ~default:1 ~f:(fun s ->
          if String.is_empty s then 1 else Int.of_string s)
      in
      let left = ref repeat in
      Stdlib.Sys.set_signal
        Stdlib.Sys.sigalrm
        (Stdlib.Sys.Signal_handle
           (fun _ ->
             Serial.interrupt_pending := true;
             Int.decr left;
             if !left > 0
             then
               ignore
                 (Unix.setitimer ITIMER_REAL { it_interval = 0.0; it_value = 0.05 }
                  : Unix.interval_timer_status)));
      ignore (Unix.alarm (Int.of_string s) : int));
    link.send (Protocol.go ^ Protocol.await_packet);
    (* Run until the core stops, or the program calls exit. *)
    let rec next () =
      let s, stack = Protocol.receive_await link in
      wait s stack
    (* Each answer goes with the next await. *)
    and resume packet =
      let interrupt =
        if !Serial.interrupt_pending
        then (
          Serial.interrupt_pending := false;
          Protocol.interrupt)
        else ""
      in
      link.send (packet ^ interrupt ^ Protocol.await_packet);
      next ()
    and wait (s : Protocol.status) stack =
      core_cycles := !core_cycles + ((s.cycles - !last_cycles) land 0xFFFF_FFFF);
      last_cycles := s.cycles;
      if s.host_call
      then (
        Int.incr host_calls;
        (* A fresh cache for each call: the core changes memory in between. *)
        let host_memory =
          Protocol.cached_memory
            ~known:(List.init 4 ~f:(fun n -> s.sp + n, stack.(n)))
            ~layout:image.layout
            link
        in
        let call_start = Unix.gettimeofday () in
        let sent_before = !Serial.bytes_sent in
        profile_core (call_start -. !resumed);
        if debug
        then
          Stdio.eprintf
            "[zinc] host call %s at pc %d: accu %#x sp %d heap %d reserved %d\n%!"
            (Option.value (Host_calls.primitive_name ~call:s.call image s.pc) ~default:"?")
            s.pc
            s.accu
            s.sp
            s.heap
            s.host_reserved;
        (* A string argument, shown too. *)
        if debug
           && (not (Layout.is_int s.accu))
           && (not (Layout.is_code_pointer s.accu))
           && Layout.header_tag (host_memory.read_word (Layout.word_of_pointer s.accu - 1))
              = Layout.string_tag
        then
          Stdio.eprintf
            "[zinc]   %S\n%!"
            (Heap.string_of_block ~read_word:host_memory.read_word (Layout.word_of_pointer s.accu));
        let memory =
          { Host_calls.read_word = host_memory.read_word
          ; write_word = host_memory.write_word
          ; write_code = host_memory.write_code
          }
        in
        let result, heap =
          try
          Host_calls.handle
            ~call:s.call
            ~opcode:s.opcode
            ~environment
            ~system
            ~image
            ~memory
            ~output
            ~globals:s.globals
            ~collections:s.collections
            ~pc:s.pc
            ~accu:s.accu
            ~sp:s.sp
            ~heap:s.heap
            ~reserved:s.host_reserved
            ()
          with
          | Failure msg ->
            Stdio.eprintf
              "[zinc] host call failed: %s\n%s\n"
              msg
              (Sexp.to_string_hum [%sexp (s : Protocol.status)]);
            raise (Failure msg)
        in
        host_memory.flush ();
        profile_call
          (Option.value (Host_calls.primitive_name ~call:s.call image s.pc) ~default:"?")
          (Unix.gettimeofday () -. call_start)
          (!Serial.bytes_sent - sent_before);
        resumed := Unix.gettimeofday ();
        match result with
        | Return result -> resume (Protocol.host_continue ~result ~heap)
        | Raise exn -> resume (Protocol.host_raise ~exn ~heap)
        | Retry words -> resume (Protocol.host_retry ~words)
        | Set_globals globals ->
          resume
            (Protocol.set_globals globals
             ^ Protocol.host_continue ~result:Zinc_isa.Layout.val_unit ~heap)
        | Collect -> resume Protocol.host_collect
        | Exit code -> s, Some code)
      else if s.running
      then resume ""
      else s, None
    in
    let finish s exit_code =
      Stdio.Out_channel.flush Stdio.stdout;
      let t1 = Unix.gettimeofday () in
      Stdio.eprintf
        "[zinc] loaded %d words and ran in %.2fs with %d host calls\n"
        words
        (t1 -. t0)
        !host_calls;
      (* Exit statuses: the program's own, 2 for an uncaught exception or
         out of memory (as ocamlrun), and ours for things the core can't
         do yet. *)
      let status =
        match exit_code with
        | Some code ->
          Stdio.eprintf "[zinc] exit %d after %d instructions\n" code s.Protocol.steps;
          code
        | None ->
          if s.out_of_memory
          then (
            Stdio.eprintf "Fatal error: out of memory\n";
            2)
          else if s.uncaught
          then (
            let { Protocol.read_word; write_word; write_code; flush = _ } =
              Protocol.cached_memory ~layout:image.layout link
            in
            let exn =
              Host_calls.format_exception
                ~memory:{ Host_calls.read_word; write_word; write_code }
                ~globals:s.globals
                s.accu
            in
            Stdio.eprintf "Fatal error: exception %s\n" exn;
            2)
          else if s.unimplemented
          then (
            Stdio.eprintf
              "[zinc] stopped at pc %d: opcode %s isn't implemented\n"
              s.pc
              (Option.value_map (Opcode.of_int s.opcode) ~default:"?" ~f:Opcode.to_string);
            Exit_status.unimplemented_opcode)
          else (
            Stdio.eprintf
              "[zinc] halted after %d instructions in %d cycles, %d garbage collections\n"
              s.steps
              s.cycles
              s.collections;
            0)
      in
      let read_word = Protocol.peek link in
      List.iter globals ~f:(fun n ->
        let v = Heap.global ~read_word ~globals:s.globals n in
        Stdio.print_s [%sexp (("global " ^ Int.to_string n) : string), (v : Heap.value)];
        (* Show a top-level integer result on the 7-segment display. *)
        match v with
        | Block { fields = Int r :: _; _ } -> link.send (Protocol.set Display r)
        | _ -> ());
      status
    in
    let report () =
      if flag "ZINC_PROFILE"
      then (
        Stdio.eprintf
          "[zinc] core and waiting: %.1fs, of which running: %.1fs (%d cycles)\n"
          !core_time
          (Float.of_int !core_cycles /. 50e6)
          !core_cycles;
        Stdio.eprintf
          "[zinc] serial: %d bytes sent, %d received\n"
          !Serial.bytes_sent
          !Serial.bytes_received;
        Hashtbl.to_alist profile
        |> List.sort ~compare:(fun (_, (_, a, ba)) (_, (_, b, bb)) ->
          Float.compare (b +. (Float.of_int bb /. 2e5)) (a +. (Float.of_int ba /. 2e5)))
        |> (fun l -> List.take l 15)
        |> List.iter ~f:(fun (name, (n, t, bytes)) ->
          Stdio.eprintf "[zinc] %8.2fs %7d calls %10d bytes sent  %s\n" t n bytes name))
    in
    match next () with
    | s, exit_code ->
      report ();
      finish s exit_code
    | exception Host_calls.Unsupported name ->
      Stdio.Out_channel.flush Stdio.stdout;
      Stdio.eprintf "[zinc] C primitive %s isn't supported\n" name;
      Exit_status.unsupported_primitive)
;;

let ping () =
  with_board (fun link _ ->
    connect link;
    Stdio.print_endline "ZINC")
;;

(* The board's state, touching nothing: the core's status, and the DDR2
   bring-up's result. *)
let status () =
  with_board (fun link _ ->
    let s = Protocol.status link in
    Stdio.print_s [%sexp (s : Protocol.status)];
    Stdio.printf
      "call: %s\nddr: %s\n"
      (Option.value
         (Primitive.name_of_id ~primitives:[||] (s.call land 0xFFFF))
         ~default:(Printf.sprintf "id %#x" (s.call land 0xFFFF)))
      (match Protocol.ddr_init_result link with
       | None -> "not finished"
       | Some (Error ()) -> "failed"
       | Some (Ok _) -> "ok");
    let j = Protocol.board_state link in
    Stdio.printf
      "SW0 %d, standalone %d, autoboot stage %d, loading from the card %d, its error %d\n"
      ((j lsr 23) land 1)
      ((j lsr 22) land 1)
      ((j lsr 20) land 3)
      ((j lsr 19) land 1)
      ((j lsr 4) land 15);
    (match Protocol.last_stop link with
     | None -> Stdio.printf "no standalone run has stopped\n"
     | Some (uncaught, unimplemented, out_of_memory, pc) ->
       Stdio.printf
         "the last standalone run stopped at pc %d%s%s%s\n"
         pc
         (if uncaught then ", an uncaught exception" else "")
         (if unimplemented then ", unimplemented" else "")
         (if out_of_memory then ", out of memory" else ""));
    let v = Protocol.get_be32 (Protocol.query link (Protocol.packet 'V' ~address:0 ~data:0) ~bytes:4) 0 in
    Stdio.printf
      "its load: %d bytes taken from the card, stopped by the watchdog %d (memory busy %d)\n"
      (v land 0xFF_FFFF)
      ((v lsr 31) land 1)
      ((v lsr 30) land 1))
;;

(* For testing a standalone board without its keyboard: [text] typed (as
   scan codes, Zinc_isa.Keymap; '\003' is Ctrl-C), standalone kept. *)
let type_keys text =
  with_board (fun link _ ->
    link.send (Protocol.hold_standalone true);
    let send codes =
      List.iter codes ~f:(fun c ->
        link.send (Protocol.key c);
        Unix.sleepf 0.005)
    in
    String.iter text ~f:(fun ch ->
      let n = Char.to_int ch in
      if n >= 2 && n <= 26 && not (List.mem [ 8; 9; 10 ] n ~equal:Int.equal)
      then (
        (* Ctrl and a letter: '\003' Ctrl-C, '\019' Ctrl-S *)
        match
          List.find Zinc_isa.Keymap.keys ~f:(fun (_, p, _) -> Char.equal p (Char.of_int_exn (n + 0x60)))
        with
        | Some (k, _, _) -> send [ 0x14; k; 0xF0; k; 0xF0; 0x14 ]
        | None -> ())
      else (
        match
          List.find Zinc_isa.Keymap.keys ~f:(fun (_, p, s) -> Char.equal p ch || Char.equal s ch)
        with
        | None -> failwith (Printf.sprintf "type: no key for %C" ch)
        | Some (code, plain, _) ->
          if Char.equal plain ch
          then send [ code; 0xF0; code ]
          else send [ 0x12; code; 0xF0; code; 0xF0; 0x12 ])))
;;

(* For debugging the host-less boot: 'L' as soon as the DDR2 is ready, as
   the board's own boot does, and how long the answer takes. *)
let sd_load_early () =
  with_board (fun link timeout ->
    let t0 = Unix.gettimeofday () in
    let rec ready () =
      match Protocol.ddr_init_result link with
      | Some _ when (Protocol.status link).dram_ready -> ()
      | _ -> ready ()
    in
    ready ();
    Stdio.printf "DDR2 ready after %.2fs\n%!" (Unix.gettimeofday () -. t0);
    let t1 = Unix.gettimeofday () in
    timeout := 60.0;
    link.send (Protocol.packet 'L' ~address:0 ~data:0);
    let reply = try String.of_char (link.receive 1).[0] with _ -> "(none)" in
    Stdio.printf "'L' answered %S after %.2fs\n" reply (Unix.gettimeofday () -. t1))
;;

let usage () =
  Stdio.eprintf
    "usage:\n\
    \  zinc run PROG.byte [--sd] [--console] [-g N]...\n\
    \                                       load and run (--sd: from the SD card's\n\
    \                                       image; --console: stdio on the board's\n\
    \                                       screen and keyboard); print global slot N\n\
    \  zinc image PROG.byte IMAGE           write PROG.byte's SD card boot image\n\
    \  zinc ping                            check that the board answers\n\
    \  zinc status                          the board's state\n";
  Stdlib.exit 2
;;

let () =
  match List.tl_exn (Array.to_list (Sys.get_argv ())) with
  | [ "ping" ] -> ping ()
  | [ "status" ] -> status ()
  | [ "type"; text ] ->
    (* \n \t \b \\ and \NNN (decimal); everything else as it is *)
    let b = Buffer.create (String.length text) in
    let n = String.length text in
    let rec go i =
      if i < n
      then
        if Char.equal text.[i] '\\' && i + 1 < n
        then (
          match text.[i + 1] with
          | 'n' -> Buffer.add_char b '\n'; go (i + 2)
          | 't' -> Buffer.add_char b '\t'; go (i + 2)
          | 'b' -> Buffer.add_char b '\b'; go (i + 2)
          | '0' .. '9' when i + 3 < n ->
            Buffer.add_char b (Char.of_int_exn (Int.of_string (String.sub text ~pos:(i + 1) ~len:3)));
            go (i + 4)
          | c -> Buffer.add_char b c; go (i + 2))
        else (
          Buffer.add_char b text.[i];
          go (i + 1))
    in
    go 0;
    type_keys (Buffer.contents b)
  | [ "interrupt" ] -> with_board (fun link _ -> link.send Protocol.interrupt)
  | [ "peek"; address; count ] ->
    with_board (fun link _ ->
      let address = Int.of_string address in
      Array.iteri (Protocol.peek_block link address ~count:(Int.of_string count)) ~f:(fun k w ->
        Stdio.printf "%d: %#x\n" (address + k) w))
  | [ "last-call" ] ->
    with_board (fun link _ ->
      let r = Protocol.query link (Protocol.packet 'U' ~address:0 ~data:0) ~bytes:8 in
      Stdio.printf
        "the last firmware call: stub %#x, returning to %#x\n"
        (Protocol.get_be32 r 0)
        (Protocol.get_be32 r 4))
  | [ "hold"; on ] -> with_board (fun link _ -> link.send (Protocol.hold_standalone (String.equal on "1")))
  | [ "sd-load-early" ] -> sd_load_early ()
  | [ "image"; byte; out ] ->
    Stdio.Out_channel.write_all out ~data:(Protocol.sd_image (build ~layout:Layout.ddr byte))
  | "run" :: byte :: rest ->
    let from_sd = List.mem rest "--sd" ~equal:String.equal in
    let console = List.mem rest "--console" ~equal:String.equal in
    let rec globals = function
      | [] -> []
      | ("--sd" | "--console") :: rest -> globals rest
      | ("-g" | "--global") :: n :: rest -> Int.of_string n :: globals rest
      | _ -> usage ()
    in
    let globals = globals rest in
    Stdlib.exit (run ~from_sd ~console byte globals)
  | _ -> usage ()
;;
