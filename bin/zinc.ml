(* zinc: run OCaml bytecode on the ZINC core on the Nexys A7.

     zinc run prog.byte [--global N]...
     zinc ping

   The board's UART is reached by running a command that copies stdin to the
   serial port and the serial port to stdout. By default that is socat on the
   Raspberry Pi the board is plugged into; set ZINC_SERIAL to override it, e.g.
   ZINC_SERIAL='socat - /dev/ttyUSB1,b2000000,raw,echo=0' for a local board. *)

open! Base
open Zinc_isa
open Zinc_host

let default_serial =
  "ssh -p 50022 mtelvers@localhost socat - \
   /dev/serial/by-id/usb-Digilent_Digilent_USB_Device_210292BD7B95-if01-port0,b2000000,raw,echo=0"
;;

(* A [Protocol.link] over a child process's stdin and stdout, with a timeout
   on every read so a silent board is an error rather than a hang. *)
let serial_link command =
  let timeout = ref 5.0 in
  let to_child_r, to_child_w = Unix.pipe ~cloexec:true () in
  let from_child_r, from_child_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process "/bin/sh" [| "/bin/sh"; "-c"; command |] to_child_r from_child_w Unix.stderr
  in
  Unix.close to_child_r;
  Unix.close from_child_w;
  let send s =
    let b = Bytes.of_string s in
    let rec loop pos =
      if pos < Bytes.length b
      then loop (pos + Unix.write to_child_w b pos (Bytes.length b - pos))
    in
    loop 0
  in
  let receive n =
    let b = Bytes.create n in
    let rec loop pos =
      if pos < n
      then (
        match Unix.select [ from_child_r ] [] [] !timeout with
        | [], _, _ -> raise Protocol.Timeout
        | _ ->
          let got = Unix.read from_child_r b pos (n - pos) in
          if got = 0 then failwith "serial link closed";
          loop (pos + got))
    in
    loop 0;
    Bytes.to_string b
  in
  (* The board drops a partial packet after 0.1 s without a byte. *)
  let resync () =
    Unix.sleepf 0.25;
    let scratch = Bytes.create 4096 in
    let rec drain () =
      match Unix.select [ from_child_r ] [] [] 0.05 with
      | [], _, _ -> ()
      | _ -> if Unix.read from_child_r scratch 0 4096 > 0 then drain ()
    in
    drain ()
  in
  let close () =
    Unix.close to_child_w;
    Unix.close from_child_r;
    ignore (Unix.waitpid [] pid : int * Unix.process_status)
  in
  { Protocol.send; receive; resync }, close, timeout
;;

let with_board f =
  let command = Option.value (Sys.getenv "ZINC_SERIAL") ~default:default_serial in
  let link, close, timeout = serial_link command in
  Exn.protect ~f:(fun () -> f link timeout) ~finally:close
;;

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

(* Exit statuses for what the core can't do yet (the program's own statuses
   and 2 for an uncaught exception pass through unchanged). *)
module Exit_status = struct
  let unimplemented_opcode = 120
  let unsupported_primitive = 121
end

(* ZINC_DEBUG=1: log every host call. *)
let debug = match Sys.getenv "ZINC_DEBUG" with None | Some "" -> false | Some _ -> true

let run byte globals =
  let image = Image.create (Bytecode_exe.read byte) in
  with_board (fun link timeout ->
    connect link;
    link.send Protocol.reset_core;
    let t0 = Unix.gettimeofday () in
    Protocol.load link image;
    (* Everything just sent has to cross the serial line before the board can
       answer: allow for it (9 bytes per word, 10 bits per byte). *)
    let words = Array.length image.code + List.length image.data in
    timeout := 5.0 +. (Float.of_int (words * 9 * 10) /. 2_000_000.);
    if not (Protocol.ping link) then failwith "board didn't answer after loading";
    timeout := 5.0;
    (* Program output goes straight to our stdout and stderr. *)
    let output =
      { Host_calls.write =
          (fun ~fd s -> Stdio.Out_channel.output_string (if fd = 2 then Stdio.stderr else Stdio.stdout) s)
      ; flush = (fun ~fd -> Stdio.Out_channel.flush (if fd = 2 then Stdio.stderr else Stdio.stdout))
      }
    in

    let host_calls = ref 0 in
    link.send Protocol.go;
    (* Run until the core stops, or the program calls exit. *)
    let rec wait () =
      let s = Protocol.status link in
      if s.host_call
      then (
        Int.incr host_calls;
        (* A fresh cache for each call: the core changes memory in between. *)
        let read_word, write_word = Protocol.cached_memory link in
        if debug
        then
          Stdio.eprintf
            "[zinc] host call %s at pc %d: accu %#x sp %d heap %d reserved %d\n%!"
            (Option.value
               (List.Assoc.find image.primitive_at s.pc ~equal:Int.equal)
               ~default:"?")
            s.pc
            s.accu
            s.sp
            s.heap
            s.host_reserved;
        let memory = { Host_calls.read_word; write_word } in
        let result, heap =
          try
          Host_calls.handle
            ~image
            ~memory
            ~output
            ~globals:s.globals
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
        match result with
        | Return result ->
          link.send (Protocol.host_continue ~result ~heap);
          wait ()
        | Raise exn ->
          link.send (Protocol.host_raise ~exn ~heap);
          wait ()
        | Retry words ->
          link.send (Protocol.host_retry ~words);
          wait ()
        | Exit code -> s, Some code)
      else if s.running
      then wait ()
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
            let read_word, write_word = Protocol.cached_memory link in
            let exn =
              Host_calls.format_exception
                ~memory:{ Host_calls.read_word; write_word }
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
    match wait () with
    | s, exit_code -> finish s exit_code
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

let usage () =
  Stdio.eprintf
    "usage:\n\
    \  zinc run PROG.byte [-g N]...   load and run; print global slot N afterwards\n\
    \  zinc ping                      check that the board answers\n";
  Stdlib.exit 2
;;

let () =
  match List.tl_exn (Array.to_list (Sys.get_argv ())) with
  | [ "ping" ] -> ping ()
  | "run" :: byte :: rest ->
    let rec globals = function
      | [] -> []
      | ("-g" | "--global") :: n :: rest -> Int.of_string n :: globals rest
      | _ -> usage ()
    in
    let globals = globals rest in
    Stdlib.exit (run byte globals)
  | _ -> usage ()
;;
