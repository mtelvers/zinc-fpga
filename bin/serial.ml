(* The board's UART, reached through a command that copies stdin to the
   serial port and the serial port to stdout (by default socat on the
   Raspberry Pi the board is plugged into; ZINC_SERIAL overrides it). Shared
   by zinc and ddrtest. *)

open! Base
open Zinc_host

(* A board plugged into this machine; tools/zinc-pi.sh runs zinc on the
   Raspberry Pi the board is on instead, with ZINC_SERIAL set. *)
let default_serial = "socat - /dev/ttyUSB1,b2000000,raw,echo=0"


(* A [Protocol.link] over a child process's stdin and stdout, with a timeout
   on every read so a silent board is an error rather than a hang. *)
(* Traffic, for ZINC_PROFILE. *)
let bytes_sent = ref 0
let bytes_received = ref 0

(* A Ctrl-C to forward to the board (set by a signal handler): sent while
   waiting for the board's answer, between packets, never inside one. *)
let interrupt_pending = ref false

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
    bytes_sent := !bytes_sent + String.length s;
    let b = Bytes.of_string s in
    let rec loop pos =
      if pos < Bytes.length b
      then (
        match Unix.write to_child_w b pos (Bytes.length b - pos) with
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop pos
        | n -> loop (pos + n))
    in
    loop 0
  in
  let receive n =
    bytes_received := !bytes_received + n;
    let b = Bytes.create n in
    let rec loop pos =
      if !interrupt_pending
      then (
        interrupt_pending := false;
        send Protocol.interrupt);
      if pos < n
      then (
        (* A signal (Ctrl-C, forwarded to the board) interrupts the wait:
           wait again. *)
        match Unix.select [ from_child_r ] [] [] !timeout with
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop pos
        | [], _, _ -> raise Protocol.Timeout
        | _ ->
          (match Unix.read from_child_r b pos (n - pos) with
           | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop pos
           | 0 -> failwith "serial link closed"
           | got -> loop (pos + got)))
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

