(* The host side of the board's UART protocol (see Zinc_fpga.Board).

   Everything here works over an abstract [link], so the same code drives the
   simulated board in the tests and the real board over the serial port. *)

open! Base
open Zinc_fpga

type link =
  { send : string -> unit
  ; receive : int -> string (* exactly n bytes, or raise *)
  }

type register =
  | Sp
  | Heap
  | Env
  | Globals
  | Display
  | Host_heap

let register_index = function
  | Sp -> 0
  | Heap -> 1
  | Env -> 2
  | Globals -> 3
  | Display -> 4
  | Host_heap -> 5
;;

let be32 v =
  String.init 4 ~f:(fun n -> Char.of_int_exn ((v lsr (8 * (3 - n))) land 0xFF))
;;

let get_be32 s pos =
  (Char.to_int s.[pos] lsl 24)
  lor (Char.to_int s.[pos + 1] lsl 16)
  lor (Char.to_int s.[pos + 2] lsl 8)
  lor Char.to_int s.[pos + 3]
;;

let packet command ~address ~data =
  String.of_char command ^ be32 (address land Layout.mask32) ^ be32 (data land Layout.mask32)
;;

let write_code ~address word = packet 'C' ~address ~data:word
let write_data ~address word = packet 'D' ~address ~data:word
let set register v = packet 'R' ~address:(register_index register) ~data:v
let go = packet 'G' ~address:0 ~data:0

(* Finish a host call: set the heap pointer, then resume with [result]. *)
let host_continue ~result ~heap =
  set Host_heap heap ^ packet 'K' ~address:0 ~data:result
;;

(* Finish a host call by raising the exception [exn]. *)
let host_raise ~exn ~heap = set Host_heap heap ^ packet 'K' ~address:1 ~data:exn

(* Run the host call again with [words] of heap reserved. *)
let host_retry ~words = packet 'K' ~address:2 ~data:words

let ping link =
  link.send (packet 'P' ~address:0 ~data:0);
  String.equal (link.receive 4) "ZINC"
;;

let peek link address =
  link.send (packet 'M' ~address ~data:0);
  get_be32 (link.receive 4) 0
;;

type status =
  { running : bool
  ; halted : bool
  ; unimplemented : bool
  ; uncaught : bool
  ; out_of_memory : bool
  ; host_call : bool
  ; opcode : int
  ; pc : int
  ; accu : int
  ; steps : int
  ; cycles : int
  ; collections : int
  ; globals : int (* the global data block, wherever the collector put it *)
  ; sp : int
  ; heap : int
  ; host_reserved : int
  }
[@@deriving sexp_of]

let status link =
  link.send (packet 'S' ~address:0 ~data:0);
  let r = link.receive 38 in
  let flags = Char.to_int r.[0] in
  { running = flags land 1 <> 0
  ; halted = flags land 2 <> 0
  ; unimplemented = flags land 4 <> 0
  ; uncaught = flags land 8 <> 0
  ; out_of_memory = flags land 16 <> 0
  ; host_call = flags land 32 <> 0
  ; opcode = Char.to_int r.[1]
  ; pc = get_be32 r 2
  ; accu = get_be32 r 6
  ; steps = get_be32 r 10
  ; cycles = get_be32 r 14
  ; collections = get_be32 r 18
  ; globals = get_be32 r 22
  ; sp = get_be32 r 26
  ; heap = get_be32 r 30
  ; host_reserved = get_be32 r 34
  }
;;

(* Load an image into the board's memories and set the core's initial state.
   Packets are sent as one string so the link can stream them. *)
let load link (image : Image.t) =
  let code =
    List.mapi (Array.to_list image.code) ~f:(fun address w -> write_code ~address w)
  in
  let data = List.map image.data ~f:(fun (address, w) -> write_data ~address w) in
  let registers =
    [ set Sp Layout.stack_top
    ; set Heap image.heap
    ; set Env image.env
    ; set Globals image.globals
    ]
  in
  link.send (String.concat (code @ data @ registers))
;;

(* Start the core and poll until it stops. *)
let run ?(poll = Fn.id) link =
  link.send go;
  let rec wait () =
    let s = status link in
    if s.running
    then (
      poll ();
      wait ())
    else s
  in
  wait ()
;;
