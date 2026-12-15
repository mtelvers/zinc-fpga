open! Base
open Hardcaml
open Zinc_isa
open Zinc_fpga

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; io : 'a Io_port.t [@rtlprefix "io_"]
    ; eth : 'a Ethernet.I.t [@rtlprefix "eth_"]
    }
  [@@deriving hardcaml]
end

module Sim = Cyclesim.With_interface (I) (Ethernet.O)

(* The MAC with its output wired to its input: what it sends, it should
   receive, with a good FCS. *)
let create () =
  let sim =
    Sim.create (fun (i : _ I.t) -> Ethernet.create ~clock:i.clock ~clear:i.clear i.io i.eth)
  in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs sim in
  (* [corrupt_at]: flip a bit of the nth dibit received from now. *)
  let corrupt_at = ref None in
  let sent = Buffer.create 100 in
  let cycle () =
    i.eth.crs_dv := !(o.tx_en);
    let d = Bits.to_int !(o.txd) in
    let d =
      match !corrupt_at with
      | Some 0 when Bits.to_bool !(o.tx_en) ->
        corrupt_at := None;
        d lxor 1
      | Some k when Bits.to_bool !(o.tx_en) ->
        corrupt_at := Some (k - 1);
        d
      | _ -> d
    in
    i.eth.rxd := Bits.of_int ~width:2 d;
    if Bits.to_bool !(o.tx_en) then Buffer.add_char sent (Char.of_int_exn (Bits.to_int !(o.txd)));
    Cyclesim.cycle sim
  in
  let write addr v =
    i.io.addr := Bits.of_int ~width:16 addr;
    i.io.wdata := Bits.of_int ~width:32 v;
    i.io.we := Bits.vdd;
    cycle ();
    i.io.we := Bits.gnd
  in
  let read addr =
    i.io.addr := Bits.of_int ~width:16 addr;
    i.io.re := Bits.vdd;
    cycle ();
    i.io.re := Bits.gnd;
    cycle ();
    Bits.to_int !(o.rdata)
  in
  cycle, write, read, sent, corrupt_at
;;

let send ~cycle ~write ~read frame =
  String.iter frame ~f:(fun c -> write Io_map.eth_tx_data (Char.to_int c));
  write Io_map.eth_tx (String.length frame);
  while read Io_map.eth_tx = 1 do
    cycle ()
  done
;;

let receive ~read =
  match read Io_map.eth_rx with
  | 0 -> None
  | v ->
    let n = v land 0xFFFF in
    let s = String.init n ~f:(fun _ -> Char.of_int_exn (read Io_map.eth_rx_data)) in
    Some s
;;

let show_counts ~read =
  Stdio.printf
    "received %d, bad FCS %d, dropped %d\n"
    (read Io_map.eth_received)
    (read Io_map.eth_bad_fcs)
    (read Io_map.eth_dropped)
;;

let frame n =
  (* Broadcast, from 02:00:5a:1c:00:01, EtherType 0x88b5 (experimental). *)
  "\xff\xff\xff\xff\xff\xff\x02\x00\x5a\x1c\x00\x01\x88\xb5"
  ^ String.init n ~f:(fun k -> Char.of_int_exn (k land 0xFF))
;;

let%expect_test "ethernet: frames sent come back with a good FCS, short ones padded" =
  let cycle, write, read, sent, _ = create () in
  let check payload =
    let f = frame payload in
    Buffer.clear sent;
    send ~cycle ~write ~read f;
    for _ = 1 to 10 do
      cycle ()
    done;
    let dibits = Buffer.length sent in
    match receive ~read with
    | None -> Stdio.printf "%d bytes: nothing received\n" (String.length f)
    | Some r ->
      write Io_map.eth_rx 0;
      let expected = if String.length f < 60 then f ^ String.make (60 - String.length f) '\000' else f in
      Stdio.printf
        "%d bytes sent (%d on the wire with preamble and FCS): %d back, %s\n"
        (String.length f)
        (dibits / 4)
        (String.length r)
        (if String.equal r expected then "the same" else "DIFFERENT")
  in
  List.iter [ 1; 46; 100; 1486 ] ~f:check;
  show_counts ~read;
  Stdio.printf "waiting: %d\n" (read Io_map.eth_rx);
  [%expect {|
    15 bytes sent (72 on the wire with preamble and FCS): 60 back, the same
    60 bytes sent (72 on the wire with preamble and FCS): 60 back, the same
    114 bytes sent (126 on the wire with preamble and FCS): 114 back, the same
    1500 bytes sent (1512 on the wire with preamble and FCS): 1500 back, the same
    received 4, bad FCS 0, dropped 0
    waiting: 0
    |}]
;;

let%expect_test "ethernet: a corrupted frame is counted and not kept; full slots drop" =
  let cycle, write, read, _sent, corrupt_at = create () in
  (* Corrupt one dibit in the middle of the next frame. *)
  corrupt_at := Some 100;
  send ~cycle ~write ~read (frame 50);
  for _ = 1 to 10 do
    cycle ()
  done;
  show_counts ~read;
  (* One more frame than there are slots: the last is dropped. *)
  for k = 1 to Ethernet.slots + 1 do
    send ~cycle ~write ~read (frame (50 + k))
  done;
  for _ = 1 to 10 do
    cycle ()
  done;
  show_counts ~read;
  let rec drain () =
    match receive ~read with
    | None -> ()
    | Some r ->
      Stdio.printf "frame of %d bytes\n" (String.length r);
      write Io_map.eth_rx 0;
      drain ()
  in
  drain ();
  [%expect {|
    received 0, bad FCS 1, dropped 0
    received 8, bad FCS 1, dropped 1
    frame of 65 bytes
    frame of 66 bytes
    frame of 67 bytes
    frame of 68 bytes
    frame of 69 bytes
    frame of 70 bytes
    frame of 71 bytes
    frame of 72 bytes
    |}]
;;

let%expect_test "ethernet: the filter keeps frames to our address and broadcast" =
  let cycle, write, read, _sent, _ = create () in
  write Io_map.eth_mac0 0x0200;
  write Io_map.eth_mac1 0x5a1c;
  write Io_map.eth_mac2 0x0001;
  write Io_map.eth_filter 1;
  let to_ dst = dst ^ String.drop_prefix (frame 50) 6 in
  List.iter
    [ "to us", to_ "\x02\x00\x5a\x1c\x00\x01"
    ; "to someone else", to_ "\x02\x00\x5a\x1c\x00\x02"
    ; "multicast", to_ "\x01\x00\x5e\x00\x00\xfb"
    ; "broadcast", to_ "\xff\xff\xff\xff\xff\xff"
    ]
    ~f:(fun (what, f) ->
      send ~cycle ~write ~read f;
      for _ = 1 to 10 do
        cycle ()
      done;
      match receive ~read with
      | None -> Stdio.printf "%s: not kept\n" what
      | Some _ ->
        write Io_map.eth_rx 0;
        Stdio.printf "%s: kept\n" what);
  show_counts ~read;
  [%expect {|
    to us: kept
    to someone else: not kept
    multicast: not kept
    broadcast: kept
    received 2, bad FCS 0, dropped 0
    |}]
;;
