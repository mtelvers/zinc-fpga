(* Bring up the Nexys A7's DDR2 through LiteDRAM's control registers, as
   LiteX's BIOS does from its CPU (liblitedram/sdram.c): the DDR2
   initialisation sequence through the DFII registers, then read leveling,
   then hand control to the controller. Register accesses are the boards'
   'W' (write, answered "k") and 'Q' (read) packets: both the ddr_test
   bitstream and the DDR2 board answer them.

   Register addresses are from ddr/build/csr.csv; the initialisation sequence
   from ddr/build/software/include/generated/sdram_phy.h. *)

open! Base

open Zinc_isa.Litedram

let packet c ~address ~data = Protocol.packet c ~address ~data

let write link a v =
  link.Protocol.send (packet 'W' ~address:a ~data:v);
  let r = link.receive 1 in
  if not (String.equal r "k") then Printf.failwithf "write 0x%x: bad reply %S" a r ()
;;

let read link a = Protocol.get_be32 (Protocol.query link (packet 'Q' ~address:a ~data:0) ~bytes:4) 0

let issue link p ~a ~ba cmd =
  write link (address p) a;
  write link (baddress p) ba;
  write link (command p) cmd;
  write link (command_issue p) 1
;;


let steps ~sleep_ms link =
  List.iter ~f:(function
    | Write (a, v) -> write link a v
    | Wait_ms n -> sleep_ms n)
;;

(* Write a random burst to column 0 of the open row and read it back:
   which of the 8 bytes (4 per phase) came back right. *)
let check_burst link rng =
  let words = List.init 2 ~f:(fun _ -> Random.State.bits rng land 0xFFFF_FFFF) in
  List.iteri words ~f:(fun p w -> write link (wrdata p) w);
  steps ~sleep_ms:ignore link burst_write;
  steps ~sleep_ms:ignore link burst_read;
  let got = List.init 2 ~f:(fun p -> read link (rddata p)) in
  Array.init 8 ~f:(fun k ->
    let p = k / 4
    and shift = 8 * (k % 4) in
    let byte l = (List.nth_exn l p lsr shift) land 0xFF in
    byte words = byte got)
;;

(* The longest run of passing delays: (start, length). *)
let best_window passes =
  let best = ref (0, 0) in
  let start = ref 0 in
  Array.iteri passes ~f:(fun d ok ->
    if not ok
    then start := d + 1
    else if d - !start + 1 > snd !best
    then best := !start, d - !start + 1);
  !best
;;

(* Read leveling: for every bitslip and delay (both lanes at once), test a
   few bursts; then give each lane the bitslip with the widest window of
   working delays, and the delay in the middle of it. Byte k of a burst
   belongs to lane k mod 2 (16-bit beats, low byte lane 0). *)
let read_leveling ?(verbose = true) link =
  let rng = Random.State.make [| 42 |] in
  steps ~sleep_ms:ignore link leveling_start;
  let results =
    Array.init bitslips ~f:(fun b ->
      if b > 0 then write link rdly_dq_bitslip 1;
      write link rdly_dq_rst 1;
      Array.init delays ~f:(fun d ->
        if d > 0 then write link rdly_dq_inc 1;
        let bursts = List.init 3 ~f:(fun _ -> check_burst link rng) in
        Array.init modules ~f:(fun m ->
          List.for_all bursts ~f:(fun ok ->
            Array.for_alli ok ~f:(fun k pass -> k % 2 <> m || pass)))))
  in
  (* Base's List.map evaluates in order; List.init would do lane 1 first. *)
  let chosen =
    List.range 0 modules
    |> List.map ~f:(fun m ->
      if verbose then Stdio.printf "lane %d:\n" m;
      let windows =
        Array.mapi results ~f:(fun b row ->
          let passes = Array.map row ~f:(fun lanes -> lanes.(m)) in
          if verbose
          then
            Stdio.printf
            "  bitslip %d: %s\n"
            b
            (String.of_array (Array.map passes ~f:(fun ok -> if ok then '1' else '0')));
          best_window passes)
      in
      let b, (start, len) =
        Array.foldi windows ~init:(0, (0, 0)) ~f:(fun b ((_, (_, best_len)) as acc) w ->
          if snd w > best_len then b, w else acc)
      in
      if len = 0 then Printf.failwithf "lane %d: no working bitslip and delay" m ();
      let d = start + (len / 2) in
      if verbose
      then
        Stdio.printf "  -> bitslip %d, delay %d (window %d..%d)\n%!" b d start (start + len - 1);
      m, b, d)
  in
  List.iter chosen ~f:(fun (m, b, d) ->
    write link dly_sel (1 lsl m);
    write link rdly_dq_bitslip_rst 1;
    for _ = 1 to b do
      write link rdly_dq_bitslip 1
    done;
    write link rdly_dq_rst 1;
    for _ = 1 to d do
      write link rdly_dq_inc 1
    done);
  ()
;;

(* The whole bring-up. [sleep_ms] waits (the host library has no Unix). *)
let run ?verbose ~sleep_ms link =
  steps ~sleep_ms link start;
  read_leveling ?verbose link;
  steps ~sleep_ms link finish
;;
