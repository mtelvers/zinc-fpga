(* ddrtest: bring up the Nexys A7's DDR2 through the ddr_test bitstream
   (src/ddr_test.ml), doing from the host what LiteX's BIOS does from its
   CPU (liblitedram/sdram.c): the DDR2 initialisation sequence through the
   DFII registers, read leveling, then a memory test through the controller.

     ddrtest [WORDS]     test WORDS 64-bit words (default 4096)

   Register addresses are from ddr/build/csr.csv; the initialisation sequence
   from ddr/build/software/include/generated/sdram_phy.h. *)

open! Base
open Zinc_host

(* Control registers (byte addresses). *)
let init_done = 0x0000
let phy_rst = 0x0800
let dly_sel = 0x0804
let rdly_dq_rst = 0x0814
let rdly_dq_inc = 0x0818
let rdly_dq_bitslip_rst = 0x081c
let rdly_dq_bitslip = 0x0820
let rdphase = 0x082c
let wrphase = 0x0830
let dfii_control = 0x1000

(* DFII phase p's registers. *)
let pi p n = 0x1004 + (p * 0x18) + (n * 4)
let command p = pi p 0
let command_issue p = pi p 1
let address p = pi p 2
let baddress p = pi p 3
let wrdata p = pi p 4
let rddata p = pi p 5

(* DFII control and command bits. *)
let sel = 0x01
let cke = 0x02
let odt = 0x04
let reset_n = 0x08
let cs = 0x01
let we = 0x02
let cas = 0x04
let ras = 0x08
let cmd_wrdata = 0x10
let cmd_rddata = 0x20

(* From sdram_phy.h: reads on phase 1, writes on phase 0; 32 delay taps
   and 8 bitslips; two byte lanes (modules). *)
let rd_phase = 1
let wr_phase = 0
let delays = 32
let bitslips = 8
let modules = 2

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

let sleep_ms n = Unix.sleepf (Float.of_int n /. 1000.)

(* init_sequence() from sdram_phy.h; cdelay()s become sleeps. *)
let init_sequence link =
  let mrs = ras lor cas lor we lor cs in
  write link (address 0) 0;
  write link (baddress 0) 0;
  write link dfii_control (cke lor odt lor reset_n);
  sleep_ms 10;
  issue link 0 ~a:0x400 ~ba:0 (ras lor we lor cs) (* precharge all *);
  issue link 0 ~a:0 ~ba:3 mrs (* EMR3 *);
  issue link 0 ~a:0 ~ba:2 mrs (* EMR2 *);
  issue link 0 ~a:0 ~ba:1 mrs (* EMR *);
  issue link 0 ~a:0x532 ~ba:0 mrs (* MR: reset DLL, CL=3, BL=4 *);
  sleep_ms 1;
  issue link 0 ~a:0x400 ~ba:0 (ras lor we lor cs);
  issue link 0 ~a:0 ~ba:0 (ras lor cas lor cs) (* auto refresh *);
  issue link 0 ~a:0 ~ba:0 (ras lor cas lor cs);
  issue link 0 ~a:0x432 ~ba:0 mrs (* MR: CL=3, BL=4 *);
  sleep_ms 1;
  issue link 0 ~a:0x380 ~ba:1 mrs (* EMR: OCD default *);
  issue link 0 ~a:0 ~ba:1 mrs (* EMR: OCD exit *)
;;

(* Write a random burst to column 0 of the open row and read it back:
   which of the 8 bytes (4 per phase) came back right. *)
let check_burst link rng =
  let words = List.init 2 ~f:(fun _ -> Random.State.bits rng land 0xFFFF_FFFF) in
  List.iteri words ~f:(fun p w -> write link (wrdata p) w);
  issue link wr_phase ~a:0 ~ba:0 (cas lor we lor cs lor cmd_wrdata);
  issue link rd_phase ~a:0 ~ba:0 (cas lor cs lor cmd_rddata);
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
let read_leveling link =
  let rng = Random.State.make [| 42 |] in
  issue link 0 ~a:0 ~ba:0 (ras lor cs) (* activate bank 0, row 0 *);
  write link dly_sel ((1 lsl modules) - 1);
  write link rdly_dq_bitslip_rst 1;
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
      Stdio.printf "lane %d:\n" m;
      let windows =
        Array.mapi results ~f:(fun b row ->
          let passes = Array.map row ~f:(fun lanes -> lanes.(m)) in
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
  write link dly_sel 0;
  issue link 0 ~a:0x400 ~ba:0 (ras lor we lor cs) (* precharge all *)
;;

(* Through the controller's native port: 64-bit words. *)
let dram_write link addr (hi, lo) =
  link.Protocol.send (packet 'L' ~address:0 ~data:lo);
  link.send (packet 'H' ~address:0 ~data:hi);
  link.send (packet 'A' ~address:addr ~data:0);
  let r = link.receive 1 in
  if not (String.equal r "k") then Printf.failwithf "DRAM write 0x%x: bad reply %S" addr r ()
;;

let dram_read link addr =
  let r = Protocol.query link (packet 'E' ~address:addr ~data:0) ~bytes:8 in
  Protocol.get_be32 r 0, Protocol.get_be32 r 4
;;

let memtest link ~words =
  (* Spread over the whole 128 MiB (2^24 words): a stride coprime to it. *)
  let addr i = i * 0x2F5 land 0xFF_FFFF in
  let value i = (i * 0x9E37_79B1) land 0xFFFF_FFFF, (i * 0x85EB_CA6B + 0x1234_5678) land 0xFFFF_FFFF in
  let t0 = Unix.gettimeofday () in
  for i = 0 to words - 1 do
    dram_write link (addr i) (value i)
  done;
  let errors = ref 0 in
  for i = 0 to words - 1 do
    let got = dram_read link (addr i) in
    if not ([%equal: int * int] got (value i))
    then (
      if !errors < 10
      then (
        let (wh, wl), (gh, gl) = value i, got in
        Stdio.printf "  word 0x%06x: wrote %08x%08x, read %08x%08x\n" (addr i) wh wl gh gl);
      Int.incr errors)
  done;
  Stdio.printf
    "memtest: %d words written and read back, %d errors (%.1fs)\n"
    words
    !errors
    (Unix.gettimeofday () -. t0);
  !errors
;;

let () =
  let words =
    match Sys.get_argv () with
    | [| _ |] -> 4096
    | [| _; n |] -> Int.of_string n
    | _ -> failwith "usage: ddrtest [WORDS]"
  in
  Serial.with_board (fun link _timeout ->
    let ping = Protocol.query link (packet 'P' ~address:0 ~data:0) ~bytes:4 in
    if not (String.equal ping "DDR2") then Printf.failwithf "not the ddr_test bitstream: %S" ping ();
    let status () = Char.to_int (Protocol.query link (packet 'S' ~address:0 ~data:0) ~bytes:1).[0] in
    Stdio.printf "status: 0x%x (bit 2: PLL locked)\n%!" (status ());
    write link rdphase rd_phase;
    write link wrphase wr_phase;
    write link dfii_control (cke lor odt lor reset_n) (* software control *);
    write link phy_rst 1;
    sleep_ms 1;
    write link phy_rst 0;
    init_sequence link;
    read_leveling link;
    write link dfii_control (sel lor cke lor odt lor reset_n) (* hardware control *);
    write link init_done 1;
    Stdio.printf "status: 0x%x (bit 0: init done)\n%!" (status ());
    let errors = memtest link ~words in
    if errors > 0 then Stdlib.exit 1)
;;
