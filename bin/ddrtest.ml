(* ddrtest: bring up the Nexys A7's DDR2 through the ddr_test bitstream
   (src/ddr_test.ml), doing from the host what LiteX's BIOS does from its
   CPU (liblitedram/sdram.c): the DDR2 initialisation sequence through the
   DFII registers, read leveling, then a memory test through the controller.

     ddrtest [WORDS]     test WORDS 64-bit words (default 4096)

   Register addresses are from ddr/build/csr.csv; the initialisation sequence
   from ddr/build/software/include/generated/sdram_phy.h. *)

open! Base
open Zinc_host
open Ddr_init

(* Through the controller's native port: 64-bit words. *)
let sleep_ms n = Unix.sleepf (Float.of_int n /. 1000.)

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
    Ddr_init.run ~sleep_ms link;
    Stdio.printf "status: 0x%x (bit 0: init done)\n%!" (status ());
    let errors = memtest link ~words in
    if errors > 0 then Stdlib.exit 1)
;;
