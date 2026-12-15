open! Base
open Hardcaml
open Zinc_fpga

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; boot : 'a Sd_boot.I.t [@rtlprefix "boot_"]
    }
  [@@deriving hardcaml]
end

module Sim = Cyclesim.With_interface (I) (Sd_boot.O)

(* An image's header block: "ZINC" and the stream's length. *)
let header ?(magic = "ZINC") length =
  magic
  ^ String.init 4 ~f:(fun n -> Char.of_int_exn ((length lsr (8 * (3 - n))) land 0xFF))
  ^ String.make 504 '\000'
;;

(* Run the loader against a card with [disk]; [full] says, by cycle, when
   the board can't take a byte. *)
let load ?(full = fun _ -> false) disk =
  let sim =
    Sim.create (fun (i : _ I.t) ->
      Sd_boot.create ~slow_half:4 ~acmd41_tries:100 ~clock:i.clock ~clear:i.clear i.boot)
  in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs sim in
  let card = Sd_card.create disk in
  let got = Buffer.create 1024 in
  let cycles = ref 0 in
  let cycle () =
    i.boot.miso
    := Bits.of_bool
         (Sd_card.step
            card
            ~sck:(Bits.to_bool !(o.sck))
            ~mosi:(Bits.to_bool !(o.mosi))
            ~cs_n:(Bits.to_bool !(o.cs_n)));
    i.boot.full := Bits.of_bool (full !cycles);
    Cyclesim.cycle sim;
    Int.incr cycles;
    if Bits.to_bool !(o.valid) then Buffer.add_char got (Char.of_int_exn (Bits.to_int !(o.byte)))
  in
  i.boot.start := Bits.vdd;
  cycle ();
  i.boot.start := Bits.gnd;
  while (not (Bits.to_bool !(o.finished))) && !cycles < 2_000_000 do
    cycle ()
  done;
  ( Bits.to_int !(o.error)
  , Buffer.contents got
  , card.reads
  , Bits.to_bool !(o.active)
  , Bits.to_bool !(o.cs_n) )
;;

let%expect_test "sd_boot: the image's stream, through the partition table and header" =
  let stream = String.init 1500 ~f:(fun n -> Char.of_int_exn ((n * 7) land 0xFF)) in
  let image = header 1500 ^ stream ^ String.make (512 * 3 - 1500) '\000' in
  let disk = Sd_card.disk ~first:100 (Sd_card.image_blocks ~first:100 image) in
  (* The board is busy now and then. *)
  let error, got, reads, active, cs_n = load ~full:(fun c -> c % 5000 < 1000) disk in
  Stdio.printf
    "error %d, %d bytes, %s; %d blocks read; active %b, deselected %b\n"
    error
    (String.length got)
    (if String.equal got stream then "the stream" else "NOT the stream")
    reads
    active
    cs_n;
  [%expect {| error 0, 1500 bytes, the stream; 5 blocks read; active false, deselected true |}]
;;

let%expect_test "sd_boot: no 0xDA partition, no header" =
  let disk = Sd_card.disk ~kind:0x83 [] in
  let error, got, _, _, _ = load disk in
  Stdio.printf "no partition: error %d, %d bytes\n" error (String.length got);
  let disk = Sd_card.disk ~first:100 [ 100, header ~magic:"ZINQ" 10 ] in
  let error, got, _, _, _ = load disk in
  Stdio.printf "bad header: error %d, %d bytes\n" error (String.length got);
  [%expect {|
    no partition: error 7, 0 bytes
    bad header: error 8, 0 bytes
    |}]
;;
