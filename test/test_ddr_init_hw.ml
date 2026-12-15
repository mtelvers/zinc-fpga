open! Base
open Hardcaml
open Zinc_fpga
open Zinc_host
module L = Zinc_isa.Litedram

(* LiteDRAM's control registers as far as the bring-up sees them: each lane
   has a bitslip and a delay, and a read burst comes back intact for a lane
   only inside its window. *)
module Model = struct
  type t =
    { mutable sel : int
    ; slip : int array
    ; delay : int array
    ; wrdata : int array
    ; rddata : int array
    ; command : int array
    ; log : (char * int * int) Queue.t
    }

  let create () =
    { sel = 0
    ; slip = [| 0; 0 |]
    ; delay = [| 0; 0 |]
    ; wrdata = [| 0; 0 |]
    ; rddata = [| 0; 0 |]
    ; command = [| 0; 0 |]
    ; log = Queue.create ()
    }
  ;;

  let good lane ~slip ~delay =
    match lane with
    | 0 -> (slip = 3 && delay >= 10 && delay <= 20) || (slip = 2 && delay <= 5)
    | _ -> slip = 5 && delay >= 8 && delay <= 29
  ;;

  let lanes t f = List.iter [ 0; 1 ] ~f:(fun m -> if t.sel land (1 lsl m) <> 0 then f m)

  let write t a v =
    Queue.enqueue t.log ('W', a, v);
    if a = L.dly_sel
    then t.sel <- v
    else if a = L.rdly_dq_bitslip_rst
    then lanes t (fun m -> t.slip.(m) <- 0)
    else if a = L.rdly_dq_bitslip
    then lanes t (fun m -> t.slip.(m) <- (t.slip.(m) + 1) % 8)
    else if a = L.rdly_dq_rst
    then lanes t (fun m -> t.delay.(m) <- 0)
    else if a = L.rdly_dq_inc
    then lanes t (fun m -> t.delay.(m) <- t.delay.(m) + 1)
    else
      List.iter [ 0; 1 ] ~f:(fun p ->
        if a = L.wrdata p then t.wrdata.(p) <- v;
        if a = L.command p then t.command.(p) <- v;
        if a = L.command_issue p && t.command.(p) land L.cmd_rddata <> 0
        then
          (* A read burst: each phase's word, a lane's bytes spoiled outside
             its window. *)
          Array.iteri t.wrdata ~f:(fun q w ->
            let spoil = ref 0 in
            List.iter [ 0; 1 ] ~f:(fun m ->
              if not (good m ~slip:t.slip.(m) ~delay:t.delay.(m))
              then spoil := !spoil lor (0xFF lsl (8 * m)) lor (0xFF lsl (8 * (m + 2))));
            t.rddata.(q) <- w lxor !spoil))
  ;;

  let read t a =
    Queue.enqueue t.log ('R', a, 0);
    if a = L.rddata 0 then t.rddata.(0) else if a = L.rddata 1 then t.rddata.(1) else 0
  ;;
end

module Sim_i = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; i : 'a Ddr_init_hw.I.t [@rtlprefix "i_"]
    }
  [@@deriving hardcaml]
end

module Sim = Cyclesim.With_interface (Sim_i) (Ddr_init_hw.O)

(* The operations, with the test data (which differs) left out. *)
let ops log =
  Queue.to_list log
  |> List.map ~f:(fun (k, a, v) -> if a = L.wrdata 0 || a = L.wrdata 1 then k, a, -1 else k, a, v)
;;

let%expect_test "ddr_init_hw: the host's bring-up, and the same choices" =
  (* The host's, against the model. *)
  let host = Model.create () in
  let pending = Queue.create () in
  let link =
    { Protocol.send =
        (fun p ->
          let c = p.[0] in
          let be o = Protocol.get_be32 p o in
          match c with
          | 'W' ->
            Model.write host (be 1) (be 5);
            Queue.enqueue pending "k"
          | 'Q' ->
            let v = Model.read host (be 1) in
            Queue.enqueue
              pending
              (String.init 4 ~f:(fun n -> Char.of_int_exn ((v lsr (8 * (3 - n))) land 0xFF)))
          | _ -> failwith "unexpected packet")
    ; receive = (fun _ -> Queue.dequeue_exn pending)
    ; resync = (fun () -> ())
    }
  in
  Ddr_init.run ~verbose:false ~sleep_ms:ignore link;
  (* The board's. *)
  let board = Model.create () in
  let sim =
    Sim.create (fun (i : _ Sim_i.t) -> Ddr_init_hw.create ~cycles_per_ms:10 ~clock:i.clock ~clear:i.clear i.i)
  in
  let i = (Cyclesim.inputs sim).i
  and o = Cyclesim.outputs sim in
  let busy = ref 0 in
  let cycles = ref 0 in
  i.abort := Bits.gnd;
  i.start := Bits.vdd;
  Cyclesim.cycle sim;
  i.start := Bits.gnd;
  while (not (Bits.to_bool !(o.finished))) && !cycles < 5_000_000 do
    i.csr_done := Bits.gnd;
    if !busy > 0
    then (
      Int.decr busy;
      if !busy = 0 then i.csr_done := Bits.vdd);
    if Bits.to_bool !(o.csr_start)
    then (
      let a = Bits.to_int !(o.csr_addr) in
      if Bits.to_bool !(o.csr_we)
      then Model.write board a (Bits.to_int !(o.csr_wdata))
      else i.csr_rdata := Bits.of_int ~width:32 (Model.read board a);
      busy := 3);
    Cyclesim.cycle sim;
    Int.incr cycles
  done;
  let r = Bits.to_int !(o.result) in
  Stdio.printf
    "finished %b after %d cycles; failed %b; lane 0: bitslip %d, delay %d; lane 1: bitslip %d, delay %d\n"
    (Bits.to_bool !(o.finished))
    !cycles
    (r lsr 31 = 1)
    (r land 7)
    ((r lsr 8) land 31)
    ((r lsr 16) land 7)
    ((r lsr 24) land 31);
  let h = ops host.log
  and b = ops board.log in
  Stdio.printf
    "operations: host %d, board %d, %s\n"
    (List.length h)
    (List.length b)
    (if List.equal Poly.equal h b then "the same" else "DIFFERENT");
  (match List.zip h b with
   | Ok pairs ->
     (match List.findi pairs ~f:(fun _ (x, y) -> not (Poly.equal x y)) with
      | Some (n, ((k, a, v), (k', a', v'))) ->
        Stdio.printf "first difference at %d: host %c %#x %#x, board %c %#x %#x\n" n k a v k' a' v'
      | None -> ())
   | Unequal_lengths -> ());
  Stdio.printf
    "the model's lanes at the end: bitslips %d %d, delays %d %d\n"
    board.slip.(0)
    board.slip.(1)
    board.delay.(0)
    board.delay.(1);
  [%expect {|
    finished true after 40947 cycles; failed false; lane 0: bitslip 3, delay 15; lane 1: bitslip 5, delay 19
    operations: host 9592, board 9592, the same
    the model's lanes at the end: bitslips 3 5, delays 15 19
    |}]
;;
