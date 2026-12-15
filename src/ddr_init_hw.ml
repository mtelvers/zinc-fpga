(* The DDR2's bring-up in hardware, so that the board needs no host for it:
   the same register writes and reads as host/ddr_init.ml (Litedram's
   [start], read leveling, [finish]), made through the board's port to
   LiteDRAM's control registers.

   The fixed parts are a table of operations run by a small engine; the
   leveling loops are the state machine below. For each of the 8 bitslips
   and 32 delays (both lanes at once), three bursts of pseudo-random data
   are written and read back; a lane passes where all its bytes came back.
   Each lane then gets the bitslip with the longest run of passing delays
   (the first such, as the host does) and the delay in its middle.

   [result] once [finished]: bit 31 set if a lane had no passing delay (and
   then the bring-up stops there); lane 0's bitslip and delay in bits 2-0
   and 12-8, lane 1's in 18-16 and 28-24. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { start : 'a
    ; abort : 'a (* stop, failed, and leave the port: the host is using it *)
    ; csr_done : 'a
    ; csr_rdata : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { csr_start : 'a
    ; csr_we : 'a
    ; csr_addr : 'a [@bits 32]
    ; csr_wdata : 'a [@bits 32]
    ; active : 'a (* the register port is ours *)
    ; finished : 'a
    ; result : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

(* The engine's operations. A write's data is a constant or the burst's
   pseudo-random words or the current lane's mask. *)
type source =
  | Const of int
  | Random_a
  | Random_b
  | Lane_mask

type op =
  | Write of int * source
  | Read of int * int (* address, into r0 or r1 *)
  | Wait of int (* cycles *)
  | End

let ms cycles_per_ms n = Wait (n * cycles_per_ms)

let of_steps cycles_per_ms =
  List.map ~f:(function
    | Zinc_isa.Litedram.Write (a, v) -> Write (a, Const v)
    | Wait_ms n -> ms cycles_per_ms n)
;;

(* The segments, each ending in [End]. *)
let segments ~cycles_per_ms =
  let module L = Zinc_isa.Litedram in
  let s = of_steps cycles_per_ms in
  [ `Start, s (L.start @ L.leveling_start) @ [ End ]
  ; `Bitslip, [ Write (L.rdly_dq_bitslip, Const 1); End ]
  ; `Delay_reset, [ Write (L.rdly_dq_rst, Const 1); End ]
  ; `Delay_inc, [ Write (L.rdly_dq_inc, Const 1); End ]
  ; ( `Burst
    , [ Write (L.wrdata 0, Random_a); Write (L.wrdata 1, Random_b) ]
      @ s L.burst_write
      @ s L.burst_read
      (* Phase 1's first, as the host reads them. *)
      @ [ Read (L.rddata 1, 1); Read (L.rddata 0, 0); End ] )
  ; `Lane, [ Write (L.dly_sel, Lane_mask); Write (L.rdly_dq_bitslip_rst, Const 1); End ]
  ; `Finish, s L.finish @ [ End ]
  ]
;;

module State = struct
  type t =
    | Idle
    | Exec
    | Exec_wait
    | Bitslip
    | Bitslip_reset
    | Delay
    | Judge
    | Scan
    | Choose
    | Apply_lane
    | Apply_bitslip
    | Apply_reset
    | Apply_delay
    | Finished
  [@@deriving compare, enumerate, sexp_of]
end

let create ?(cycles_per_ms = 50_000) ~clock ~clear (i : _ I.t) : _ O.t =
  let spec = Reg_spec.create ~clock ~clear () in
  let open Always in
  let sm = State_machine.create (module State) spec in
  let segments = segments ~cycles_per_ms in
  let ops = List.concat_map segments ~f:snd in
  let starts =
    List.folding_map segments ~init:0 ~f:(fun at (name, l) -> at + List.length l, (name, at))
  in
  let start_of name = List.Assoc.find_exn starts name ~equal:Poly.equal in
  let pc_bits = Int.ceil_log2 (List.length ops + 1) in
  let pc = Variable.reg spec ~width:pc_bits in
  let table f width = mux pc.value (List.map ops ~f:(fun op -> of_int ~width (f op))) in
  let kind =
    table (function Write _ -> 0 | Read _ -> 1 | Wait _ -> 2 | End -> 3) 2
  in
  let address = table (function Write (a, _) | Read (a, _) -> a | Wait _ | End -> 0) 16 in
  let source =
    table
      (function
        | Write (_, Const _) -> 0
        | Write (_, Random_a) -> 1
        | Write (_, Random_b) -> 2
        | Write (_, Lane_mask) -> 3
        | _ -> 0)
      2
  in
  let constant =
    table (function Write (_, Const v) -> v | Read (_, r) -> r | Wait n -> n | _ -> 0) 32
  in
  (* Where [Exec] returns: one of the loop states. *)
  let returns =
    State.[ Bitslip; Bitslip_reset; Delay; Judge; Apply_bitslip; Apply_reset; Apply_delay; Finished ]
  in
  let ret = Variable.reg spec ~width:4 in
  let ret_index s =
    Option.value_exn (List.findi returns ~f:(fun _ s' -> State.compare s s' = 0)) |> fst
  in
  let run name return_to =
    [ pc <--. start_of name; ret <--. ret_index return_to; sm.set_next Exec ]
  in
  let csr_start = Variable.wire ~default:gnd in
  let wait = Variable.reg spec ~width:32 in
  let r0 = Variable.reg spec ~width:32 in
  let r1 = Variable.reg spec ~width:32 in
  (* xorshift32: two words a burst. *)
  let random = Variable.reg spec ~width:32 in
  let xorshift x =
    let x = x ^: sll x 13 in
    let x = x ^: srl x 17 in
    x ^: sll x 5
  in
  let random_b = xorshift random.value in
  let bitslip = Variable.reg spec ~width:3 in
  let delay = Variable.reg spec ~width:5 in
  let tries = Variable.reg spec ~width:2 in
  let pass = Array.init 2 ~f:(fun _ -> Variable.reg spec ~width:1) in
  let passes = Array.init 2 ~f:(fun _ -> Variable.reg spec ~width:32) in
  (* The scan of one bitslip's passes, and the best so far, per lane. *)
  let index = Variable.reg spec ~width:6 in
  let run_start = Array.init 2 ~f:(fun _ -> Variable.reg spec ~width:5) in
  let run_length = Array.init 2 ~f:(fun _ -> Variable.reg spec ~width:6) in
  let slip_start = Array.init 2 ~f:(fun _ -> Variable.reg spec ~width:5) in
  let slip_length = Array.init 2 ~f:(fun _ -> Variable.reg spec ~width:6) in
  let best_bitslip = Array.init 2 ~f:(fun _ -> Variable.reg spec ~width:3) in
  let best_start = Array.init 2 ~f:(fun _ -> Variable.reg spec ~width:5) in
  let best_length = Array.init 2 ~f:(fun _ -> Variable.reg spec ~width:6) in
  let lane = Variable.reg spec ~width:1 in
  let count = Variable.reg spec ~width:5 in
  let failed = Variable.reg spec ~width:1 in
  let chosen_delay m = best_start.(m).value +: sel_bottom (srl best_length.(m).value 1) 5 in
  (* Lane m's bytes: 0 and 2 of each phase's word for lane 0, 1 and 3 for
     lane 1. *)
  let lane_ok m =
    let bytes w = List.map [ m; m + 2 ] ~f:(fun k -> w.:[(8 * k) + 7, 8 * k]) in
    List.map2_exn (bytes random.value @ bytes random_b) (bytes r0.value @ bytes r1.value) ~f:( ==: )
    |> reduce ~f:( &: )
  in
  compile
    [ sm.switch
        [ ( Idle
          , [ when_
                i.start
                ([ random <--. 0x2545_F491
                 ; failed <--. 0
                 ; bitslip <--. 0
                 ]
                 @ List.concat_map [ 0; 1 ] ~f:(fun m -> [ best_length.(m) <--. 0; best_bitslip.(m) <--. 0; best_start.(m) <--. 0 ])
                 @ run `Start Bitslip)
            ] )
        ; ( Exec
          , [ switch
                kind
                [ of_int ~width:2 0, [ csr_start <-- vdd; sm.set_next Exec_wait ]
                ; of_int ~width:2 1, [ csr_start <-- vdd; sm.set_next Exec_wait ]
                ; of_int ~width:2 2, [ wait <-- constant; sm.set_next Exec_wait ]
                ; ( of_int ~width:2 3
                  , [ switch
                        ret.value
                        (List.mapi returns ~f:(fun n s -> of_int ~width:4 n, [ sm.set_next s ]))
                    ] )
                ]
            ] )
        ; ( Exec_wait
          , [ if_
                (kind ==:. 2)
                [ if_
                    (wait.value ==:. 0)
                    [ pc <-- pc.value +:. 1; sm.set_next Exec ]
                    [ wait <-- wait.value -:. 1 ]
                ]
                [ when_
                    i.csr_done
                    [ when_
                        (kind ==:. 1)
                        [ if_ (lsb constant) [ r1 <-- i.csr_rdata ] [ r0 <-- i.csr_rdata ] ]
                    ; pc <-- pc.value +:. 1
                    ; sm.set_next Exec
                    ]
                ]
            ] )
        ; ( Bitslip
          , (* A bitslip's turn: move it on (but not to the first)... *)
            [ if_ (bitslip.value ==:. 0) [ sm.set_next Bitslip_reset ] (run `Bitslip Bitslip_reset) ]
          )
        ; ( Bitslip_reset
          , (* ...and start again from delay 0. *)
            [ delay <--. 0; passes.(0) <--. 0; passes.(1) <--. 0 ] @ run `Delay_reset Delay )
        ; ( Delay
          , (* A delay's turn: three bursts. *)
            [ tries <--. 0; pass.(0) <--. 1; pass.(1) <--. 1 ] @ run `Burst Judge )
        ; ( Judge
          , [ pass.(0) <-- (pass.(0).value &: lane_ok 0)
            ; pass.(1) <-- (pass.(1).value &: lane_ok 1)
            ; random <-- xorshift random_b
            ; tries <-- tries.value +:. 1
            ; if_
                (tries.value ==:. 2)
                [ (* The delay's verdict, at bit [delay]. *)
                  passes.(0)
                  <-- (passes.(0).value
                       |: mux2 (pass.(0).value &: lane_ok 0) (binary_to_onehot delay.value) (zero 32))
                ; passes.(1)
                  <-- (passes.(1).value
                       |: mux2 (pass.(1).value &: lane_ok 1) (binary_to_onehot delay.value) (zero 32))
                ; delay <-- delay.value +:. 1
                ; if_
                    (delay.value ==:. 31)
                    [ index <--. 0
                    ; run_length.(0) <--. 0
                    ; run_length.(1) <--. 0
                    ; slip_length.(0) <--. 0
                    ; slip_length.(1) <--. 0
                    ; sm.set_next Scan
                    ]
                    (run `Delay_inc Delay)
                ]
                (run `Burst Judge)
            ] )
        ; ( Scan
          , (* The longest run of passing delays for this bitslip, lane by
               lane, a delay a cycle. *)
            [ if_
                (index.value ==:. 32)
                [ sm.set_next Choose ]
                (List.concat_map [ 0; 1 ] ~f:(fun m ->
                   let bit = mux (sel_bottom index.value 5) (bits_lsb passes.(m).value) in
                   let start = mux2 (run_length.(m).value ==:. 0) (sel_bottom index.value 5) run_start.(m).value in
                   let length = run_length.(m).value +:. 1 in
                   [ if_
                       bit
                       [ run_start.(m) <-- start
                       ; run_length.(m) <-- length
                       ; when_
                           (length >: slip_length.(m).value)
                           [ slip_start.(m) <-- start; slip_length.(m) <-- length ]
                       ]
                       [ run_length.(m) <--. 0 ]
                   ])
                 @ [ index <-- index.value +:. 1 ])
            ] )
        ; ( Choose
          , List.concat_map [ 0; 1 ] ~f:(fun m ->
              [ when_
                  (slip_length.(m).value >: best_length.(m).value)
                  [ best_bitslip.(m) <-- bitslip.value
                  ; best_start.(m) <-- slip_start.(m).value
                  ; best_length.(m) <-- slip_length.(m).value
                  ]
              ])
            @ [ bitslip <-- bitslip.value +:. 1
              ; if_
                  (bitslip.value ==:. 7)
                  [ if_
                      ((best_length.(0).value ==:. 0 &: (slip_length.(0).value ==:. 0))
                       |: (best_length.(1).value ==:. 0 &: (slip_length.(1).value ==:. 0)))
                      [ failed <--. 1; sm.set_next Finished ]
                      [ lane <--. 0; sm.set_next Apply_lane ]
                  ]
                  [ sm.set_next Bitslip ]
              ] )
        ; Apply_lane, [ count <--. 0 ] @ run `Lane Apply_bitslip
        ; ( Apply_bitslip
          , [ if_
                (uresize count.value 3 ==: mux lane.value [ best_bitslip.(0).value; best_bitslip.(1).value ])
                ([ count <--. 0 ] @ run `Delay_reset Apply_reset)
                ([ count <-- count.value +:. 1 ] @ run `Bitslip Apply_bitslip)
            ] )
        ; Apply_reset, [ sm.set_next Apply_delay ]
        ; ( Apply_delay
          , [ if_
                (count.value ==: mux lane.value [ chosen_delay 0; chosen_delay 1 ])
                [ if_ lane.value (run `Finish Finished) [ lane <--. 1; sm.set_next Apply_lane ] ]
                ([ count <-- count.value +:. 1 ] @ run `Delay_inc Apply_delay)
            ] )
        ; Finished, [ when_ i.start [ sm.set_next Idle ] ]
        ]
    ; when_ i.abort [ failed <--. 1; sm.set_next Finished ]
    ];
  let data =
    mux
      source
      [ constant; random.value; random_b; mux2 lane.value (of_int ~width:32 2) (of_int ~width:32 1) ]
  in
  { O.csr_start = csr_start.value
  ; csr_we = kind ==:. 0
  ; csr_addr = uresize address 32
  ; csr_wdata = data
  ; active = ~:(sm.is Idle) &: ~:(sm.is Finished)
  ; finished = sm.is Finished
  ; result =
      concat_msb
        [ failed.value
        ; zero 2
        ; chosen_delay 1
        ; zero 5
        ; best_bitslip.(1).value
        ; zero 3
        ; chosen_delay 0
        ; zero 5
        ; best_bitslip.(0).value
        ]
  }
;;
