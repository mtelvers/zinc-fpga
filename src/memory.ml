(* The core's memories. Code and data each answer a read the cycle after it
   is issued; a write issued in one cycle is seen by reads from the next.
   While the core isn't running, the host owns the data ports (loading,
   peeking, host calls); code is written by the host, or by the core while
   it runs (code it compiles), through the load port.

   [create]: block RAM, which never stalls. [create_cached]: caches in block
   RAM in front of a larger backing memory (the DDR2) reached through a
   request port a line (8 words) at a time, which stall the core on a
   miss. *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a
    ; running : 'a (* the core owns the data ports *)
    ; code_raddr : 'a [@bits 32]
    ; data_raddr : 'a [@bits 32]
    ; data_we : 'a
    ; data_waddr : 'a [@bits 32]
    ; data_wdata : 'a [@bits 32]
    ; load_code_we : 'a
    ; load_code_addr : 'a [@bits Layout.code_bits]
    ; load_code_data : 'a [@bits 32]
    ; load_data_we : 'a
    ; load_data_addr : 'a [@bits Layout.data_bits]
    ; load_data_data : 'a [@bits 32]
    ; peek_re : 'a (* read data[peek_addr] (the cached memory needs telling) *)
    ; peek_addr : 'a [@bits Layout.data_bits]
    ; mem_ready : 'a
    ; mem_rvalid : 'a
    ; mem_rdata : 'a [@bits 256]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { code_q : 'a [@bits 32]
    ; data_q : 'a [@bits 32]
    ; stall : 'a
    ; mem_valid : 'a
    ; mem_we : 'a
    ; mem_addr : 'a [@bits 32] (* 8-word lines *)
    ; mem_wdata : 'a [@bits 256]
    ; pending_we : 'a (* for simulation: a data write landing this cycle *)
    ; pending_addr : 'a [@bits 32]
    ; pending_data : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

let create ~(layout : Layout.t) (i : _ I.t) : _ O.t =
  let code_bits = Int.ceil_log2 layout.code_words
  and data_bits = Int.ceil_log2 layout.data_words in
  let code_q =
    (Ram.create
       ~name:"code"
       ~collision_mode:Read_before_write
       ~size:layout.code_words
       ~write_ports:
         [| { write_clock = i.clock
            ; write_address = sel_bottom i.load_code_addr code_bits
            ; write_enable = i.load_code_we
            ; write_data = i.load_code_data
            }
         |]
       ~read_ports:
         [| { read_clock = i.clock
            ; read_address = sel_bottom i.code_raddr code_bits
            ; read_enable = vdd
            }
         |]
       ()).(0)
  in
  let data_q =
    (Ram.create
       ~name:"data"
       ~collision_mode:Read_before_write
       ~size:layout.data_words
       ~write_ports:
         [| { write_clock = i.clock
            ; write_address =
                sel_bottom
                  (mux2 i.running (sel_bottom i.data_waddr Layout.data_bits) i.load_data_addr)
                  data_bits
            ; write_enable = mux2 i.running i.data_we i.load_data_we
            ; write_data = mux2 i.running i.data_wdata i.load_data_data
            }
         |]
       ~read_ports:
         [| { read_clock = i.clock
            ; read_address =
                sel_bottom
                  (mux2 i.running (sel_bottom i.data_raddr Layout.data_bits) i.peek_addr)
                  data_bits
            ; read_enable = vdd
            }
         |]
       ()).(0)
  in
  { O.code_q
  ; data_q
  ; stall = gnd
  ; mem_valid = gnd
  ; mem_we = gnd
  ; mem_addr = zero 32
  ; mem_wdata = zero 256
  ; pending_we = gnd
  ; pending_addr = zero 32
  ; pending_data = zero 32
  }
;;

(* Where code lives in the backing memory: above the data. *)
let code_base_word = 1 lsl Layout.data_bits

module Arbiter_state = struct
  type t =
    | Idle
    | Request
    | Response
  [@@deriving compare, enumerate, sexp_of]
end

let create_cached ~clear ~code_index_bits ~data_index_bits (i : _ I.t) : _ O.t =
  let open Always in
  let no_read a = a ==: ones 32 in
  let freeze = wire 1 in
  let ready = Array.init 2 ~f:(fun _ -> wire 1) in
  let rvalid = Array.init 2 ~f:(fun _ -> wire 1) in
  let cache ~name ~addr_bits ~index_bits n ~re ~raddr ~we ~waddr ~wdata =
    Cache.create
      ~name
      ~addr_bits
      ~index_bits
      { Cache.I.clock = i.clock
      ; clear
      ; freeze
      ; re
      ; raddr
      ; we
      ; waddr
      ; wdata
      ; mem_ready = ready.(n)
      ; mem_rvalid = rvalid.(n)
      ; mem_rdata = i.mem_rdata
      }
  in
  let data =
    cache
      ~name:"dcache"
      ~addr_bits:Layout.data_bits
      ~index_bits:data_index_bits
      0
      ~re:(mux2 i.running ~:(no_read i.data_raddr) i.peek_re)
      ~raddr:(mux2 i.running i.data_raddr (uresize i.peek_addr 32))
      ~we:(mux2 i.running i.data_we i.load_data_we)
      ~waddr:(mux2 i.running i.data_waddr (uresize i.load_data_addr 32))
      ~wdata:(mux2 i.running i.data_wdata i.load_data_data)
  in
  let code =
    cache
      ~name:"ccache"
      ~addr_bits:Layout.code_bits
      ~index_bits:code_index_bits
      1
      ~re:(i.running &: ~:(no_read i.code_raddr))
      ~raddr:i.code_raddr
      ~we:i.load_code_we
      ~waddr:(uresize i.load_code_addr 32)
      ~wdata:i.load_code_data
  in
  freeze <== (data.stall |: code.stall);
  (* One request at a time to the backing memory: data first. *)
  let spec = Reg_spec.create ~clock:i.clock ~clear () in
  let sm = State_machine.create (module Arbiter_state) spec in
  let grant = Variable.reg spec ~width:1 in
  let chosen = grant.value in
  let pick f = mux2 chosen (f code) (f data) in
  let requesting = sm.is Request in
  compile
    [ sm.switch
        [ ( Idle
          , [ when_
                (data.mem_valid |: code.mem_valid)
                [ grant <-- ~:(data.mem_valid); sm.set_next Request ]
            ] )
        ; ( Request
          , [ when_
                i.mem_ready
                [ if_ (pick (fun c -> c.mem_we)) [ sm.set_next Idle ] [ sm.set_next Response ] ]
            ] )
        ; Response, [ when_ i.mem_rvalid [ sm.set_next Idle ] ]
        ]
    ];
  Array.iteri ready ~f:(fun n r ->
    r <== (requesting &: i.mem_ready &: (chosen ==:. n)));
  Array.iteri rvalid ~f:(fun n r ->
    r <== (sm.is Response &: i.mem_rvalid &: (chosen ==:. n)));
  { O.code_q = code.q
  ; data_q = data.q
  ; stall = data.stall |: code.stall
  ; mem_valid = requesting
  ; mem_we = pick (fun c -> c.mem_we)
  ; mem_addr =
      mux2 chosen (code.mem_addr +:. (code_base_word / Cache.line_words)) data.mem_addr
  ; mem_wdata = pick (fun c -> c.mem_wdata)
  ; pending_we = data.pending_we
  ; pending_addr = data.pending_addr
  ; pending_data = data.pending_data
  }
;;
