(* A write-back, direct-mapped cache in block RAM in front of a slower
   backing memory (the DDR2), presenting the core's memory interface: a read
   issued in one cycle answers the next, and a write issued in one cycle is
   seen by reads issued from the next.

   Lines are 8 words. A request is accepted in cycle t (the RAMs are read at
   its address) and checked in t+1 against the tag RAM's output. A write
   that hits is committed in t+1; a read issued in that same cycle at the
   same address gets the written value forwarded. Checking after the RAMs
   rather than before keeps the miss decision off the end of the core's
   address arithmetic.

   On a miss [stall] goes high in t+1 and the core holds still while a small
   state machine:
   1. for a read: fills its line if needed (writing the old line back if it
      is dirty) and reads the word into [hold];
   2. for a write: checks its line again (step 1 may have replaced it),
      fills it if needed, and commits the write;
   3. releases the core, answering the read from [hold].
   With more than one cache, the core is held while any of them misses
   ([freeze]): a cache that hit meanwhile also keeps its answer in [hold],
   and none accepts a request until the core moves again.
   Reading before writing keeps the block RAM's read-before-write meaning
   for a read and a write of the same word in the same cycle.

   The backing memory is reached through a request port in 64-bit beats
   (two words, low word first), shaped like LiteDRAM's native port: a
   request is held until [mem_ready]; a read's data comes later with
   [mem_rvalid]. Only one request is ever outstanding. *)

open! Base
open Hardcaml
open Signal

let line_words = 8
let offset_bits = 3
let beats = line_words / 2

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; freeze : 'a (* the core is held (by this cache or another) *)
    ; re : 'a
    ; raddr : 'a [@bits 32] (* word address *)
    ; we : 'a
    ; waddr : 'a [@bits 32]
    ; wdata : 'a [@bits 32]
    ; mem_ready : 'a
    ; mem_rvalid : 'a
    ; mem_rdata : 'a [@bits 64]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { q : 'a [@bits 32]
    ; stall : 'a
    ; mem_valid : 'a
    ; mem_we : 'a
    ; mem_addr : 'a [@bits 32] (* beat address: word address / 2 *)
    ; mem_wdata : 'a [@bits 64]
    ; pending_we : 'a (* for simulation: a write being committed this cycle *)
    ; pending_addr : 'a [@bits 32]
    ; pending_data : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Run
    | Release
    | Read_back
    | Read_hold
    | Write_check (* the write's line, again *)
    | Commit
    | Victim (* allocation: the line's current tag and dirty bit *)
    | Evict_lo
    | Evict_hi
    | Evict_capture
    | Evict_send
    | Fill_request
    | Fill_wait
    | Fill_write_hi
    | Fill_done
  [@@deriving compare, enumerate, sexp_of]
end

(* [addr_bits]: word address bits of the backing memory; [index_bits]: log2
   of the number of lines. Memories are named [name ^ "_data"] (words),
   [name ^ "_tag"] (valid bit and tag per line) and [name ^ "_dirty"]. *)
let create ~name ~addr_bits ~index_bits (i : _ I.t) : _ O.t =
  let open Always in
  let tag_bits = addr_bits - offset_bits - index_bits in
  let word_bits = offset_bits + index_bits in
  let lines = 1 lsl index_bits in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let sm = State_machine.create (module State) spec in
  let reg width = Variable.reg spec ~width in
  let index a = a.:[word_bits - 1, offset_bits] in
  let tag_of a = a.:[addr_bits - 1, word_bits] in
  let slot a = sel_bottom a word_bits in
  (* The accepted requests. *)
  let r_valid = reg 1 in
  let r_addr = reg 32 in
  let w_valid = reg 1 in
  let w_addr = reg 32 in
  let w_data = reg 32 in
  (* The miss handler: the line being allocated, and where to go after. *)
  let alloc_addr = reg 32 in
  let alloc_for_write = reg 1 in
  let victim_tag = reg tag_bits in
  let beat = reg 2 in
  let lo = reg 32 in
  let hi = reg 32 in
  let hold = reg 32 in
  let fwd_valid = reg 1 in
  let fwd_data = reg 32 in
  (* Ports, driven below. *)
  let wire width = Variable.wire ~default:(zero width) in
  let data_raddr = wire word_bits in
  let tag_raddr_a = wire index_bits in
  let tag_raddr_b = wire index_bits in
  let data_we = wire 1 in
  let data_waddr = wire word_bits in
  let data_wdata = wire 32 in
  let tag_we = wire 1 in
  let tag_waddr = wire index_bits in
  let tag_wdata = wire (tag_bits + 1) in
  let dirty_we = wire 1 in
  let dirty_waddr = wire index_bits in
  let dirty_wdata = wire 1 in
  let mem_valid = wire 1 in
  let mem_we = wire 1 in
  let mem_addr = wire 32 in
  let mem_wdata = wire 64 in
  let data_q =
    (Ram.create
       ~name:(name ^ "_data")
       ~collision_mode:Read_before_write
       ~size:(lines * line_words)
       ~write_ports:
         [| { write_clock = i.clock
            ; write_address = data_waddr.value
            ; write_enable = data_we.value
            ; write_data = data_wdata.value
            }
         |]
       ~read_ports:
         [| { read_clock = i.clock; read_address = data_raddr.value; read_enable = vdd } |]
       ()).(0)
  in
  let tag_q =
    Ram.create
      ~name:(name ^ "_tag")
      ~collision_mode:Read_before_write
      ~size:lines
      ~write_ports:
        [| { write_clock = i.clock
           ; write_address = tag_waddr.value
           ; write_enable = tag_we.value
           ; write_data = tag_wdata.value
           }
        |]
      ~read_ports:
        [| { read_clock = i.clock; read_address = tag_raddr_a.value; read_enable = vdd }
         ; { read_clock = i.clock; read_address = tag_raddr_b.value; read_enable = vdd }
        |]
      ()
  in
  let dirty =
    (multiport_memory
       lines
       ~name:(name ^ "_dirty")
       ~write_ports:
         [| { write_clock = i.clock
            ; write_address = dirty_waddr.value
            ; write_enable = dirty_we.value
            ; write_data = dirty_wdata.value
            }
         |]
       ~read_addresses:[| index alloc_addr.value |]).(0)
  in
  let tag_field entry = sel_bottom entry tag_bits in
  let hit tag_entry addr = msb tag_entry &: (tag_field tag_entry ==: tag_of addr) in
  let read_hit = ~:(r_valid.value) |: hit tag_q.(0) r_addr.value in
  let write_hit = ~:(w_valid.value) |: hit tag_q.(1) w_addr.value in
  let running = sm.is Run in
  let q_now = mux2 fwd_valid.value fwd_data.value data_q in
  let miss = running &: ~:(read_hit &: write_hit) in
  let stall = miss |: ~:(running |: sm.is Release) in
  let accept = ~:(i.freeze) in
  let commit addr value =
    [ data_we <-- vdd
    ; data_waddr <-- slot addr
    ; data_wdata <-- value
    ; dirty_we <-- vdd
    ; dirty_waddr <-- index addr
    ; dirty_wdata <-- vdd
    ]
  in
  (* Allocate the line of [addr], then carry on in [Read_back] or
     [Commit]. *)
  let allocate addr ~for_write =
    [ alloc_addr <-- addr
    ; alloc_for_write <--. Bool.to_int for_write
    ; tag_raddr_a <-- index addr
    ; sm.set_next Victim
    ]
  in
  let line_base a = a.:[addr_bits - 1, offset_bits] @: zero offset_bits in
  let beat_addr line_word = uresize (srl line_word 1) 32 in
  (* Word [k] (0-7) of the line being allocated, in the data RAM. *)
  let line_slot k = index alloc_addr.value @: k in
  compile
    [ (* Accept new requests whenever the core isn't held. *)
      when_
        accept
        [ r_valid <-- i.re
        ; r_addr <-- i.raddr
        ; w_valid <-- i.we
        ; w_addr <-- i.waddr
        ; w_data <-- i.wdata
        ; data_raddr <-- slot i.raddr
        ; tag_raddr_a <-- index i.raddr
        ; tag_raddr_b <-- index i.waddr
        ]
    ; fwd_valid <--. 0
    ; sm.switch
        [ ( Run
          , [ if_
                miss
                [ if_
                    r_valid.value
                    [ if_
                        read_hit
                        [ sm.set_next Read_back ]
                        (allocate r_addr.value ~for_write:false)
                    ]
                    [ tag_raddr_b <-- index w_addr.value; sm.set_next Write_check ]
                ]
                [ when_
                    w_valid.value
                    (commit w_addr.value w_data.value
                     @ [ (* A read issued now at the same word sees it. *)
                         fwd_valid <-- (accept &: i.re &: (i.raddr ==: w_addr.value))
                       ; fwd_data <-- w_data.value
                       ])
                ; (* Another cache is holding the core: keep the answer. *)
                  when_ i.freeze [ hold <-- q_now; sm.set_next Release ]
                ]
            ] )
        ; Release, [ when_ accept [ sm.set_next Run ] ]
        ; Read_back, [ data_raddr <-- slot r_addr.value; sm.set_next Read_hold ]
        ; ( Read_hold
          , [ hold <-- data_q
            ; if_
                w_valid.value
                [ tag_raddr_b <-- index w_addr.value; sm.set_next Write_check ]
                [ sm.set_next Release ]
            ] )
        ; (* The tag for [w_addr] was read last cycle. *)
          ( Write_check
          , [ if_
                (hit tag_q.(1) w_addr.value)
                [ sm.set_next Commit ]
                (allocate w_addr.value ~for_write:true)
            ] )
        ; Commit, commit w_addr.value w_data.value @ [ sm.set_next Release ]
        ; ( Victim
          , let entry = tag_q.(0) in
            [ victim_tag <-- tag_field entry
            ; beat <--. 0
            ; if_ (msb entry &: dirty) [ sm.set_next Evict_lo ] [ sm.set_next Fill_request ]
            ] )
        ; (* Write the dirty line back, a beat (two words) at a time: read
             the even word, then the odd one, capturing each a cycle later. *)
          ( Evict_lo
          , [ data_raddr <-- line_slot (beat.value @: gnd); sm.set_next Evict_hi ] )
        ; ( Evict_hi
          , [ data_raddr <-- line_slot (beat.value @: vdd)
            ; lo <-- data_q
            ; sm.set_next Evict_capture
            ] )
        ; Evict_capture, [ hi <-- data_q; sm.set_next Evict_send ]
        ; ( Evict_send
          , let line = victim_tag.value @: index alloc_addr.value @: zero offset_bits in
            [ mem_valid <-- vdd
            ; mem_we <-- vdd
            ; mem_addr <-- beat_addr (uresize line 32 +: uresize (beat.value @: gnd) 32)
            ; mem_wdata <-- hi.value @: lo.value
            ; when_
                i.mem_ready
                [ beat <-- beat.value +:. 1
                ; if_
                    (beat.value ==:. beats - 1)
                    [ beat <--. 0; sm.set_next Fill_request ]
                    [ sm.set_next Evict_lo ]
                ]
            ] )
        ; (* Read the line in, a beat at a time. *)
          ( Fill_request
          , [ mem_valid <-- vdd
            ; mem_addr
              <-- beat_addr (uresize (line_base alloc_addr.value) 32 +: uresize (beat.value @: gnd) 32)
            ; when_ i.mem_ready [ sm.set_next Fill_wait ]
            ] )
        ; ( Fill_wait
          , [ when_
                i.mem_rvalid
                [ hi <-- i.mem_rdata.:[63, 32]
                ; data_we <-- vdd
                ; data_waddr <-- line_slot (beat.value @: gnd)
                ; data_wdata <-- i.mem_rdata.:[31, 0]
                ; sm.set_next Fill_write_hi
                ]
            ] )
        ; ( Fill_write_hi
          , [ data_we <-- vdd
            ; data_waddr <-- line_slot (beat.value @: vdd)
            ; data_wdata <-- hi.value
            ; beat <-- beat.value +:. 1
            ; if_ (beat.value ==:. beats - 1) [ sm.set_next Fill_done ] [ sm.set_next Fill_request ]
            ] )
        ; ( Fill_done
          , [ tag_we <-- vdd
            ; tag_waddr <-- index alloc_addr.value
            ; tag_wdata <-- vdd @: tag_of alloc_addr.value
            ; dirty_we <-- vdd
            ; dirty_waddr <-- index alloc_addr.value
            ; dirty_wdata <-- gnd
            ; if_ alloc_for_write.value [ sm.set_next Commit ] [ sm.set_next Read_back ]
            ] )
        ]
    ];
  let q = mux2 (sm.is Release) hold.value q_now in
  { O.q
  ; stall
  ; mem_valid = mem_valid.value
  ; mem_we = mem_we.value
  ; mem_addr = mem_addr.value
  ; mem_wdata = mem_wdata.value
  ; pending_we = running &: w_valid.value
  ; pending_addr = w_addr.value
  ; pending_data = w_data.value
  }
;;
