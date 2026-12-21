(* The core with its memory: what the board and the simulations drive. The
   interface is the core's, plus the host's ports into memory (loading code
   and data, and reading data while the core is stopped). *)

open! Base
open Hardcaml
open Signal

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a
    ; init_sp : 'a [@bits 32]
    ; init_heap : 'a [@bits 32]
    ; init_env : 'a [@bits 32]
    ; init_globals : 'a [@bits 32]
    ; init_pc : 'a [@bits 32]
    ; load_code_we : 'a
    ; load_code_addr : 'a [@bits Layout.code_bits]
    ; load_code_data : 'a [@bits 32]
    ; load_data_we : 'a
    ; load_data_addr : 'a [@bits Layout.data_bits]
    ; load_data_data : 'a [@bits 32]
    ; peek_re : 'a (* read data[peek_addr] while stopped ... *)
    ; peek_addr : 'a [@bits Layout.data_bits]
    ; mem_ready : 'a (* the backing memory, when cached *)
    ; mem_rvalid : 'a
    ; mem_rdata : 'a [@bits 256]
    ; host_continue : 'a
    ; host_result : 'a [@bits 32]
    ; host_heap : 'a [@bits 32]
    ; host_raise : 'a
    ; host_retry : 'a
    ; host_set_globals : 'a
    ; host_collect : 'a
    ; io_rdata : 'a [@bits 32]
    ; standalone : 'a
    ; interrupt : 'a (* Ctrl-C (Io) *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { core : 'a Core.O.t [@rtlprefix "core_"]
    ; peek_data : 'a [@bits 32] (* ... the answer, once [busy] is low *)
    ; busy : 'a (* memory is busy (a cache miss) *)
    ; mem_valid : 'a
    ; mem_we : 'a
    ; mem_addr : 'a [@bits 32]
    ; mem_wdata : 'a [@bits 256]
    ; pending_we : 'a (* for simulation: a cached data write landing now *)
    ; pending_addr : 'a [@bits 32]
    ; pending_data : 'a [@bits 32]
    }
  [@@deriving hardcaml]
end

type memory =
  | Bram
  | Cached of
      { code_index_bits : int (* log2 of the number of 8-word lines *)
      ; data_index_bits : int
      }

let create ~layout ?semispace_words ?(memory = Bram) (i : _ I.t) : _ O.t =
  let code_q = wire 32
  and data_q = wire 32
  and stall = wire 1 in
  let core =
    Core.create
      ~layout
      ?semispace_words
      { Core.I.clock = i.clock
      ; clear = i.clear
      ; start = i.start
      ; init_sp = i.init_sp
      ; init_heap = i.init_heap
      ; init_env = i.init_env
      ; init_globals = i.init_globals
      ; init_pc = i.init_pc
      ; code_q
      ; data_q
      ; stall
      ; host_continue = i.host_continue
      ; host_result = i.host_result
      ; host_heap = i.host_heap
      ; host_raise = i.host_raise
      ; host_retry = i.host_retry
      ; host_set_globals = i.host_set_globals
      ; host_collect = i.host_collect
      ; io_rdata = i.io_rdata
      ; standalone = i.standalone
      ; interrupt = i.interrupt
      }
  in
  let memory_i =
      { Memory.I.clock = i.clock
      ; running = core.running
      ; code_raddr = core.code_raddr
      ; data_raddr = core.data_raddr
      ; data_we = core.data_we
      ; data_waddr = core.data_waddr
      ; data_wdata = core.data_wdata
      ; (* Code is the host's to write, or the core's while it runs
           (caml_reify_bytecode). *)
        load_code_we = mux2 core.running core.code_we i.load_code_we
      ; load_code_addr =
          mux2 core.running (sel_bottom core.code_waddr Layout.code_bits) i.load_code_addr
      ; load_code_data = mux2 core.running core.code_wdata i.load_code_data
      ; load_data_we = i.load_data_we
      ; load_data_addr = i.load_data_addr
      ; load_data_data = i.load_data_data
      ; peek_re = i.peek_re
      ; peek_addr = i.peek_addr
      ; mem_ready = i.mem_ready
      ; mem_rvalid = i.mem_rvalid
      ; mem_rdata = i.mem_rdata
      }
  in
  let memory =
    match memory with
    | Bram -> Memory.create ~layout memory_i
    | Cached { code_index_bits; data_index_bits } ->
      (* The caches keep their contents across a core reset: only power-on
         clears them. *)
      Memory.create_cached ~clear:gnd ~code_index_bits ~data_index_bits memory_i
  in
  code_q <== memory.code_q;
  data_q <== memory.data_q;
  stall <== memory.stall;
  { O.core
  ; peek_data = memory.data_q
  ; busy = memory.stall
  ; mem_valid = memory.mem_valid
  ; mem_we = memory.mem_we
  ; mem_addr = memory.mem_addr
  ; mem_wdata = memory.mem_wdata
  ; pending_we = memory.pending_we
  ; pending_addr = memory.pending_addr
  ; pending_data = memory.pending_data
  }
;;
