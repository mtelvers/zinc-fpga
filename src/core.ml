(* The ZINC core: executes OCaml bytecode directly.

   A simple multi-cycle machine, written for clarity rather than speed. Both
   memories are synchronous block RAMs: an address presented in one cycle gives
   its data in the next. Every instruction goes through:

   - [Fetch]: read code[pc].
   - [Decode]: the opcode is available. Read the first operand, code[pc+1], and
     the stack slot the instruction needs, if any.
   - [Execute]: the operand and stack slot are available. Simple instructions
     finish here. Instructions with more operands continue in [Execute2] and
     [Execute3], each of which has the next operand available.

   Instructions that move several words (function application, closures,
   returns) set up a small micro-sequence and let it run:

   - [Copy]: copy [copy_left] words between memory locations (stack to stack,
     or stack to heap), upwards or downwards;
   - [Write]: write up to four (address, value) pairs;
   - then [Fetch] the next instruction, [Jump] through a closure (pc and env
     from the closure in [jump_closure]), or [Return] by popping a return frame.

   Registers follow ocamlrun's interpreter (runtime/interp.c): [pc], [accu],
   [sp], [env], [extra_args] and the allocation pointer [heap]. [pc] holds the
   code address of the current opcode, [sp] the word address of the top of the
   stack. Code pointers are encoded as in [Layout.code_pointer].

   Allocation checks that the block fits in the current semispace. If it
   doesn't, the core runs a copying (Cheney) garbage collector and then
   re-executes the instruction from [Fetch_after_gc]. Since nothing has changed
   at that point, the only roots are accu, env, the globals pointer and the
   stack. If the block still doesn't fit, the core stops with
   [out_of_memory].

   A C primitive the hardware doesn't implement becomes a *host call*: the
   core makes sure [host_reserve] words of heap are free (collecting if
   necessary), then waits in [Host_call] with [host_call] set. The host reads
   the arguments (accu, then the stack from sp) and anything they point to,
   runs the primitive, may allocate up to [host_reserve] words at [heap], and
   then pulses [host_continue] with the result and the new heap pointer.

   An opcode that isn't implemented stops the core with [unimplemented] set and
   [opcode] showing which one it was. *)

open! Base
open Hardcaml
open Signal

let w = Layout.word_bits

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a
    ; init_sp : 'a [@bits 32] (* word address *)
    ; init_heap : 'a [@bits 32] (* word address *)
    ; init_env : 'a [@bits 32] (* value *)
    ; init_globals : 'a [@bits 32] (* value *)
    ; init_pc : 'a [@bits 32] (* where to start: the firmware's initialisation, or 0 *)
    ; code_q : 'a [@bits 32] (* code[code_raddr] of the previous cycle *)
    ; data_q : 'a [@bits 32] (* data[data_raddr] of the previous cycle *)
    ; stall : 'a (* memory isn't ready: hold every register *)
    ; host_continue : 'a (* finish a host call ... *)
    ; host_result : 'a [@bits 32] (* ... with this result in accu *)
    ; host_heap : 'a [@bits 32] (* ... and this heap pointer *)
    ; host_raise : 'a (* or raise the exception in [host_result] *)
    ; host_retry : 'a (* or run it again with [host_result] words reserved *)
    ; host_set_globals : 'a (* during a host call: globals <- [host_result] *)
    ; host_collect : 'a (* or collect now, then run the call again (Gc.full_major) *)
    ; io_rdata : 'a [@bits 32] (* the register [io_re] read, the cycle after *)
    ; standalone : 'a
      (* no host: a file not in the image doesn't exist, a directory not in
         it is empty, caml_sys_exit stops, any other host call halts as
         unimplemented *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { running : 'a
    ; halted : 'a
    ; unimplemented : 'a
    ; uncaught : 'a (* stopped on an exception with no handler *)
    ; out_of_memory : 'a (* the heap is full even after a collection *)
    ; collections : 'a [@bits 32] (* garbage collections so far *)
    ; globals : 'a [@bits 32] (* the global data block: it moves when collected *)
    ; host_call : 'a (* waiting for the host to run a C primitive *)
    ; heap : 'a [@bits 32] (* allocation pointer (word address) *)
    ; host_reserved : 'a [@bits 32] (* heap words reserved for this host call *)
    ; call : 'a [@bits 32]
      (* the last C_CALL: arguments (high 16 bits) and primitive id *)
    ; at_instruction : 'a (* high for one cycle as each instruction starts *)
    ; pc : 'a [@bits 32]
    ; accu : 'a [@bits 32]
    ; sp : 'a [@bits 32]
    ; stack_high : 'a [@bits 32] (* the current stack's high end (its record) *)
    ; env : 'a [@bits 32]
    ; opcode : 'a [@bits 8]
    ; code_raddr : 'a [@bits 32] (* word addresses; all ones: no read *)
    ; data_raddr : 'a [@bits 32]
    ; data_we : 'a
    ; data_waddr : 'a [@bits 32]
    ; data_wdata : 'a [@bits 32]
    ; code_we : 'a (* code the core compiles (caml_reify_bytecode) *)
    ; code_waddr : 'a [@bits 32]
    ; code_wdata : 'a [@bits 32]
    ; io_addr : 'a [@bits 16] (* Io_map: a register, for one cycle of ... *)
    ; io_re : 'a (* ... zinc_io_read (the value comes back in [io_rdata]) *)
    ; io_we : 'a (* ... or zinc_io_write of [io_wdata] *)
    ; io_wdata : 'a [@bits 32] (* an untagged int *)
    }
  [@@deriving hardcaml]
end

module State = struct
  type t =
    | Idle
    | Fetch
    | Decode
    | Execute
    | Execute2
    | Ccall
    | Execute3
    | Memory
    | Load
    | Multiply1
    | Multiply2
    | Multiply3
    | Block_fields
    | Copy
    | Write
    | Jump
    | Jump_target
    | Return0
    | Return1
    | Return2
    | Return3
    | Restart_header
    | Restart_env
    | Rec_next
    | Rec_entry
    | Raise
    | Raise0
    | Raise1
    | Raise2
    | Raise3
    | Raise4
    | Fiber_parent
    | Parent0
    | Parent1
    | Parent2
    | Parent3
    | Parent4
    | Perform1
    | Perform2
    | Resume1
    | Resume2
    | Resume3
    | Resume4
    | Resume5
    | Resume6
    | Reperform1
    | Reperform2
    | Reperform3
    | Method_meths
    | Method_count
    | Method_loop
    | Method_compare
    | Method_found
    | Reperform_read
    | Reperform_unhandled
    | Gc_slot
    | Gc_slot_live
    | Gc_slot_sp
    | Divide
    | Divide_done
    | Switch_tag
    | Switch_read
    | Switch_entry
    | Offsetref
    | Vectlength
    | Setvectitem
    | Setbyte_value
    | Setbyte_write
    | Copy_string
    | Gc_start
    | Fwd_check
    | Fwd_header
    | Fwd_reread
    | Fwd_forwarded
    | Fwd_copy
    | Fwd_mark_header
    | Fwd_mark_field
    | Fwd_return
    | Gc_stack_read
    | Gc_stack_value
    | Scan_header
    | Scan_block
    | Scan_field_read
    | Scan_field_value
    | Scan_next_field
    | Gc_done
    | Fetch_after_gc
    | Host_call
    | Host_check
    | Io_read
    | Prim_string_header
    | Prim_string_read
    | Prim_string_last
    | Prim_byte_header
    | Prim_byte_last
    | Prim_byte_check
    | Blit_dst
    | Blit_dst_offset
    | Blit_len
    | Blit_loop
    | Weak_read
    | Ep_start
    | Ep_block
    | Ep_header
    | Ep_data
    | Ep_data_hdr
    | Ep_key
    | Ep_key_val
    | Ep_key_hdr
    | Ep_next
    | Ep_link
    | Wk_block
    | Wk_header
    | Wk_link
    | Wk_key
    | Wk_key_val
    | Wk_key_hdr
    | Wk_key_new
    | Wk_finish
    | Wk_finish2
    | Wk_data_hdr
    | Wk_data_new
    | Weak_got
    | Weak_store
    | Weak_store_none
    | Weak_fill
    | Wblit_word
    | Box_a1
    | Box_a2
    | Box_b1
    | Box_b2
    | Box_compute
    | Box_mul
    | Box_div
    | Box_div_done
    | Box_result
    | Blit_dst_word
    | Prim_array_get
    | Prim_array_set
    | Prim_array_set_value
    | Dup_header
    | Make_check
    | Make_fill
    | Sub_len
    | Sub_header
    | Fadd_n
    | Fadd_old
    | Bas_v
    | Bas_id
    | Bas_kind
    | Bas_len
    | Afill_len
    | Afill_v
    | Afill_hdr
    | Afill_loop
    | Cas_old
    | Cas_new
    | Cas_cmp
    | Fb_len
    | Fb_c
    | Bst_read
    | Bst_write
    | Lx_lexbuf
    | Lx_load_req
    | Lx_load_got
    | Lx_init
    | Lx_step
    | Lx_base
    | Lx_base_code
    | Lx_backtrk
    | Lx_backtrk_code
    | Lx_bt_apply
    | Lx_char
    | Lx_check_req
    | Lx_check
    | Lx_newstate
    | Lx_bc
    | Lx_cc
    | Lx_pcoff
    | Lx_after
    | Lx_run
    | Lx_run_dst
    | Lx_run_src
    | Lx_run_val
    | Lx_wb
    | Ch_ofs
    | Ch_len
    | Ch_mode
    | Ch_mode_got
    | Ch_id
    | Ch_fd
    | Tp_next
    | Tp_wait
    | Tp_room
    | In_poll
    | In_got
    | In_store
    | Ge_table
    | Ge_header
    | Ge_name_header
    | Ge_entry
    | Ge_entry_name
    | Ge_entry_header
    | Ge_word_arg
    | Ge_word_entry
    | Ge_compare
    | Ge_found
    | Ge_not_found
    | Ge_some
    | Op_slot
    | Rg_check
    | Lz_header
    | Bs_len
    | Bs_f0
    | Bs_f1
    | Bs_f2
    | Bs_f3
    | Bs_f4
    | Bs_f5
    | Bs_w1
    | Bs_w2
    | Bs_w3
    | Bs_w4
    | Bs_w5
    | Bs_w6
    | Bs_w7
    | Bb_f0
    | Bb_f1
    | Bb_f3
    | Bb_f4
    | Bb_f5
    | Fl_a0
    | Fl_a1
    | Fl_b0
    | Fl_b1
    | Fl_op
    | Fl_wait
    | Fl_alloc
    | Fl_power
    | Fwr_slot
    | Fw_slot
    | Fw_slot2
    | Fw_table
    | Fw_table2
    | Fw_closure
    | Tm_convert
    | Tm_wait1
    | Tm_divide
    | Tm_wait2
    | Fl_power_wait
    | Fs_header_ff
    | Ff_last
    | Ff_w0
    | Ff_w1
    | Ff_x0
    | Ff_x1
    | Ff_start
    | Ff_wait
    | Ff_write
    | Fs_header
    | Fs_last
    | Fs_read
    | Fs_convert
    | Fs_wait1
    | Fs_scale
    | Fs_wait2
    | Rf_f0
    | Rf_f1
    | Rf_f3
    | Rf_top
    | Rf_count
    | Rf_read
    | Rf_word
    | Rf_prim
    | Rf_ret1
    | Rf_ret2
    | Rf_b1
    | Rf_b2
    | Rf_b3
    | Rf_b4
    | Rf_b5
    | Rf_b6
    | Rg_fill
    | Op_check
    | Op_claim
    | Fr_index
    | Fr_pos
    | Fr_files
    | Fr_data
    | Fr_header
    | Fr_last
    | Fr_char
    | Iv_start
    | Iv_bytes
    | Bs_fill
    | Iv_magic
    | Iv_len
    | Iv_nobj
    | Iv_words
    | Iv_reserve
    | Iv_code
    | Iv_int
    | Iv_shared
    | Iv_shared_got
    | Iv_block32
    | Iv_block
    | Iv_block2
    | Iv_store
    | Iv_spill
    | Iv_spill2
    | Iv_pop
    | Iv_pop1
    | Iv_pop2
    | Iv_strlen
    | Iv_string
    | Iv_string2
    | Iv_strbyte
    | Iv_double
    | Iv_double2
    | Iv_darray_n
    | Iv_darray2
    | Iv_darray_elem
    | Iv_darray_hi
    | Iv_name
    | Iv_custom
    | Iv_cn
    | Iv_c1
    | Iv_c2
    | Iv_c3
    | Iv_c4
    | Iv_c5
    | Iv_done
    | Iv_done2
    | Otag_header
    | Dcas_read
    | Ud_dummy
    | Ud_value
    | Rnv_root
    | Rnv_2
    | Rnv_3
    | Rnv_4
    | Rnv_5
    | Rnv_6
    | Rnv_7
    | Cc_fd
    | Cc_slot
    | Ab_a2
    | Ab_o2
    | Ab_len
    | Ab_header
    | Ios_header
    | Ios_last
    | Ios_read
    | Fi_header
    | Fi_word
    | Fi_digit
    | Fi_alloc
    | Fi_radix
    | Bc_dims
    | Bc_length
    | Bc_w1
    | Bc_w2
    | Bc_w3
    | Bc_w4
    | Bc_w5
    | Floatblock_element
    | Floatblock_lo
    | Floatblock_hi
    | Floatblock_next
    | Getfloat_read
    | Getfloat_lo
    | Getfloat_hi
    | Setfloat_read
    | Setfloat_lo
    | Setfloat_hi
    | Cmp_item
    | Cmp_long_block
    | Cmp_block_long
    | Cmp_header1
    | Cmp_header2
    | Cmp_push0
    | Cmp_push1
    | Cmp_push2
    | Cmp_push3
    | Cmp_descend
    | Cmp_field1
    | Cmp_field2
    | Cmp_next
    | Cmp_next_index
    | Cmp_next_size
    | Cmp_next_v1
    | Cmp_next_v2
    | Cmp_string_length1
    | Cmp_string_length2
    | Cmp_string_word
    | Cmp_string_w1
    | Cmp_string_w2
    | Cmp_double
    | Cmp_double_lo1
    | Cmp_double_hi1
    | Cmp_double_lo2
    | Cmp_double_hi2
    | Cmp_custom1
    | Cmp_custom2
    | Cmp_boxed_lo1
    | Cmp_boxed_hi1
    | Cmp_boxed_lo2
    | Cmp_boxed_hi2
    | Cmp_done
    | Hash_seed
    | Hash_obj
    | Hash_loop
    | Hash_value
    | Hash_dispatch
    | Hash_header
    | Hash_forward
    | Hash_object
    | Hash_custom
    | Hash_custom_lo
    | Hash_custom_hi
    | Hash_closinfo
    | Hash_closure_field
    | Hash_closure_read
    | Hash_enqueue
    | Hash_enqueue_write
    | Hash_string_last
    | Hash_string_word
    | Hash_string_read
    | Hash_string_tail
    | Hash_string_length
    | Hash_double_lo
    | Hash_double_hi
    | Hash_double_array
    | Mix1
    | Mix2
    | Mix3
    | Hash_final1
    | Hash_final2
    | Hash_final3
    | Halted
  [@@deriving compare, enumerate, sexp_of]
end

(* Where caml_hash's mix subroutine returns to. *)
module Mix_return = struct
  let loop = 0
  let redispatch = 1
  let closinfo = 2
  let closure_field = 3
  let enqueue = 4
  let string_word = 5
  let string_length = 6
  let double_hi = 7
  let double_done = 8
end

(* Where a micro-sequence goes when it has finished. *)
(* Where the collector's forwarding subroutine returns to. *)
module Gc_return = struct
  let accu = 0
  let env = 1
  let globals = 2
  let stack = 3
  let field = 4
  let ephemeron = 5 (* an ephemeron's data, now that its keys are live *)
end

module After = struct
  let fetch = 0
  let jump = 1
  let return = 2
  let closurerec = 3 (* more functions of a CLOSUREREC to fill in *)
  let perform = 4 (* the second half of PERFORM's writes *)
  let parent = 5 (* switch to the parent stack *)
  let reperform = 6 (* REPERFORMTERM's last write, then the parent *)
  let resume = 7 (* switch to the resumed stack *)
end

let op o = of_int ~width:8 (Opcode.to_int o)
let nth base n = op (Option.value_exn (Opcode.of_int (Opcode.to_int base + n)))
let val_int n = of_int ~width:w (Layout.val_int n)
let val_unit = val_int 0
let val_bool b = mux2 b (val_int 1) (val_int 0)

(* Tagged integer arithmetic, as in runtime/caml/mlvalues.h. *)
let long_val v = sra v 1
let val_long n = sll n 1 |: one w

(* Pointers are byte addresses; memory is word-addressed. *)
let word_of v = srl v 2
let pointer word = sll word 2
let code_pointer pc = of_int ~width:w Layout.code_pointer_base |: sll pc 2
let pc_of_code_pointer v = uresize (sel_bottom (srl v 2) Layout.code_bits) w
let header ~size ~tag = sll size 10 |: tag
let closure_tag = of_int ~width:w Layout.closure_tag
let closinfo ~delta = of_int ~width:w (Layout.closinfo ~arity:0 ~delta)

(* Make_closinfo(0, delta) for a [delta] known only at run time. *)
let closinfo_of delta = sll delta 1 |: one w
let infix_tag = of_int ~width:w Layout.infix_tag

(* The lowest sp an instruction may start with: the bottom of the stack plus
   room for the largest single push (RESTART re-pushing its arguments). A
   fiber's stack, much smaller, keeps less in reserve. *)
let main_limit (l : Layout.t) = Layout.stack_top l - Layout.main_stack_words l + 256
let fiber_margin = 64

let limit_of (l : Layout.t) r =
  mux2
    (r ==:. Layout.main_record l)
    (of_int ~width:w (main_limit l))
    (r +:. (Layout.record_words - l.fiber_words + fiber_margin))
;;

let stack_handle r = pointer r +:. 1

(* The record of fiber slot [s], or of the main stack for s = fiber_slots. *)
let record_of_slot (l : Layout.t) s =
  let log2 = Int.ceil_log2 l.fiber_words in
  assert (1 lsl log2 = l.fiber_words);
  mux2
    (s ==:. l.fiber_slots)
    (of_int ~width:w (Layout.main_record l))
    (of_int ~width:w (Layout.fiber_base l - Layout.record_words) +: sll (s +:. 1) log2)
;;

(* Heap words a host call may allocate. *)
let host_reserve = 256

let create
  ~(layout : Layout.t)
  ?(semispace_words = Layout.semispace_words layout)
  ?(clock_hz = 50_000_000)
  ?(drop = [])
  (i : _ I.t)
  : _ O.t
  =
  let l = layout in
  assert ((2 * semispace_words) + Layout.heap_start <= Layout.fiber_base l);
  let limit_of = limit_of l
  and record_of_slot = record_of_slot l
  and main_limit = main_limit l in
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  (* While the memory stalls, nothing changes: every register keeps its
     value and the same requests go out again until they're served. *)
  let enable = ~:(i.stall) in
  let sm = State_machine.create ~enable (module State) spec in
  (* For measuring (generate.exe part core-without ...): states whose names
     start with one of [drop] lose their logic. Never used in a real build. *)
  let sm =
    let dropped st =
      let name = Sexp.to_string (State.sexp_of_t st) in
      List.exists drop ~f:(fun prefix -> String.is_prefix name ~prefix)
    in
    { sm with
      switch =
        (fun ?default arms ->
          sm.switch ?default (List.map arms ~f:(fun (st, body) -> if dropped st then st, [] else st, body)))
    }
  in
  let vreg ~width = Variable.reg ~enable spec ~width in
  let reg () = vreg ~width:w in
  let flag () = vreg ~width:1 in
  let pc = reg () in
  let accu = reg () in
  let sp = reg () in
  let env = reg () in
  let extra_args = reg () in
  let heap = reg () in
  let globals = reg () in
  let opcode = vreg ~width:8 in
  let unimplemented = flag () in
  let uncaught = flag () in
  (* The current exception handler as an offset (in words, <= 0) from the top
     of the stack, or 1 when there is none: domain_state->trap_sp_off. *)
  let trap_off = reg () in
  (* Effects, as in runtime/interp.c: the current stack's record (its high
     end) and the lowest sp an instruction may start with there. *)
  let cur_rec = reg () in
  let cur_limit = reg () in
  (* A stack switch in progress: the stack being left and the one being
     entered, which handler to call there (0 handle_value, 1 handle_exn,
     2 handle_effect), the continuation, RESUME's function, argument and
     last fiber, and RESUMETERM or REPERFORMTERM's frame size. [fx_raise]:
     resume by raising [fx_arg] (an unhandled REPERFORMTERM); [fx_unhandled]:
     the host is preparing that. *)
  (* GETPUBMET and GETDYNMET: the object's method table and the binary
     search's bounds and midpoint. *)
  let m_meths = reg () in
  let m_li = reg () in
  let m_hi = reg () in
  let m_mi = reg () in
  let fx_old = reg () in
  let fx_parent = reg () in
  let fx_kind = vreg ~width:2 in
  let fx_cont = reg () in
  let fx_fn = reg () in
  let fx_arg = reg () in
  let fx_tail = reg () in
  let fx_n = reg () in
  let fx_raise = flag () in
  let fx_unhandled = flag () in
  let oo_id = reg () in
  (* CLOSUREREC with several functions: the block, the function being filled
     in and its field offset (3i), the table of code offsets, and envofs. *)
  let rec_blk = reg () in
  let rec_i = reg () in
  let rec_n = reg () in
  let rec_k = reg () in
  let rec_table = reg () in
  let rec_envofs = reg () in
  (* DIVINT and MODINT: a shift-and-subtract divider on magnitudes. *)
  let div_n = reg () in
  let div_d = reg () in
  let div_q = reg () in
  let div_r = reg () in
  let div_count = vreg ~width:6 in
  let div_negative_q = flag () in
  let div_negative_r = flag () in
  let div_mod = flag () in
  (* SWITCH: number of integer cases, and the table index. *)
  let switch_nint = reg () in
  let switch_index = reg () in
  (* Byte access: which byte of the word (little-endian), and the value. *)
  let byte_lane = vreg ~width:2 in
  let byte_value = vreg ~width:8 in
  let load_byte = flag () in
  (* Bounds-checked byte access: a store rather than a load. *)
  let prim_store = flag () in
  (* caml_blit_string/bytes: byte addresses, bytes left, direction. *)
  (* The byte stream (Bs_fill): a cursor, the word it is in (cached), and
     where a refill returns to (bs_returns). One byte multiplexer, one
     cache, one read path for every byte-at-a-time reader. *)
  let bs_addr = reg () in
  let bs_word = reg () in
  let bs_word_addr = reg () in
  let bs_valid = flag () in
  let bs_ret = vreg ~width:4 in
  (* The byte blit's source is the byte stream's cursor. *)
  let bl_src = bs_addr in
  let bl_dst = reg () in
  let bl_len = reg () in
  let bl_down = flag () in
  let bl_words = flag () in
  (* Weak arrays and ephemerons: whether a read is a check (bool) rather
     than a get (option), and how many stack words the call pops. *)
  let weak_check = flag () in
  let weak_pop = vreg ~width:2 in
  (* Boxed integers (Primitive.Boxed): kind and operation, the second
     operand's value, both operands as 64 bits (32-bit kinds sign-extended),
     partial products, a 64-bit divider and the result. *)
  let bx_kind = vreg ~width:2 in
  let bx_op = vreg ~width:5 in
  let bx_b = reg () in
  let a_lo = reg ()
  and a_hi = reg ()
  and b_lo = reg ()
  and b_hi = reg () in
  let bx_p0 = vreg ~width:64 in
  let bx_p1 = reg ()
  and bx_p2 = reg () in
  let bx_r = vreg ~width:64 in
  let dv_n = vreg ~width:64
  and dv_d = vreg ~width:64
  and dv_q = vreg ~width:64
  and dv_r = vreg ~width:64 in
  let dv_count = vreg ~width:7 in
  let dv_negq = flag ()
  and dv_negr = flag () in
  let raise_after_load = flag () in
  (* Garbage collector. The current semispace is [from_lo, from_hi); the other
     is [to_lo, to_hi), and they swap after each collection. [fv] is the value
     being forwarded, [fwd_offset] the offset of an infix pointer within its
     closure. *)
  let from_lo = reg () in
  let from_hi = reg () in
  let to_lo = reg () in
  let to_hi = reg () in
  let to_free = reg () in
  let fv = reg () in
  let fwd_offset = reg () in
  let fwd_header = reg () in
  let fwd_new = reg () in
  let gc_ret = vreg ~width:3 in
  let gc_index = reg () in
  let gc_end = reg () in
  let gc_slot = reg () in
  let scan = reg () in
  let scan_field = reg () in
  let scan_end = reg () in
  let scan_next = reg () in
  (* Weak blocks met by the scan: a list through their link fields (as
     ints), then the pass that clears their dead keys: the block, its size,
     the key, the next block, whether a key was cleared, the key's value and
     an infix offset. *)
  let weak_head = reg () in
  let wk_b = reg () in
  let wk_size = reg () in
  let wk_k = reg () in
  let wk_cleared = flag () in
  let wk_v = reg () in
  let wk_off = reg () in
  (* The ephemeron pass: the block, its size and data, the key, and whether
     the pass made anything live. *)
  let ep_cur = reg () in
  let ep_size = reg () in
  let ep_data = reg () in
  let ep_k = reg () in
  let ep_v = reg () in
  let ep_progress = flag () in
  let gc_rd = reg () in
  let gc_wr = reg () in
  let gc_left = reg () in
  let gc_pending = flag () in
  let retrying = flag () in
  let out_of_memory = flag () in
  let collections = reg () in
  (* A host call in progress: stack words to pop and instruction length. *)
  let host_pop = reg () in
  let host_length = reg () in
  let host_need = reg () in
  (* Hardware primitives: an array index, or a string's size in words. *)
  let prim_index = reg () in
  (* Block, array and byte primitives: operands, an address, a count, and
     the stack words to pop at the end. *)
  let p_a = reg () in
  let p_b = reg () in
  let p_c = reg () in
  let p_addr = reg () in
  let p_count = reg () in
  let p_pop = reg () in
  (* The lexer (runtime/lexing.c): the 11 tables' pointers; the lexbuf and
     its fields (numbers untagged) kept here until the end; the automaton's
     state; and the memory-move subroutine's pc, destination, current
     position (or none) and return point. *)
  let lx_tables = Array.init 11 ~f:(fun _ -> reg ()) in
  let lx_lexbuf = reg () in
  let lx_buffer = reg () in
  let lx_len = reg () in
  let lx_curr = reg () in
  let lx_last_pos = reg () in
  let lx_last_action = reg () in
  let lx_eof = reg () in
  let lx_mem = reg () in
  let lx_start = reg () in
  let lx_start_set = flag () in
  let lx_new = flag () in
  let lx_state = reg () in
  let lx_pstate = reg () in
  let lx_base = reg () in
  let lx_bt = reg () in
  let lx_c = reg () in
  let lx_bc = reg () in
  let lx_result = reg () in
  let lx_fail = flag () in
  let lx_i = vreg ~width:5 in
  let lx_half = flag () in
  let lx_lane = vreg ~width:2 in
  let lx_run_pc = reg () in
  let lx_run_dst = reg () in
  let lx_run_some = flag () in
  let lx_ret = vreg ~width:2 in
  (* Channel primitives on the console: which (0 flush, 1 a character, 2
     bytes from memory) and how many arguments, for the host if not. *)
  let ch_kind = vreg ~width:3 (* and 3 a character in, 4 bytes in *) in
  let ch_nargs = reg () in
  (* The console's mode (the stdio register) when the call began; the
     channel's fd; a file's read position; a byte copy that's a read,
     answering how many bytes. *)
  let ch_stdio = flag () in
  let ch_fd = reg () in
  let fr_pos = reg () in
  let bl_input = flag () in
  let bl_n = reg () in
  (* How many stack words a byte copy pops at the end (beyond accu). *)
  let bl_pop = reg () in
  (* Bigarray views and blits (Bs_, Bb_ states): the second argument's turn;
     whether the bigarray is a view; log2 of an element's size; its parent
     and byte offset. *)
  let ba_second = flag () in
  let ba_view = flag () in
  let ba_shift = reg () in
  let ba_parent = reg () in
  let ba_ofs = reg () in
  (* caml_reify_bytecode (Rf_ states): the code's word address (in its
     bigarray), its length in words, where it goes, the word being copied,
     where the next instruction starts, a primitive's operand to renumber,
     and an operand that the instruction's length depends on (1 SWITCH,
     2 CLOSUREREC) next. *)
  let rf_src = reg () in
  let rf_n = reg () in
  let rf_base = reg () in
  let rf_k = reg () in
  let rf_next = reg () in
  let rf_prim = reg () in
  let rf_special = vreg ~width:2 in
  let rf_count = reg () in
  (* Floats (Fl_ states): which primitive (its index in
     [Primitive.float_kinds]), the second argument, the operands' bits and
     the result's. *)
  let fl_kind = vreg ~width:5 in
  let fl_b = reg () in
  let fa = vreg ~width:64 in
  let fb = vreg ~width:64 in
  let fl_r = vreg ~width:64 in
  let fpu_start = Variable.wire ~default:gnd in
  let fpu_op = vreg ~width:3 in
  (* x ** n, n an integer (Powi), for caml_power_float. *)
  let powi_start = Variable.wire ~default:gnd in
  (* A call into the firmware (Fw_ states): which entry, how many arguments,
     and an address read from memory, registered before it is used as one. *)
  let fw_k = vreg ~width:8 in
  let fw_n = vreg ~width:3 in
  let fw_addr = reg () in
  (* Sys.time: cycles since reset, over the clock's rate. *)
  let cycles = Variable.reg spec ~width:64 in
  compile [ cycles <-- cycles.value +:. 1 ];
  let powi_n = vreg ~width:8 in
  let powi =
    Powi.create
      { Powi.I.clock = i.clock; clear = i.clear; start = powi_start.value; x = fa.value; n = powi_n.value }
  in
  (* float_of_string (Fs_ states): the digits as an integer, how many are
     significant, how many after the point, where we are (0 the integer
     part, 1 the fraction, 2 the exponent's sign, 3 its digits), the
     exponent and its sign, the number's sign. *)
  let fs_mant = vreg ~width:64 in
  let fs_digits = vreg ~width:6 in
  let fs_frac = reg () in
  let fs_phase = vreg ~width:2 in
  let fs_exp = reg () in
  let fs_exp_neg = flag () in
  let fs_exp_digits = flag () in
  let fs_neg = flag () in
  let fs_any = flag () in
  (* format_float (Ff_ states): the format's length, the precision, the
     formatter, its answer, and the string's words written so far. *)
  let ff_length = reg () in
  let ff_precision = vreg ~width:7 in
  let ff_style = vreg ~width:2 in
  let ff_start = Variable.wire ~default:gnd in
  let fmt =
    Fmt_float.create
      { Fmt_float.I.clock = i.clock
      ; clear = i.clear
      ; start = ff_start.value
      ; x = fa.value
      ; style = ff_style.value
      ; precision = sel_bottom ff_precision.value 5
      }
  in
  let ff_chars = vreg ~width:256 in
  let ff_len = vreg ~width:6 in
  let ff_k = reg () in
  let fpu =
    Fpu.create
      { Fpu.I.clock = i.clock
      ; clear = i.clear
      ; start = fpu_start.value
      ; op = fpu_op.value
      ; a = fa.value
      ; b = fb.value
      }
  in
  (* input_value (Iv_ states): the stream's byte address, a one-word cache
     of it, where a byte read returns to, a big-endian number being read
     (how many bytes left, and where to go after), the header's fields, the
     heap pointer to go back to, the objects' table and their count, the
     stack of fields to fill (its base and top) and the current ones (the
     next field's address and how many), the value to store, and the
     strings', doubles' and custom blocks' work. *)
  let iv_n = vreg ~width:4 in
  let iv_acc = vreg ~width:64 in
  let iv_after = vreg ~width:4 in
  let iv_len = reg () in
  let iv_nobj = reg () in
  let iv_words = reg () in
  let iv_heap0 = reg () in
  let iv_table = reg () in
  let iv_count = reg () in
  let iv_stack = reg () in
  let iv_ssp = reg () in
  let iv_dest = reg () in
  let iv_cnt = reg () in
  let iv_result = reg () in
  let iv_v = reg () in
  let iv_push = flag () in
  let iv_new_dest = reg () in
  let iv_new_cnt = reg () in
  let iv_code = vreg ~width:8 in
  let iv_tag = vreg ~width:8 in
  let iv_size = reg () in
  let iv_strlen = reg () in
  let iv_strw = reg () in
  let iv_strk = reg () in
  let iv_strwords = reg () in
  let iv_word = reg () in
  let iv_little = flag () in
  let iv_dn = reg () in
  let iv_dw = reg () in
  let iv_name = vreg ~width:16 in
  let iv_name_len = vreg ~width:3 in
  let iv_with_len = flag () in
  (* getenv: the option form?, the word being compared, and the argument's
     and the entry's words. *)
  (* The table search's kind (Ge_kind) and the table's first word. *)
  let ge_kind = vreg ~width:3 in
  let ge_table0 = reg () in
  let ge_k = reg () in
  let ge_word = reg () in
  (* int_of_string's sign; format_int's characters so far (the last in
     the low byte), how many, power of ten and digit. *)
  let ios_neg = flag () in
  let fi_buf = vreg ~width:96 in
  let fi_len = vreg ~width:4 in
  let fi_k = vreg ~width:4 in
  let fi_digit = vreg ~width:4 in
  let fi_started = flag () in
  (* format_int's %x (1), %X (2), %o (3) (Fi_radix) *)
  let fi_radix = vreg ~width:2 in
  (* caml_hash (runtime/hash.c): the rolling hash, values still to count,
     queue limit and positions (the queue is scratch space at [heap]), the
     value being hashed with its size, loop index and end, string length, a
     temporary, a double's address, and the mix subroutine's input, product
     and return point. *)
  let h_hash = reg () in
  let h_num = reg () in
  let h_sz = reg () in
  let h_rd = reg () in
  let h_wr = reg () in
  let h_v = reg () in
  let h_size = reg () in
  let h_idx = reg () in
  let h_end = reg () in
  let h_len = reg () in
  let h_tmp = reg () in
  let h_daddr = reg () in
  let h_int64 = flag () in
  let h_darr = flag () in
  let mix_d = reg () in
  let mix_p = reg () in
  let mix_ret = vreg ~width:4 in
  (* Flat float blocks: the block, the element being copied and the count,
     and the boxed float it comes from (or, for GETFLOATFIELD and
     SETFLOATFIELD, the flat field's address). *)
  (* caml_compare: the values being compared, their tags and sizes, the work
     stack depth (entries of 4 words at [heap]) and the current entry,
     indices, string lengths, temporaries, the kind of comparison (0 compare,
     1 equal, 2 notequal, 3 lessthan, 4 lessequal, 5 greaterthan,
     6 greaterequal) and the result. *)
  let c_v1 = reg () in
  let c_v2 = reg () in
  let c_t1 = reg () in
  let c_s1 = reg () in
  let c_s2 = reg () in
  let c_sp = reg () in
  let c_top = reg () in
  let c_idx = reg () in
  let c_n = reg () in
  let c_len1 = reg () in
  let c_len2 = reg () in
  let c_w1 = reg () in
  let c_lo1 = reg () in
  let c_hi1 = reg () in
  let c_lo2 = reg () in
  let c_int64 = flag () in
  let c_kind = vreg ~width:3 in
  let c_res = reg () in
  let c_unordered = flag () in
  let fb_blk = reg () in
  let fb_i = reg () in
  let fb_n = reg () in
  let fb_src = reg () in
  (* Operands kept for [Execute2] and [Execute3]. *)
  let arg1 = reg () in
  let call = reg () in
  let arg2 = reg () in
  (* A memory access whose address depends on the instruction's operand is
     done a cycle later, from registers: the operand comes straight out of the
     code RAM, and adding it to sp or globals in the same cycle as addressing
     the data RAM was the critical path (11 ns). [load_field] chains a second
     load, for GETGLOBALFIELD. *)
  let mem_addr = reg () in
  let mem_wdata = reg () in
  let mem_store = flag () in
  let load_field = flag () in
  let field_offset = reg () in
  (* MULINT is pipelined: operands, product and a second product register, so
     that synthesis can put all three inside the DSP blocks. Without this, the
     path from the stack RAM through two cascaded DSPs to [accu] took 15.6 ns
     on Vivado, against a 10 ns clock. *)
  let mul_a = reg () in
  let mul_b = reg () in
  let mul_p1 = reg () in
  let mul_p2 = reg () in
  (* MAKEBLOCK in progress: header word address, size, next field. *)
  let blk = reg () in
  let blk_size = reg () in
  let blk_field = reg () in
  (* The micro-sequence: copy, then writes, then [after]. *)
  let copy_rd = reg () in
  let copy_wr = reg () in
  let copy_left = reg () in
  let copy_down = flag () in
  let copy_pending = flag () in
  let wr_addr = Array.init 4 ~f:(fun _ -> reg ()) in
  let wr_val = Array.init 4 ~f:(fun _ -> reg ()) in
  let wr_count = vreg ~width:3 in
  let wr_index = vreg ~width:3 in
  let after = vreg ~width:3 in
  let jump_closure = reg () in
  (* Memory ports, driven from the state machine below. An address of all
     ones means no read this cycle. *)
  let wire width = Variable.wire ~default:(zero width) in
  let no_read = ones w in
  let code_raddr = Variable.wire ~default:no_read in
  let data_raddr = Variable.wire ~default:no_read in
  let data_we = Variable.wire ~default:gnd in
  let data_waddr = wire w in
  let data_wdata = wire w in
  let code_we = Variable.wire ~default:gnd in
  let code_waddr = wire w in
  let code_wdata = wire w in
  let io_addr = wire 16 in
  let io_re = Variable.wire ~default:gnd in
  let io_we = Variable.wire ~default:gnd in
  let io_wdata = wire w in
  let running = ~:(sm.is Idle) &: ~:(sm.is Halted) &: ~:(sm.is Host_call) in
  let code_q = i.code_q in
  let data_q = i.data_q in
  (* Operand and stack top, valid in [Execute]. *)
  let arg = code_q in

  let stk = data_q in
  let write addr data = [ data_we <-- vdd; data_waddr <-- addr; data_wdata <-- data ] in
  let push = write (sp.value -:. 1) accu.value @ [ sp <-- sp.value -:. 1 ] in
  let next n = [ pc <-- pc.value +:. n; sm.set_next Fetch ] in
  (* Read [addr] and move it into the accumulator in [Load]. *)
  let load addr = [ data_raddr <-- addr; sm.set_next Load ] in
  (* The same, and a store, via the [Memory] state, for operand-derived
     addresses. *)
  let load_late addr = [ mem_addr <-- addr; mem_store <--. 0; sm.set_next Memory ] in
  let store_late addr data =
    [ mem_addr <-- addr; mem_wdata <-- data; mem_store <--. 1; sm.set_next Memory ]
  in
  (* The open files' table (Primitive.Static), and whether an fd is one. *)
  let fd_table = of_int ~width:w (Layout.static_base l + Primitive.Static.fd_table) in
  let is_file_fd fd =
    if l.static_words = 0
    then gnd
    else
      (fd >=:. Primitive.Static.first_fd)
      &: (fd <:. Primitive.Static.first_fd + Primitive.Static.fd_slots)
  in
  (* The table search's kinds (Ge_ states). *)
  let ge_getenv = 0
  and ge_getenv_opt = 1
  and ge_file_exists = 2
  and ge_directory_exists = 3
  and ge_read_directory = 4
  and ge_sys_open = 5 in
  (* Static answers (Primitive.Static): the word at the static area's
     [arg - base], popping [n - 1] arguments. *)
  let is_static id =
    (id >=:. Primitive.Static.base) &: (id <:. Primitive.Static.base + Primitive.Static.count)
  in
  let static_answer ~arg ~n =
    load_late (of_int ~width:w (Layout.static_base l) +: arg -:. Primitive.Static.base)
    @ [ sp <-- sp.value +:. (n - 1); pc <-- pc.value +:. 2 ]
  in
  (* Start a micro-sequence: copy [count] words from [src] to [dst] (if
     [copy] is given), then perform [writes], then go to [after_]. *)
  let sequence ?copy ?(writes = []) after_ =
    let copy =
      match copy with
      | None -> [ copy_left <--. 0 ]
      | Some (`Up, src, dst, count) ->
        [ copy_rd <-- src; copy_wr <-- dst; copy_left <-- count; copy_down <--. 0 ]
      | Some (`Down, src, dst, count) ->
        (* Highest word first, for overlapping copies to higher addresses. *)
        [ copy_rd <-- src +: count -:. 1
        ; copy_wr <-- dst +: count -:. 1
        ; copy_left <-- count
        ; copy_down <--. 1
        ]
    in
    assert (List.length writes <= 4);
    copy
    @ List.concat_mapi writes ~f:(fun n (addr, value) ->
      [ wr_addr.(n) <-- addr; wr_val.(n) <-- value ])
    @ [ wr_count <--. List.length writes
      ; wr_index <--. 0
      ; copy_pending <--. 0
      ; after <--. after_
      ; sm.set_next Copy
      ]
  in
  let finish_sequence =
    switch
      after.value
      [ of_int ~width:3 After.fetch, [ sm.set_next Fetch ]
      ; of_int ~width:3 After.jump, [ sm.set_next Jump ]
      ; of_int ~width:3 After.return, [ sm.set_next Return0 ]
      ; of_int ~width:3 After.closurerec, [ sm.set_next Rec_next ]
      ; of_int ~width:3 After.perform, [ sm.set_next Perform2 ]
      ; of_int ~width:3 After.parent, [ sm.set_next Parent0 ]
      ; of_int ~width:3 After.reperform, [ sm.set_next Reperform3 ]
      ; of_int ~width:3 After.resume, [ sm.set_next Resume3 ]
      ]
  in
  (* Decode: the stack slot each instruction reads, relative to sp. The
     opcode arrives late in the cycle (straight from the code RAM), so rather
     than adding the offset to sp after decoding, compute sp+0 .. sp+7 in
     parallel and let the opcode only select one. *)
  let stack_read_address opc =
    let offset =
      List.init 8 ~f:(fun n -> nth ACC0 n, n)
      @ List.init 7 ~f:(fun n -> nth PUSHACC1 n, n)
      @ [ op POPTRAP, 1 ]
      |> List.fold ~init:(zero 3) ~f:(fun acc (o, n) ->
        mux2 (opc ==: o) (of_int ~width:3 n) acc)
    in
    (* [keep] stops Vivado sharing the eight adders as sp + mux(offset), which
       put a carry chain back after the opcode. *)
    mux
      offset
      (List.init 8 ~f:(fun n ->
         add_attribute (wireof (sp.value +:. n)) (Rtl_attribute.Vivado.keep true)))
  in
  let consts base f = List.init 4 ~f:(fun n -> nth base n, f n) in
  (* Binary integer operations: accu <- accu op *sp++. *)
  let binop f = [ accu <-- f accu.value stk; sp <-- sp.value +:. 1 ] @ next 1 in
  (* Allocation of [words] words (header included): collect first if they
     don't fit, and give up if they still don't after a collection. *)
  let room = from_hi.value -: heap.value (* one subtractor for every site *) in
  let allocate ~words body =
    [ if_
        (words >: room)
        [ if_ retrying.value [ out_of_memory <--. 1; sm.set_next Halted ] [ sm.set_next Gc_start ] ]
        body
    ]
  in
  (* A block pointer (not an int, not a code pointer). *)
  let is_block v = ~:(lsb v) &: ~:(msb v) in
  let atom0 = of_int ~width:w (Layout.atom 0) in
  let tag_of hd = sel_bottom hd 8 in
  let size_of hd = uresize (srl hd 10) w in
  (* Allocate [n] + 1 words at [heap]: header [hd], then a copy of [n] words
     from [src], and return the block, popping [pop] stack words. *)
  let alloc_copy ~n ~hd ~src ~pop =
    allocate
      ~words:(n +:. 1)
      (sequence ~copy:(`Up, src, heap.value +:. 1, n) ~writes:[ heap.value, hd ] After.fetch
       @ [ accu <-- pointer (heap.value +:. 1)
         ; heap <-- heap.value +:. 1 +: n
         ; sp <-- sp.value +:. pop
         ; pc <-- pc.value +:. 2
         ])
  in
  (* The lexer's table reads: a 16-bit entry [i] of the table at byte
     address [t] (signed or not), or a byte; the value arrives in the next
     state. *)
  let lx_short_value = mux2 lx_half.value (sel_top data_q 16) (sel_bottom data_q 16) in
  let lx_signed = sresize lx_short_value w in
  let lx_unsigned = uresize lx_short_value w in
  let lx_byte = uresize (mux lx_lane.value (split_lsb ~part_width:8 data_q)) w in
  let lx_read_short t i next =
    let a = t +: sll i 1 in
    [ data_raddr <-- word_of a; lx_half <-- a.:(1); sm.set_next next ]
  in
  let lx_read_byte t i next =
    let a = t +: i in
    [ data_raddr <-- word_of a; lx_lane <-- sel_bottom a 2; sm.set_next next ]
  in
  let lx_ret_finish = 0
  and lx_ret_bt = 1
  and lx_ret_after = 2 in
  let lx_run ~pc ~some ~ret =
    [ lx_run_pc <-- pc; lx_run_some <--. Bool.to_int some; lx_ret <--. ret; sm.set_next Lx_run ]
  in
  (* Start MIX(h, d), returning to [ret] afterwards. *)
  let mix d ret = [ mix_d <-- d; mix_ret <--. ret; sm.set_next Mix1 ] in
  let rotl x n = sll x n |: srl x (w - n) in
  let is_primitive id prims =
    List.fold prims ~init:gnd ~f:(fun acc p -> acc |: (id ==:. Primitive.id p))
  in
  (* The comparison kind of a compare primitive, or 7 if [id] isn't one. *)
  let compare_kind id =
    List.fold
      Primitive.
        [ Compare, 0; Equal, 1; Notequal, 2; Lessthan, 3; Lessequal, 4; Greaterthan, 5
        ; Greaterequal, 6; String_compare, 0; String_equal, 1; String_notequal, 2
        ; String_lessthan, 3; String_lessequal, 4; String_greaterthan, 5
        ; String_greaterequal, 6 ]
      ~init:(of_int ~width:4 7)
      ~f:(fun acc (p, k) -> mux2 (id ==:. Primitive.id p) (of_int ~width:4 k) acc)
  in
  (* Boxed integers: is [id] one, and the sequence that starts it. *)
  let boxed_ids = 32 * List.length Primitive.Boxed.all_of_kind in
  let is_boxed id = (id >=:. Primitive.Boxed.base) &: (id <:. Primitive.Boxed.base + boxed_ids) in
  let box_op o = of_int ~width:5 (Primitive.Boxed.op_index o) in
  let box_kind k = of_int ~width:2 (Primitive.Boxed.kind_index k) in
  let op_is ops = List.fold ops ~init:gnd ~f:(fun acc o -> acc |: (bx_op.value ==: box_op o)) in
  let kind64 = bx_kind.value ==: box_kind Int64 in
  let sext x = mux2 (msb x) (ones w) (zero w) in
  let binary = op_is Primitive.Boxed.[ Add; Sub; Mul; Div; Mod; And; Or; Xor; Shift_left; Shift_right; Shift_right_unsigned; Compare ] in
  let shift = op_is Primitive.Boxed.[ Shift_left; Shift_right; Shift_right_unsigned ] in
  (* The first operand is this kind's box, unless it's an int (of_int) or a
     32-bit box (of_int32, of_nativeint). *)
  let src64 = kind64 &: ~:(op_is Primitive.Boxed.[ Of_int32; Of_nativeint ]) in
  let boxed_start ~stk id =
    let k = id -:. Primitive.Boxed.base in
    let op = sel_bottom k 5 in
    [ bx_kind <-- k.:[6, 5]
    ; bx_op <-- op
    ; bx_b <-- stk
    ; if_
        (op ==: box_op Of_int)
        [ a_lo <-- long_val accu.value
        ; a_hi <-- sext (long_val accu.value)
        ; sm.set_next Box_compute
        ]
        [ data_raddr <-- word_of accu.value +:. 1; sm.set_next Box_a1 ]
    ]
  in
  (* After the first operand: the second, if any. *)
  let box_after_a =
    [ if_
        binary
        [ if_
            shift
            [ b_lo <-- long_val bx_b.value
            ; b_hi <-- sext (long_val bx_b.value)
            ; sm.set_next Box_compute
            ]
            [ data_raddr <-- word_of bx_b.value +:. 1; sm.set_next Box_b1 ]
        ]
        [ sm.set_next Box_compute ]
    ]
  in
  (* A pointer into the semispace being collected. *)
  let is_from_pointer v =
    (sel_bottom v 2 ==:. 0)
    &: ~:(msb v)
    &: (word_of v >=: from_lo.value)
    &: (word_of v <: from_hi.value)
  in
  (* Weak arrays and ephemerons: [link; data; key 0; ...], header colour
     Layout.weak_colour (see the collector's weak pass); an empty slot holds
     Atom(251). Key [i] is word 2 + i; data is word 1.
     The slot's address goes through [mem_addr] when it comes from the stack
     (as for GETFIELD), keeping the RAM's output off the address path. *)
  let ephe_none = of_int ~width:w (Layout.atom 251) in
  let weak_read ~addr ~check ~pop =
    [ mem_addr <-- addr
    ; weak_check <-- check
    ; weak_pop <--. pop
    ; sm.set_next Weak_read
    ]
  in
  (* Hand a C call with [nargs] arguments (accu and the stack) to the host. *)
  (* Every fallback to the host goes through Host_check: one standalone
     test and one allocation check, rather than one at each of ~65 sites. *)
  let host_call ~nargs ~length =
    [ host_pop <-- nargs -:. 1; host_length <--. length; sm.set_next Host_check ]
  in
  (* caml_reify_bytecode's helpers: a code write; a static area word; an
     instruction's length (0: not an opcode), the operands SWITCH and
     CLOSUREREC add to it aside; the C_CALLs (operand 1, or 2 for C_CALLN);
     the number of the program's primitives. *)
  let write_code addr data = [ code_we <-- vdd; code_waddr <-- addr; code_wdata <-- data ] in
  let static_word slot = of_int ~width:w (Layout.static_base l + slot) in
  let rf_length op =
    mux
      op
      (List.init 256 ~f:(fun n ->
         of_int
           ~width:3
           (match Opcode.of_int n with
            | None -> 0
            | Some o ->
              (match Opcode.shape o with
               | Switch -> 2
               | Closurerec -> 3
               | Primitive -> 2
               | Uint_Primitive -> 3
               | _ -> 1 + Option.value_exn (Opcode.operand_words o)))))
  in
  let rf_primitive1 = Opcode.[ C_CALL1; C_CALL2; C_CALL3; C_CALL4; C_CALL5 ] in
  let rf_primitive2 = Opcode.[ C_CALLN ] in
  let rf_is opc ops = List.fold ops ~init:gnd ~f:(fun acc o -> acc |: (opc ==: op o)) in
  (* A bigarray kind's log2 element size (7: not one the core knows). *)
  let ba_element_shift k =
    List.fold
      [ 0, 2; 1, 3; 2, 0; 3, 0; 4, 1; 5, 1; 6, 2; 7, 3; 8, 2; 9, 2; 12, 0 ]
      ~init:(of_int ~width:3 7)
      ~f:(fun acc (kind, s) -> mux2 (k ==:. kind) (of_int ~width:3 s) acc)
  in
  (* caml_ba_blit: an argument's data found at byte address [addr]: the
     source's, then the destination's, and the copy (as memmove). *)
  let ba_found addr =
    [ if_
        ba_second.value
        (let down = (addr >: bl_src.value) &: (addr <: bl_src.value +: bl_len.value) in
         [ bl_dst <-- mux2 down (addr +: bl_len.value -:. 1) addr
         ; bl_down <-- down
         ; when_ down [ bl_src <-- bl_src.value +: bl_len.value -:. 1 ]
         ; bl_words <--. 0
         ; bl_pop <--. 1
         ; sm.set_next Blit_loop
         ])
        [ bl_src <-- addr
        ; ba_second <--. 1
        ; data_raddr <-- word_of p_addr.value
        ; sm.set_next Bb_f0
        ]
    ]
  in
  (* The byte stream's callers: where a refill returns to. *)
  let bs_returns =
    State.[ Iv_code; Iv_bytes; Iv_strbyte; Iv_name; Ios_read; Fs_read; Tp_next; Lx_char; Blit_loop ]
  in
  let bs_return st =
    Option.value_exn (List.findi bs_returns ~f:(fun _ s -> State.compare s st = 0)) |> fst
  in
  (* The byte at the cursor, to [f], the cursor stepping on; if its word
     isn't cached, a refill (Bs_fill) and [ret] again. *)
  let bs_take ?(down = gnd) ~ret f =
    let hit = bs_valid.value &: (bs_word_addr.value ==: word_of bs_addr.value) in
    let b = mux (sel_bottom bs_addr.value 2) (split_lsb ~part_width:8 bs_word.value) in
    [ if_
        hit
        (f b @ [ bs_addr <-- mux2 down (bs_addr.value -:. 1) (bs_addr.value +:. 1) ])
        [ data_raddr <-- word_of bs_addr.value; bs_ret <--. bs_return ret; sm.set_next Bs_fill ]
    ]
  in
  (* input_value's helpers: where a byte read returns to; what follows a
     big-endian number; giving up (the heap as it was, and the host); a
     byte from the stream, through the one-word cache. *)
  let iv_ret_code = State.Iv_code
  and iv_ret_bytes = State.Iv_bytes
  and iv_ret_strbyte = State.Iv_strbyte
  and iv_ret_name = State.Iv_name in
  let iv_after_list =
    State.
      [ Iv_magic; Iv_len; Iv_nobj; Iv_words; Iv_reserve; Iv_int; Iv_shared; Iv_block32; Iv_strlen
      ; Iv_double; Iv_darray_n; Iv_darray_elem; Iv_custom; Iv_c1; Iv_cn ]
  in
  let iv_after_index st =
    Option.value_exn (List.findi iv_after_list ~f:(fun _ s -> State.compare s st = 0)) |> fst
  in
  let iv_after_magic = iv_after_index Iv_magic
  and iv_after_len = iv_after_index Iv_len
  and iv_after_nobj = iv_after_index Iv_nobj
  and iv_after_words = iv_after_index Iv_words
  and iv_after_reserve = iv_after_index Iv_reserve
  and iv_after_int = iv_after_index Iv_int
  and iv_after_shared = iv_after_index Iv_shared
  and iv_after_block32 = iv_after_index Iv_block32
  and iv_after_strlen = iv_after_index Iv_strlen
  and iv_after_double = iv_after_index Iv_double
  and iv_after_darray = iv_after_index Iv_darray_n
  and iv_after_delem = iv_after_index Iv_darray_elem
  and iv_after_custom = iv_after_index Iv_custom
  and iv_after_c1 = iv_after_index Iv_c1
  and iv_after_cn = iv_after_index Iv_cn in
  let iv_afters = List.mapi iv_after_list ~f:(fun n s -> of_int ~width:4 n, [ sm.set_next s ]) in
  let iv_read ~n ~after = [ iv_n <--. n; iv_after <--. after; sm.set_next Iv_bytes ] in
  let iv_give_up = [ heap <-- iv_heap0.value ] @ host_call ~nargs:(of_int ~width:w 1) ~length:2 in
  let iv_with_byte ~ret f = bs_take ~ret f in
  let iv_remember =
    write (iv_table.value +: iv_count.value) iv_v.value @ [ iv_count <-- iv_count.value +:. 1 ]
  in
  (* caml_compare's helpers. Only compare itself is total (NaN = NaN). The
     work stack has 64 entries of 4 words in the 256 reserved words. *)
  let cmp_stack_entries = 64 in
  let cmp_total = c_kind.value ==:. 0 in
  let cmp_top = heap.value +: sll c_sp.value 2 in
  let cmp_top_below = heap.value +: sll (c_sp.value -:. 1) 2 in
  let cmp_result r = [ c_res <-- r; c_unordered <--. 0; sm.set_next Cmp_done ] in
  let cmp_fallback = host_call ~nargs:(of_int ~width:w 2) ~length:2 in
  (* Start a block of [size] fields with tag [tag]: write its header now and
     the fields in [Block_fields]. Field 0 is the accumulator, the rest are
     popped from the stack. *)
  let make_block ~size ~tag ~length =
    write heap.value (header ~size ~tag:(uresize tag w))
    @ [ blk <-- heap.value
      ; blk_size <-- size
      ; blk_field <--. 0
      ; heap <-- heap.value +: size +:. 1
      ; pc <-- pc.value +:. length
      ; sm.set_next Block_fields
      ]
  in
  (* APPLY1-3: slide the [n] arguments down three slots and put a return frame
     (return address, env, extra_args) above them. Also a call into the
     firmware, returning past its C_CALL ([length] 2) to [closure]. *)
  let apply ?(length = 1) ?closure n =
    let base = sp.value -:. 3 in
    sequence
      ~copy:(`Up, sp.value, base, of_int ~width:w n)
      ~writes:
        [ base +:. n, code_pointer (pc.value +:. length)
        ; base +:. (n + 1), env.value
        ; base +:. (n + 2), val_long extra_args.value
        ]
      After.jump
    @ [ sp <-- base
      ; extra_args <--. n - 1
      ; jump_closure <-- Option.value closure ~default:accu.value
      ]
  in
  (* APPTERM: slide [nargs] arguments to the top of the current frame of
     [slotsize] words, discarding the rest, and jump. *)
  let appterm ~nargs ~slotsize =
    let new_sp = sp.value +: slotsize -: nargs in
    sequence ~copy:(`Down, sp.value, new_sp, nargs) After.jump
    @ [ sp <-- new_sp
      ; extra_args <-- extra_args.value +: nargs -:. 1
      ; jump_closure <-- accu.value
      ]
  in
  (* CLOSURE and CLOSUREREC: a closure block whose first function's code
     pointer and closure info come first, then (for CLOSUREREC) the other
     functions' infix closures, and from field [envofs] the [nvars] free
     variables taken from the accumulator and the stack. CLOSUREREC pushes the
     closure; its other functions are filled in afterwards ([Rec_next]). *)
  let closure ~nvars ~envofs ~target ~pushed ~after:after_ =
    let has_vars = nvars <>:. 0 in
    let vars_sp = mux2 has_vars (sp.value -:. 1) sp.value in
    let sp_after = vars_sp +: nvars in
    let block = heap.value in
    let value = pointer (block +:. 1) in
    let final_sp = if pushed then sp_after -:. 1 else sp_after in
    [ when_ has_vars (write (sp.value -:. 1) accu.value) ]
    @ sequence
        ~copy:(`Up, vars_sp, block +:. 1 +: envofs, nvars)
        ~writes:
          ([ block, header ~size:(envofs +: nvars) ~tag:closure_tag
           ; block +:. 1, code_pointer target
           ; block +:. 2, closinfo_of envofs
           ]
           @ if pushed then [ final_sp, value ] else [])
        after_
    @ [ accu <-- value; heap <-- block +:. 1 +: envofs +: nvars; sp <-- final_sp ]
  in
  (* Raise the exception in the accumulator: unwind to the current trap
     frame, or stop if there is none. *)
  let raise_ = [ sm.set_next Raise ] in
  let atom n = pointer (n +:. (Layout.atom_base + 1)) in
  let two_operand =
    Opcode.
      [ BEQ
      ; BNEQ
      ; BLTINT
      ; BLEINT
      ; BGTINT
      ; BGEINT
      ; BULTINT
      ; BUGEINT
      ; MAKEBLOCK
      ; APPTERM
      ; CLOSURE
      ; CLOSUREREC
      ; GETGLOBALFIELD
      ; C_CALLN
      ]
  in
  (* C primitives, renumbered by the host (see [Primitive]): dispatched in
     [Ccall], the cycle after [Execute], from the operand latched in [call]
     and sp[0] read again (straight from the code RAM, the comparisons with
     every primitive's id were the critical path). *)
  (* A float primitive: its kind, and what to do first: [float_of_int]
     goes straight to the FPU; the others read their arguments' bits. *)
  let first_float = Primitive.id (List.hd_exn Primitive.float_kinds) in
  let is_float id =
    (id >=:. first_float) &: (id <:. first_float + List.length Primitive.float_kinds)
  in
  let fl_binary k = (k <=:. 3) |: ((k >=:. 8) &: (k <=:. 14)) |: (k ==:. 17) in
  (* 10^k, k <= 22: exact doubles. *)
  let fs_power k =
    mux
      (sel_bottom k 5)
      (List.init 32 ~f:(fun n ->
         of_int64 ~width:64 (Int64.bits_of_float (if n <= 22 then 10. **. Float.of_int n else 0.))))
  in
  let float_start ~arg ~stk =
    let kind = sel_bottom (arg -:. first_float) 5 in
    [ fl_kind <-- kind
    ; fpu_op <-- mux2 (kind ==:. 16) (of_int ~width:3 Fpu.Op.sqrt) (sel_bottom kind 3)
    ; fl_b <-- stk
    ; if_
        (kind ==:. 4)
        [ fa <-- sresize (long_val accu.value) 64; sm.set_next Fl_op ]
        [ data_raddr <-- word_of accu.value; sm.set_next Fl_a0 ]
    ]
  in
  (* A primitive the firmware implements: push accu (the arguments are then
     sp[0..n-1], as APPLYn has them), then find its closure in the table of
     entry points (Fw_ states) and apply it, returning past the C_CALL. *)
  let is_firmware id =
    (id >=:. Primitive.Firmware.base) &: (id <:. Primitive.Firmware.base + Primitive.Firmware.count)
  in
  let firmware_call ~arg ~n =
    write (sp.value -:. 1) accu.value
    @ [ sp <-- sp.value -:. 1
      ; fw_n <--. n
      ; fw_k <-- sel_bottom (arg -:. Primitive.Firmware.base) 8
      ; data_raddr <-- static_word Primitive.Static.firmware_slot
      ; sm.set_next Fw_slot
      ]
  in
  let ccall_arms ~arg ~stk =
    [ ( op C_CALL1
        , [ if_ (is_static arg) (static_answer ~arg ~n:1)
            @@ elif (is_firmware arg) (firmware_call ~arg ~n:1)
            @@ elif (is_float arg) (float_start ~arg ~stk)
            @@ elif (is_boxed arg) (boxed_start ~stk arg)
            @@ elif
                 (arg ==:. Primitive.Device.id Io_read)
                 [ io_re <-- vdd
                 ; io_addr <-- sel_bottom (long_val accu.value) 16
                 ; sm.set_next Io_read
                 ]
            @@ elif
                 (arg ==:. Primitive.id Obj_dup)
                 [ if_
                     (is_block accu.value)
                     [ data_raddr <-- word_of accu.value -:. 1; sm.set_next Dup_header ]
                     (next 2)
                 ]
            @@ elif
                 (arg ==:. Primitive.id Firmware_register)
                 (* The table of entry points into its global slot. *)
                 [ data_raddr <-- static_word Primitive.Static.firmware_slot
                 ; fw_n <--. 0
                 ; sm.set_next Fwr_slot
                 ]
            @@ elif
                 (arg ==:. Primitive.id Sys_exit)
                 (* The host reports the status; without one, stop. *)
                 [ if_
                     i.standalone
                     [ sm.set_next Halted ]
                     (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                 ]
            @@ elif
                 (arg ==:. Primitive.id Sys_time)
                 [ fa <-- uresize (sel_bottom cycles.value 53) 64
                 ; fpu_op <--. Fpu.Op.of_uint53
                 ; sm.set_next Tm_convert
                 ]
            @@ elif
                 (arg ==:. Primitive.id Sys_get_stdlib_dirs)
                 (* (the default stdlib dir) -> (it, None) *)
                 (allocate
                    ~words:(of_int ~width:w 3)
                    (sequence
                       ~writes:
                         [ heap.value, header ~size:(of_int ~width:w 2) ~tag:(zero w)
                         ; heap.value +:. 1, accu.value
                         ; heap.value +:. 2, val_int 0
                         ]
                       After.fetch
                     @ [ accu <-- pointer (heap.value +:. 1)
                       ; heap <-- heap.value +:. 3
                       ; pc <-- pc.value +:. 2
                       ]))
            @@ elif
                 (arg ==:. Primitive.id Float_of_string)
                 [ data_raddr <-- word_of accu.value -:. 1; sm.set_next Fs_header ]
            @@ elif
                 (arg ==:. Primitive.id Int_of_string)
                 [ data_raddr <-- word_of accu.value -:. 1; sm.set_next Ios_header ]
            @@ elif
                 (arg ==:. Primitive.id Domain_dls_get)
                 (load_late (of_int ~width:w Layout.dls_word) @ [ pc <-- pc.value +:. 2 ])
            @@ elif
                 (arg ==:. Primitive.id Domain_dls_set)
                 (write (of_int ~width:w Layout.dls_word) accu.value @ [ accu <-- val_unit ] @ next 2)
            @@ elif
                 (arg ==:. Primitive.id Get_global_data)
                 ([ accu <-- globals.value ] @ next 2)
            @@ elif
                 (is_primitive
                    arg
                    Primitive.[ Lazy_update_to_forward; Lazy_update_to_forcing; Lazy_reset_to_lazy ])
                 (* A new tag in the header: p_c the kind (0 forward, 1
                    forcing, 2 reset). Forcing only a lazy block (246). *)
                 [ if_
                     ((arg ==:. Primitive.id Lazy_update_to_forcing) &: ~:(is_block accu.value))
                     ([ accu <-- val_int 1 ] @ next 2)
                     [ p_c
                       <-- mux2
                             (arg ==:. Primitive.id Lazy_update_to_forward)
                             (zero w)
                             (mux2
                                (arg ==:. Primitive.id Lazy_update_to_forcing)
                                (one w)
                                (of_int ~width:w 2))
                     ; data_raddr <-- word_of accu.value -:. 1
                     ; sm.set_next Lz_header
                     ]
                 ]
            @@ elif
                 (arg ==:. Primitive.id Obj_tag)
                 [ if_ (lsb accu.value) ([ accu <-- val_int 1000 ] @ next 2)
                   @@ elif (msb accu.value) ([ accu <-- val_int 1001 ] @ next 2)
                        [ data_raddr <-- word_of accu.value -:. 1; sm.set_next Otag_header ]
                 ]
            @@ elif
                 (arg ==:. Primitive.id Int64_float_of_bits)
                 (* The boxed int64's two words as a double. *)
                 (alloc_copy
                    ~n:(of_int ~width:w 2)
                    ~hd:(header ~size:(of_int ~width:w 2) ~tag:(of_int ~width:w Layout.double_tag))
                    ~src:(word_of accu.value +:. 1)
                    ~pop:0)
            @@ elif
                 (is_primitive arg Primitive.[ Alloc_dummy; Floatarray_create ])
                 (* n fields of () (or 2n words of 0.0, a float array). *)
                 (let float = arg ==:. Primitive.id Floatarray_create in
                  let n = long_val accu.value in
                  let words = mux2 float (sll n 1) n in
                  [ if_ (n ==:. 0) ([ accu <-- atom0 ] @ next 2)
                    @@ elif
                         (msb n |: (n >:. 0x1F_FFFF))
                         (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                         (allocate
                            ~words:(words +:. 1)
                            (write
                               heap.value
                               (header ~size:words ~tag:(mux2 float (of_int ~width:w 254) (zero w)))
                             @ [ p_addr <-- heap.value +:. 1
                               ; p_count <-- words
                               ; p_b <-- heap.value
                               ; p_a <-- mux2 float (zero w) val_unit
                               ; p_pop <--. 0
                               ; sm.set_next Make_fill
                               ]))
                  ])
            @@ elif
                 (is_primitive arg Primitive.[ Ml_open_descriptor_in; Ml_open_descriptor_out ])
                 (* [custom_channel; fd; true], as the host makes them. *)
                 (allocate
                    ~words:(of_int ~width:w 4)
                    (sequence
                       ~writes:
                         [ heap.value, header ~size:(of_int ~width:w 3) ~tag:(of_int ~width:w Layout.custom_tag)
                         ; heap.value +:. 1, of_int ~width:w Layout.custom_channel
                         ; heap.value +:. 2, accu.value
                         ; heap.value +:. 3, val_int 1
                         ]
                       After.fetch
                     @ [ accu <-- pointer (heap.value +:. 1)
                       ; heap <-- heap.value +:. 4
                       ; pc <-- pc.value +:. 2
                       ]))
            @@ elif
                 (arg ==:. Primitive.id Ml_close_channel)
                 [ data_raddr <-- word_of accu.value +:. 1; sm.set_next Cc_fd ]
            @@ elif
                 (arg ==:. Primitive.id Ml_flush)
                 [ ch_kind <--. 0; ch_nargs <--. 1; p_pop <--. 0; sm.set_next Ch_mode ]
            @@ elif
                 (is_primitive
                    arg
                    Primitive.[ Getenv; Getenv_opt; Sys_file_exists; Sys_read_directory ])
                 (let kind, slot =
                    List.fold
                      Primitive.
                        [ Getenv, ge_getenv, Static.environment_slot
                        ; Getenv_opt, ge_getenv_opt, Static.environment_slot
                        ; Sys_file_exists, ge_file_exists, Static.files_slot
                        ; Sys_read_directory, ge_read_directory, Static.directories_slot ]
                      ~init:(zero 3, zero w)
                      ~f:(fun (k, s) (p, kind, slot) ->
                        ( mux2 (arg ==:. Primitive.id p) (of_int ~width:3 kind) k
                        , mux2
                            (arg ==:. Primitive.id p)
                            (of_int ~width:w (Layout.static_base l + slot))
                            s ))
                  in
                  [ ge_kind <-- kind; data_raddr <-- slot; sm.set_next Ge_table ])
            @@ elif
                 (arg ==:. Primitive.id Realloc_global)
                 [ data_raddr <-- word_of globals.value -:. 1; sm.set_next Rg_check ]
            @@ elif
                 (arg ==:. Primitive.id Input_value)
                 [ ch_kind <--. 5; ch_nargs <--. 1; p_pop <--. 0; sm.set_next Ch_mode ]
            @@ elif
                 (arg ==:. Primitive.id Ml_input_char)
                 [ ch_kind <--. 3; ch_nargs <--. 1; p_pop <--. 0; sm.set_next Ch_mode ]
            @@ elif
                 (arg ==:. Primitive.id Ba_dim_1)
                 (* The length, field 3 (of a view too). *)
                 (load_late (word_of accu.value +:. 3) @ [ pc <-- pc.value +:. 2 ])
            @@ elif
                 (is_primitive arg Primitive.[ Ephe_get_data; Ephe_get_data_copy; Ephe_check_data ])
                 (weak_read
                    ~addr:(word_of accu.value +:. 1)
                    ~check:(arg ==:. Primitive.id Ephe_check_data)
                    ~pop:0)
            @@ elif
                 (arg ==:. Primitive.id Ephe_unset_data)
                 (write (word_of accu.value +:. 1) ephe_none @ [ accu <-- val_unit ] @ next 2)
            @@ elif
                 (is_primitive arg Primitive.[ Weak_create; Ephe_create ])
                 (* n keys: [(); none; none x n]. *)
                 (let n = long_val accu.value in
                  let block = heap.value in
                  [ if_
                      (msb n |: (n >:. 0x3F_FFFF))
                      (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                      (allocate
                         ~words:(n +:. 3)
                         (write
                            block
                            (header ~size:(n +:. 2) ~tag:(zero w)
                             |: of_int ~width:w (Layout.weak_colour lsl 8))
                          @ [ bl_dst <-- block
                            ; bl_src <--. 1
                            ; bl_len <-- n +:. 3
                            ; sm.set_next Weak_fill
                            ]))
                  ])
            @@ elif
              (arg ==:. Primitive.id Ensure_stack_capacity)
              ([ accu <-- val_unit ] @ next 2)
            @@ elif
                 (arg ==:. Primitive.id Fresh_oo_id)
                 ([ accu <-- val_long oo_id.value; oo_id <-- oo_id.value +:. 1 ] @ next 2)
            @@ elif
                 (arg ==:. Primitive.id Set_oo_id)
                 (write (word_of accu.value +:. 1) (val_long oo_id.value)
                  @ [ oo_id <-- oo_id.value +:. 1 ]
                  @ next 2)
            @@ elif
                 (arg ==:. Primitive.id Create_bytes)
                 (* (n + 4) / 4 words; the last byte counts the padding. *)
                 (let n = long_val accu.value in
                  let words = srl (n +:. 4) 2 in
                  let pad = sll words 2 -:. 1 -: n in
                  let block = heap.value in
                  [ if_
                      (msb n |: (n >:. 0x3F_FFFF))
                      (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                      (allocate
                         ~words:(words +:. 1)
                         (sequence
                            ~writes:
                              [ block, header ~size:words ~tag:(of_int ~width:w Layout.string_tag)
                              ; block +: words, sll pad 24
                              ]
                            After.fetch
                          @ [ accu <-- pointer (block +:. 1)
                            ; heap <-- block +:. 1 +: words
                            ; pc <-- pc.value +:. 2
                            ]))
                  ])
            @@ elif
                 (is_primitive arg Primitive.[ Bytes_of_string; String_of_bytes ])
                 [ data_raddr <-- word_of accu.value -:. 1; sm.set_next Copy_string ]
            @@ elif
                 (is_primitive arg Primitive.[ String_length; Bytes_length ])
                 [ data_raddr <-- word_of accu.value -:. 1; sm.set_next Prim_string_header ]
                 (host_call ~nargs:(of_int ~width:w 1) ~length:2)
          ] )
      ; ( op C_CALL2
        , [ if_ (is_static arg) (static_answer ~arg ~n:2)
            @@ elif (is_firmware arg) (firmware_call ~arg ~n:2)
            @@ elif (is_float arg) (float_start ~arg ~stk)
            @@ elif
                 (arg ==:. Primitive.id Format_float)
                 (* (format, x): "%g" or "%.Ng", N <= 18; else the host. *)
                 [ fl_b <-- stk; data_raddr <-- word_of accu.value -:. 1; sm.set_next Fs_header_ff ]
            @@ elif
                 (arg ==:. Primitive.id Ba_blit)
                 (* (src, dst): each resolved to its data's byte address
                    (a view's parent's, plus its offset); src's bytes. *)
                 [ ba_second <--. 0
                 ; p_addr <-- stk
                 ; data_raddr <-- word_of accu.value
                 ; sm.set_next Bb_f0
                 ]
            @@ elif
                 (arg ==:. Primitive.id Obj_block)
                 (* (tag, size): fields () when scanned, else 0. Custom
                    blocks, empty strings and closures (closure info) to the
                    host, which refuses or fills them. *)
                 (let t = long_val accu.value
                  and n = long_val stk in
                  [ if_
                      ((t ==:. Layout.custom_tag)
                       |: (t ==:. Layout.closure_tag)
                       |: ((t ==:. Layout.string_tag) &: (n ==:. 0))
                       |: msb n
                       |: (t >=:. 256))
                      (host_call ~nargs:(of_int ~width:w 2) ~length:2)
                    @@ elif
                         (n ==:. 0)
                         ([ accu <-- (atom0 +: sll t 2); sp <-- sp.value +:. 1 ] @ next 2)
                         (allocate
                            ~words:(n +:. 1)
                            (write heap.value (header ~size:n ~tag:t)
                             @ [ p_a <-- mux2 (t <:. Layout.no_scan_tag) val_unit (zero w)
                               ; p_addr <-- heap.value +:. 1
                               ; p_count <-- n
                               ; p_b <-- heap.value
                               ; p_pop <--. 1
                               ; sm.set_next Make_fill
                               ]))
                  ])
            @@ elif (is_boxed arg) (boxed_start ~stk arg)
            @@ elif
                 (arg ==:. Primitive.Device.id Io_write)
                 ([ io_we <-- vdd
                  ; io_addr <-- sel_bottom (long_val accu.value) 16
                  ; io_wdata <-- long_val stk
                  ; accu <-- val_unit
                  ; sp <-- sp.value +:. 1
                  ]
                  @ next 2)
            @@ elif
                 (is_primitive arg Primitive.[ Array_make; Make_vect ])
                 (* (n, v): an empty array is atom 0; a float v makes a flat
                    float array, for the host. *)
                 (let n = long_val accu.value in
                  [ if_
                      (n ==:. 0)
                      ([ accu <-- atom0; sp <-- sp.value +:. 1 ] @ next 2)
                    @@ elif
                         (msb n |: (n >:. 0x3F_FFFF))
                         (host_call ~nargs:(of_int ~width:w 2) ~length:2)
                    @@ elif
                         (is_block stk)
                         [ p_a <-- stk; data_raddr <-- word_of stk -:. 1; sm.set_next Make_check ]
                         [ p_a <-- stk; sm.set_next Make_check; p_c <--. 1 ]
                  ])
            @@ elif
                 (arg ==:. Primitive.id Format_int)
                 [ p_a <-- long_val stk; data_raddr <-- word_of accu.value -:. 1; sm.set_next Fi_header ]
            @@ elif
                 (arg ==:. Primitive.id Obj_raw_field)
                 (load_late (word_of accu.value +: long_val stk)
                  @ [ sp <-- sp.value +:. 1; pc <-- pc.value +:. 2 ])
            @@ elif
                 (arg ==:. Primitive.id Domain_dls_compare_and_set)
                 [ p_a <-- stk; data_raddr <--. Layout.dls_word; sm.set_next Dcas_read ]
            @@ elif
                 (arg ==:. Primitive.id Update_dummy)
                 [ p_a <-- stk; data_raddr <-- word_of accu.value -:. 1; sm.set_next Ud_dummy ]
            @@ elif
                 (arg ==:. Primitive.id Register_named_value)
                 [ p_a <-- stk; data_raddr <--. Layout.named_values_word; sm.set_next Rnv_root ]
            @@ elif
                 (arg ==:. Primitive.id Ml_output_char)
                 [ ch_kind <--. 1
                 ; ch_nargs <--. 2
                 ; p_pop <--. 1
                 ; p_count <--. 1
                 ; byte_value <-- sel_bottom (long_val stk) 8
                 ; sm.set_next Ch_mode
                 ]
            @@ elif
                 (arg ==:. Primitive.id Atomic_load_field)
                 (load_late (word_of accu.value +: long_val stk)
                  @ [ sp <-- sp.value +:. 1; pc <-- pc.value +:. 2 ])
            @@ elif
                 (is_primitive
                    arg
                    Primitive.
                      [ Weak_get; Weak_get_copy; Ephe_get_key; Ephe_get_key_copy; Weak_check
                      ; Ephe_check_key ])
                 (weak_read
                    ~addr:(word_of accu.value +:. 2 +: long_val stk)
                    ~check:(is_primitive arg Primitive.[ Weak_check; Ephe_check_key ])
                    ~pop:1)
            @@ elif
                 (arg ==:. Primitive.id Ephe_unset_key)
                 [ mem_addr <-- word_of accu.value +:. 2 +: long_val stk
                 ; sm.set_next Weak_store_none
                 ]
            @@ elif
                 (arg ==:. Primitive.id Ephe_set_data)
                 (write (word_of accu.value +:. 1) stk
                  @ [ accu <-- val_unit; sp <-- sp.value +:. 1 ]
                  @ next 2)
            @@ elif
                 (arg ==:. Primitive.id Ephe_blit_data)
                 (* (from, to): copy the data word. *)
                 [ data_raddr <-- word_of accu.value +:. 1
                 ; mem_addr <-- word_of stk +:. 1
                 ; weak_pop <--. 1
                 ; sm.set_next Weak_store
                 ]
            @@ elif
              (is_primitive arg Primitive.[ Array_get; Array_unsafe_get; Array_get_addr ])
              [ prim_index <-- long_val stk
              ; data_raddr <-- word_of accu.value -:. 1
              ; sm.set_next Prim_array_get
              ]
            @@ elif
                 (compare_kind arg <>:. 7)
                 (allocate
                    ~words:(of_int ~width:w 256)
                    [ c_v1 <-- accu.value
                    ; c_v2 <-- stk
                    ; c_kind <-- sel_bottom (compare_kind arg) 3
                    ; c_sp <--. 0
                    ; sm.set_next Cmp_item
                    ])
            @@ elif
                 (is_primitive arg Primitive.[ String_get; Bytes_get ])
                 [ prim_index <-- long_val stk
                 ; prim_store <--. 0
                 ; data_raddr <-- word_of accu.value -:. 1
                 ; sm.set_next Prim_byte_header
                 ]
            @@ elif
                 (arg ==:. Primitive.id Int_compare)
                 ([ accu
                    <-- mux2
                          (accu.value <+ stk)
                          (val_int (-1))
                          (mux2 (accu.value >+ stk) (val_int 1) (val_int 0))
                  ; sp <-- sp.value +:. 1
                  ]
                  @ next 2)
                 (host_call ~nargs:(of_int ~width:w 2) ~length:2)
          ] )
      ; ( op C_CALL3
        , [ if_ (is_static arg) (static_answer ~arg ~n:3)
            @@ elif (is_firmware arg) (firmware_call ~arg ~n:3)
            @@ elif
                 (arg ==:. Primitive.id Sys_open)
                 (* (path, flags, perm): the path in the image's files. *)
                 [ ge_kind <--. ge_sys_open
                 ; data_raddr <--. Layout.static_base l + Primitive.Static.files_slot
                 ; sm.set_next Ge_table
                 ]
            @@ elif
                 (arg ==:. Primitive.id Reify_bytecode)
                 (* (code, debug events, digest): the code, a char
                    bigarray of whole words. *)
                 [ data_raddr <-- word_of accu.value; sm.set_next Rf_f0 ]
            @@ elif
                 (arg ==:. Primitive.id Ba_sub)
                 (* (ba, ofs, len) *)
                 [ p_a <-- long_val stk; data_raddr <-- sp.value +:. 1; sm.set_next Bs_len ]
            @@ elif
                 (arg ==:. Primitive.id Ba_create)
                 (* (kind, layout, dims) *)
                 [ p_c <-- stk; data_raddr <-- sp.value +:. 1; sm.set_next Bc_dims ]
            @@ elif
              (is_primitive arg Primitive.[ Lex_engine; New_lex_engine ])
              (* (tbl, start_state, lexbuf): the lexbuf is sp[1]. *)
              [ lx_state <-- long_val stk
              ; lx_new <-- (arg ==:. Primitive.id New_lex_engine)
              ; lx_start_set <--. 0
              ; lx_fail <--. 0
              ; data_raddr <-- sp.value +:. 1
              ; sm.set_next Lx_lexbuf
              ]
            @@ elif
              (arg ==:. Primitive.id Array_sub)
              (* (a, ofs, len): len is sp[1]. *)
              [ p_a <-- long_val stk; data_raddr <-- sp.value +:. 1; sm.set_next Sub_len ]
            @@ elif
                 (arg ==:. Primitive.id Atomic_fetch_add_field)
                 (* (obj, i, n) *)
                 [ p_a <-- word_of accu.value +: long_val stk
                 ; data_raddr <-- sp.value +:. 1
                 ; sm.set_next Fadd_n
                 ]
            @@ elif
                 (is_primitive arg Primitive.[ Ba_set_1; Ba_unsafe_set_1 ])
                 (* (ba, i, v) *)
                 [ p_a <-- long_val stk; data_raddr <-- sp.value +:. 1; sm.set_next Bas_v ]
            @@ elif
              (is_primitive arg Primitive.[ Array_set; Array_unsafe_set; Array_set_addr ])
              [ prim_index <-- long_val stk
              ; data_raddr <-- word_of accu.value -:. 1
              ; sm.set_next Prim_array_set
              ]
            @@ elif
                 (arg ==:. Primitive.id Ephe_set_key)
                 (* (e, i, v): v is sp[1]. *)
                 [ mem_addr <-- word_of accu.value +:. 2 +: long_val stk
                 ; data_raddr <-- sp.value +:. 1
                 ; weak_pop <--. 2
                 ; sm.set_next Weak_store
                 ]
            @@ elif
                 (arg ==:. Primitive.id Bytes_set)
                 [ prim_index <-- long_val stk
                 ; prim_store <--. 1
                 ; data_raddr <-- word_of accu.value -:. 1
                 ; sm.set_next Prim_byte_header
                 ]
                 (host_call ~nargs:(of_int ~width:w 3) ~length:2)
          ] )
      ; ( op C_CALL4
        , [ if_ (is_firmware arg) (firmware_call ~arg ~n:4)
            @@ elif
              (is_primitive arg Primitive.[ Ml_output; Ml_output_bytes; Ml_input ])
              (* (channel, buf, ofs, len) *)
              [ ch_kind <-- mux2 (arg ==:. Primitive.id Ml_input) (of_int ~width:3 4) (of_int ~width:3 2)
              ; ch_nargs <--. 4
              ; p_pop <--. 3
              ; p_b <-- stk
              ; data_raddr <-- sp.value +:. 1
              ; sm.set_next Ch_ofs
              ]
            @@ elif
              (arg ==:. Primitive.id Array_fill)
              (* (a, ofs, len, v) *)
              [ p_a <-- word_of accu.value +: long_val stk
              ; data_raddr <-- sp.value +:. 1
              ; sm.set_next Afill_len
              ]
            @@ elif
                 (arg ==:. Primitive.id Atomic_cas_field)
                 (* (obj, i, old, new) *)
                 [ p_a <-- word_of accu.value +: long_val stk
                 ; data_raddr <-- sp.value +:. 1
                 ; sm.set_next Cas_old
                 ]
            @@ elif
                 (arg ==:. Primitive.id Fill_bytes)
                 (* (s, ofs, len, c): bytes from byte address s + ofs. *)
                 [ p_addr <-- accu.value +: long_val stk
                 ; data_raddr <-- sp.value +:. 1
                 ; sm.set_next Fb_len
                 ]
            @@ elif
              (arg ==:. Primitive.id Hash)
              (allocate
                 ~words:(of_int ~width:w 256)
                 (* caml_hash(count, limit, seed, obj): accu, sp[0], sp[1], sp[2]. *)
                 (let limit = long_val stk in
                  [ h_num <-- long_val accu.value
                  ; h_sz
                    <-- mux2
                          ((limit <+ zero w) |: (limit >+ of_int ~width:w 256))
                          (of_int ~width:w 256)
                          limit
                  ; data_raddr <-- sp.value +:. 1
                  ; sm.set_next Hash_seed
                  ]))
              (host_call ~nargs:(of_int ~width:w 4) ~length:2)
          ] )
      ; ( op C_CALL5
        , [ if_ (is_firmware arg) (firmware_call ~arg ~n:5)
            @@ elif
              (arg ==:. Primitive.id Array_blit)
              (* (a1, o1, a2, o2, len): accu and sp[0..3]. *)
              [ p_a <-- word_of accu.value +: long_val stk
              ; data_raddr <-- sp.value +:. 1
              ; sm.set_next Ab_a2
              ]
            @@ elif
              (is_primitive arg Primitive.[ Blit_string; Blit_bytes ])
              (* (src, srcoff, dst, dstoff, len): accu and sp[0..3]. *)
              [ bl_src <-- accu.value +: long_val stk
              ; bl_words <--. 0
              ; bl_pop <--. 4
              ; data_raddr <-- sp.value +:. 1
              ; sm.set_next Blit_dst
              ]
            @@ elif
                 (is_primitive arg Primitive.[ Weak_blit; Ephe_blit_key ])
                 (* The same arguments, in keys: a word copy. *)
                 [ bl_src <-- word_of accu.value +:. 2 +: long_val stk
                 ; bl_words <--. 1
                 ; bl_pop <--. 4
                 ; data_raddr <-- sp.value +:. 1
                 ; sm.set_next Blit_dst
                 ]
              (host_call ~nargs:(of_int ~width:w 5) ~length:2)
          ] )
    ]
  in
  let execute =
    [ (* Constants *)
      List.map (consts CONST0 val_int) ~f:(fun (o, v) -> o, [ accu <-- v ] @ next 1)
    ; List.map (consts PUSHCONST0 val_int) ~f:(fun (o, v) ->
        o, push @ [ accu <-- v ] @ next 1)
    ; [ op CONSTINT, [ accu <-- val_long arg ] @ next 2
      ; op PUSHCONSTINT, push @ [ accu <-- val_long arg ] @ next 2
      ]
      (* Stack *)
    ; List.init 8 ~f:(fun n -> nth ACC0 n, [ accu <-- stk ] @ next 1)
    ; [ op PUSH, push @ next 1; op PUSHACC0, push @ next 1 ]
    ; List.init 7 ~f:(fun n -> nth PUSHACC1 n, push @ [ accu <-- stk ] @ next 1)
    ; [ op ACC, load_late (sp.value +: arg) @ [ pc <-- pc.value +:. 2 ]
      ; op PUSHACC, push @ load_late (sp.value +: arg -:. 1) @ [ pc <-- pc.value +:. 2 ]
      ; op POP, [ sp <-- sp.value +: arg ] @ next 2
      ; ( op ASSIGN
        , store_late (sp.value +: arg) accu.value
          @ [ accu <-- val_unit; pc <-- pc.value +:. 2 ] )
      ]
      (* Environment and closures *)
    ; List.init 4 ~f:(fun n ->
        nth ENVACC1 n, load (word_of env.value +:. (n + 1)) @ [ pc <-- pc.value +:. 1 ])
    ; List.init 4 ~f:(fun n ->
        ( nth PUSHENVACC1 n
        , push @ load (word_of env.value +:. (n + 1)) @ [ pc <-- pc.value +:. 1 ] ))
    ; [ op ENVACC, load_late (word_of env.value +: arg) @ [ pc <-- pc.value +:. 2 ]
      ; ( op PUSHENVACC
        , push @ load_late (word_of env.value +: arg) @ [ pc <-- pc.value +:. 2 ] )
      ; op OFFSETCLOSUREM3, [ accu <-- env.value -:. 12 ] @ next 1
      ; op OFFSETCLOSURE0, [ accu <-- env.value ] @ next 1
      ; op OFFSETCLOSURE3, [ accu <-- env.value +:. 12 ] @ next 1
      ; op OFFSETCLOSURE, [ accu <-- env.value +: sll arg 2 ] @ next 2
      ; op PUSHOFFSETCLOSUREM3, push @ [ accu <-- env.value -:. 12 ] @ next 1
      ; op PUSHOFFSETCLOSURE0, push @ [ accu <-- env.value ] @ next 1
      ; op PUSHOFFSETCLOSURE3, push @ [ accu <-- env.value +:. 12 ] @ next 1
      ; op PUSHOFFSETCLOSURE, push @ [ accu <-- env.value +: sll arg 2 ] @ next 2
      ]
      (* Function application and return *)
    ; [ ( op PUSH_RETADDR
        , let base = sp.value -:. 3 in
          sequence
            ~writes:
              [ base, code_pointer (pc.value +:. 1 +: arg)
              ; base +:. 1, env.value
              ; base +:. 2, val_long extra_args.value
              ]
            After.fetch
          @ [ sp <-- base; pc <-- pc.value +:. 2 ] )
      ; ( op APPLY
        , [ extra_args <-- arg -:. 1; jump_closure <-- accu.value; sm.set_next Jump ] )
      ; op APPLY1, apply 1
      ; op APPLY2, apply 2
      ; op APPLY3, apply 3
      ; op APPTERM1, appterm ~nargs:(of_int ~width:w 1) ~slotsize:arg
      ; op APPTERM2, appterm ~nargs:(of_int ~width:w 2) ~slotsize:arg
      ; op APPTERM3, appterm ~nargs:(of_int ~width:w 3) ~slotsize:arg
      ; ( op RETURN
        , [ sp <-- sp.value +: arg
          ; if_
              (extra_args.value <>:. 0)
              [ extra_args <-- extra_args.value -:. 1
              ; jump_closure <-- accu.value
              ; sm.set_next Jump
              ]
              [ sm.set_next Return0 ]
          ] )
      ; ( op GRAB
        , [ if_
              (extra_args.value >=: arg)
              ([ extra_args <-- extra_args.value -: arg ] @ next 2)
              (* Too few arguments: package them into a closure that will
                 RESTART at the preceding instruction, and return it. *)
              (let num_args = extra_args.value +:. 1 in
               let block = heap.value in
               allocate ~words:(num_args +:. 4)
               @@ sequence
                 ~copy:(`Up, sp.value, block +:. 4, num_args)
                 ~writes:
                   [ block, header ~size:(num_args +:. 3) ~tag:closure_tag
                   ; block +:. 1, code_pointer (pc.value -:. 1)
                   ; block +:. 2, closinfo ~delta:2
                   ; block +:. 3, env.value
                   ]
                 After.return
               @ [ accu <-- pointer (block +:. 1)
                 ; heap <-- block +:. 4 +: num_args
                 ; sp <-- sp.value +: num_args
                 ])
          ] )
      ; (* RESTART: read env's header to find how many arguments it holds. *)
        op RESTART, [ data_raddr <-- word_of env.value -:. 1; sm.set_next Restart_header ]
      ]
      (* Integer arithmetic and comparison *)
    ; [ op NEGINT, [ accu <-- of_int ~width:w 2 -: accu.value ] @ next 1
      ; op ADDINT, binop (fun a b -> a +: b -:. 1)
      ; op SUBINT, binop (fun a b -> a -: b +:. 1)
      ; ( op MULINT
        , [ mul_a <-- long_val accu.value
          ; mul_b <-- long_val stk
          ; sp <-- sp.value +:. 1
          ; pc <-- pc.value +:. 1
          ; sm.set_next Multiply1
          ] )
      ; op ANDINT, binop ( &: )
      ; op ORINT, binop ( |: )
      ; op XORINT, binop (fun a b -> a ^: b |: one w)
      ; op LSLINT, binop (fun a b -> log_shift sll (a -:. 1) (sel_bottom (long_val b) 5) +:. 1)
      ; op LSRINT, binop (fun a b -> log_shift srl a (sel_bottom (long_val b) 5) |: one w)
      ; op ASRINT, binop (fun a b -> log_shift sra a (sel_bottom (long_val b) 5) |: one w)
      ; op EQ, binop (fun a b -> val_bool (a ==: b))
      ; op NEQ, binop (fun a b -> val_bool (a <>: b))
      ; op LTINT, binop (fun a b -> val_bool (a <+ b))
      ; op LEINT, binop (fun a b -> val_bool (a <=+ b))
      ; op GTINT, binop (fun a b -> val_bool (a >+ b))
      ; op GEINT, binop (fun a b -> val_bool (a >=+ b))
      ; op ULTINT, binop (fun a b -> val_bool (a <: b))
      ; op UGEINT, binop (fun a b -> val_bool (a >=: b))
      ; op OFFSETINT, [ accu <-- accu.value +: sll arg 1 ] @ next 2
      ; op BOOLNOT, [ accu <-- accu.value ^: of_int ~width:w 2 ] @ next 1
      ; op ISINT, [ accu <-- val_bool (lsb accu.value) ] @ next 1
      ]
      (* Branches: the offset is relative to the operand's address. *)
    ; [ op BRANCH, [ pc <-- pc.value +:. 1 +: arg; sm.set_next Fetch ]
      ; ( op BRANCHIF
        , [ if_
              (accu.value <>: val_bool gnd)
              [ pc <-- pc.value +:. 1 +: arg ]
              [ pc <-- pc.value +:. 2 ]
          ; sm.set_next Fetch
          ] )
      ; ( op BRANCHIFNOT
        , [ if_
              (accu.value ==: val_bool gnd)
              [ pc <-- pc.value +:. 1 +: arg ]
              [ pc <-- pc.value +:. 2 ]
          ; sm.set_next Fetch
          ] )
      ]
      (* Globals and blocks *)
    ; [ ( op SETGLOBAL
        , store_late (word_of globals.value +: arg) accu.value
          @ [ accu <-- val_unit; pc <-- pc.value +:. 2 ] )
      ; op GETGLOBAL, load_late (word_of globals.value +: arg) @ [ pc <-- pc.value +:. 2 ]
      ; ( op PUSHGETGLOBAL
        , push @ load_late (word_of globals.value +: arg) @ [ pc <-- pc.value +:. 2 ] )
      ; op ATOM0, [ accu <-- atom (zero w) ] @ next 1
      ; op PUSHATOM0, push @ [ accu <-- atom (zero w) ] @ next 1
      ; op ATOM, [ accu <-- atom arg ] @ next 2
      ; op PUSHATOM, push @ [ accu <-- atom arg ] @ next 2
      ; ( op MAKEBLOCK1
        , allocate ~words:(of_int ~width:w 2)
            (make_block ~size:(of_int ~width:w 1) ~tag:arg ~length:2) )
      ; ( op MAKEBLOCK2
        , allocate ~words:(of_int ~width:w 3)
            (make_block ~size:(of_int ~width:w 2) ~tag:arg ~length:2) )
      ; ( op MAKEBLOCK3
        , allocate ~words:(of_int ~width:w 4)
            (make_block ~size:(of_int ~width:w 3) ~tag:arg ~length:2) )
      ; op GETFIELD0, load (word_of accu.value) @ [ pc <-- pc.value +:. 1 ]
      ; op GETFIELD1, load (word_of accu.value +:. 1) @ [ pc <-- pc.value +:. 1 ]
      ; op GETFIELD2, load (word_of accu.value +:. 2) @ [ pc <-- pc.value +:. 1 ]
      ; op GETFIELD3, load (word_of accu.value +:. 3) @ [ pc <-- pc.value +:. 1 ]
      ; op GETFIELD, load_late (word_of accu.value +: arg) @ [ pc <-- pc.value +:. 2 ]
      ; (* C primitives: in [Ccall], next cycle. *)
        op C_CALL1, [ data_raddr <-- sp.value; sm.set_next Ccall ]
      ; op C_CALL2, [ data_raddr <-- sp.value; sm.set_next Ccall ]
      ; op C_CALL3, [ data_raddr <-- sp.value; sm.set_next Ccall ]
      ]
    ; [ ( op C_CALL4, [ data_raddr <-- sp.value; sm.set_next Ccall ] )
      ; ( op C_CALL5, [ data_raddr <-- sp.value; sm.set_next Ccall ] )
      ]
      (* Mutable fields, arrays and bytes *)
    ; List.init 4 ~f:(fun n ->
        ( nth SETFIELD0 n
        , write (word_of accu.value +:. n) stk
          @ [ sp <-- sp.value +:. 1; accu <-- val_unit ]
          @ next 1 ))
    ; [ ( op SETFIELD
        , store_late (word_of accu.value +: arg) stk
          @ [ sp <-- sp.value +:. 1; accu <-- val_unit; pc <-- pc.value +:. 2 ] )
      ; ( op VECTLENGTH
        , [ data_raddr <-- word_of accu.value -:. 1
          ; pc <-- pc.value +:. 1
          ; sm.set_next Vectlength
          ] )
      ; ( op GETVECTITEM
        , load_late (word_of accu.value +: long_val stk)
          @ [ sp <-- sp.value +:. 1; pc <-- pc.value +:. 1 ] )
      ; ( op SETVECTITEM
        , [ mem_addr <-- word_of accu.value +: long_val stk
          ; data_raddr <-- sp.value +:. 1
          ; sp <-- sp.value +:. 2
          ; accu <-- val_unit
          ; pc <-- pc.value +:. 1
          ; sm.set_next Setvectitem
          ] )
      ]
    ; List.map Opcode.[ GETSTRINGCHAR; GETBYTESCHAR ] ~f:(fun o ->
        let address = accu.value +: long_val stk in
        ( op o
        , load_late (word_of address)
          @ [ byte_lane <-- sel_bottom address 2
            ; load_byte <--. 1
            ; sp <-- sp.value +:. 1
            ; pc <-- pc.value +:. 1
            ] ))
    ; [ ( op SETBYTESCHAR
        , let address = accu.value +: long_val stk in
          [ mem_addr <-- word_of address
          ; byte_lane <-- sel_bottom address 2
          ; data_raddr <-- sp.value +:. 1
          ; sp <-- sp.value +:. 2
          ; accu <-- val_unit
          ; pc <-- pc.value +:. 1
          ; sm.set_next Setbyte_value
          ] )
      ]
      (* Exceptions *)
    ; [ ( op PUSHTRAP
        , let base = sp.value -:. 4 in
          sequence
            ~writes:
              [ base, code_pointer (pc.value +:. 1 +: arg)
              ; base +:. 1, val_long trap_off.value
              ; base +:. 2, env.value
              ; base +:. 3, val_long extra_args.value
              ]
            After.fetch
          @ [ sp <-- base; trap_off <-- base -: cur_rec.value; pc <-- pc.value +:. 2 ] )
      ; ( op POPTRAP
        , [ trap_off <-- long_val stk; sp <-- sp.value +:. 4 ] @ next 1 )
      ; op RAISE, raise_
      ; op RERAISE, raise_
      ; op RAISE_NOTRACE, raise_
      ]
      (* Effects: the stack switches of runtime/interp.c, in [Perform1] ..
         [Resume6]. *)
      (* Objects: GETMETHOD indexes the method table; GETPUBMET and
         GETDYNMET look a public method's tag up in it ([Method_meths]). *)
    ; [ ( op GETMETHOD
        , [ mem_addr <-- word_of stk
          ; mem_store <--. 0
          ; load_field <--. 1
          ; field_offset <-- long_val accu.value
          ; pc <-- pc.value +:. 1
          ; sm.set_next Memory
          ] )
      ; ( op GETPUBMET
        , push
          @ [ accu <-- val_long arg
            ; data_raddr <-- word_of accu.value
            ; pc <-- pc.value +:. 3
            ; sm.set_next Method_meths
            ] )
      ; ( op GETDYNMET
        , [ data_raddr <-- word_of stk; pc <-- pc.value +:. 1; sm.set_next Method_meths ] )
      ]
    ; [ ( op PERFORM
        , [ data_raddr <-- cur_rec.value +:. Layout.record_parent; sm.set_next Perform1 ] )
      ; ( op RESUME
        , [ fx_fn <-- stk; data_raddr <-- sp.value +:. 1; sm.set_next Resume1 ] )
      ; ( op RESUMETERM
        , [ fx_fn <-- stk; fx_n <-- arg; data_raddr <-- sp.value +:. 1; sm.set_next Resume1 ]
        )
      ; ( op REPERFORMTERM
        , [ fx_cont <-- stk; fx_n <-- arg; data_raddr <-- sp.value +:. 1; sm.set_next Reperform1 ]
        )
      ]
      (* Division *)
    ; List.map Opcode.[ DIVINT, false; MODINT, true ] ~f:(fun (o, is_mod) ->
        let a = long_val accu.value in
        let b = long_val stk in
        let abs v = mux2 (msb v) (zero w -: v) v in
        ( op o
        , [ sp <-- sp.value +:. 1
          ; pc <-- pc.value +:. 1
          ; if_
              (b ==:. 0)
              (* caml_raise_zero_divide: raise the predefined
                 Division_by_zero, global slot 5. *)
              (load_late (word_of globals.value +:. 5) @ [ raise_after_load <--. 1 ])
              [ div_n <-- abs a
              ; div_d <-- abs b
              ; div_q <--. 0
              ; div_r <--. 0
              ; div_count <--. 32
              ; div_negative_q <-- (msb a ^: msb b)
              ; div_negative_r <-- msb a
              ; div_mod <--. Bool.to_int is_mod
              ; sm.set_next Divide
              ]
          ] ))
      (* Pattern matching: integers index the table directly, blocks by tag
         after the integer cases. *)
    ; [ ( op SWITCH
        , [ switch_nint <-- uresize (sel_bottom arg 16) w
          ; if_
              (lsb accu.value)
              [ switch_index <-- long_val accu.value; sm.set_next Switch_read ]
              [ data_raddr <-- word_of accu.value -:. 1; sm.set_next Switch_tag ]
          ] )
      ; op OFFSETREF
      , [ data_raddr <-- word_of accu.value
        ; field_offset <-- sll arg 1
        ; pc <-- pc.value +:. 2
        ; sm.set_next Offsetref
        ]
      ; ( op MAKEFLOATBLOCK
          (* A flat float array: element 0 from accu, the rest from the stack,
             each a boxed double. *)
        , allocate
            ~words:(sll arg 1 +:. 1)
            (write heap.value (header ~size:(sll arg 1) ~tag:(of_int ~width:w 254))
             @ [ fb_blk <-- heap.value
               ; fb_i <--. 0
               ; fb_n <-- arg
               ; fb_src <-- accu.value
               ; heap <-- heap.value +: sll arg 1 +:. 1
               ; pc <-- pc.value +:. 2
               ; sm.set_next Floatblock_element
               ]) )
      ; ( op GETFLOATFIELD
          (* Box the double at flat field n. *)
        , allocate
            ~words:(of_int ~width:w 3)
            (write heap.value (header ~size:(of_int ~width:w 2) ~tag:(of_int ~width:w Layout.double_tag))
             @ [ fb_src <-- word_of accu.value +: sll arg 1
               ; fb_blk <-- heap.value
               ; heap <-- heap.value +:. 3
               ; pc <-- pc.value +:. 2
               ; sm.set_next Getfloat_read
               ]) )
      ; ( op SETFLOATFIELD
          (* Store the boxed double on the stack into flat field n. *)
        , [ fb_blk <-- word_of accu.value +: sll arg 1
          ; fb_src <-- stk
          ; accu <-- val_unit
          ; sp <-- sp.value +:. 1
          ; pc <-- pc.value +:. 2
          ; sm.set_next Setfloat_read
          ] )
      ; op STOP, [ sm.set_next Halted ]
        (* No signals or other domains to service. *)
      ; op CHECK_SIGNALS, next 1
      ]
      (* Two-operand instructions: keep the first operand and read the second
         in [Execute2]. PUSHGETGLOBALFIELD pushes first. *)
    ; List.map two_operand ~f:(fun o ->
        op o, [ arg1 <-- arg; code_raddr <-- pc.value +:. 2; sm.set_next Execute2 ])
    ; [ ( op PUSHGETGLOBALFIELD
        , push @ [ arg1 <-- arg; code_raddr <-- pc.value +:. 2; sm.set_next Execute2 ] )
      ]
    ]
    |> List.concat
  in
  (* [Execute2]: [arg1] is the first operand, [arg] (code_q) the second. *)
  let execute2 =
    let compare_branch f =
      (* if (arg1 op Long_val(accu)) branch, relative to the second operand. *)
      [ if_
          (f arg1.value (long_val accu.value))
          [ pc <-- pc.value +:. 2 +: arg ]
          [ pc <-- pc.value +:. 3 ]
      ; sm.set_next Fetch
      ]
    in
    let get_global_field =
      [ mem_addr <-- word_of globals.value +: arg1.value
      ; mem_store <--. 0
      ; load_field <--. 1
      ; field_offset <-- arg
      ; pc <-- pc.value +:. 3
      ; sm.set_next Memory
      ]
    in
    [ op BEQ, compare_branch ( ==: )
    ; op BNEQ, compare_branch ( <>: )
    ; op BLTINT, compare_branch ( <+ )
    ; op BLEINT, compare_branch ( <=+ )
    ; op BGTINT, compare_branch ( >+ )
    ; op BGEINT, compare_branch ( >=+ )
    ; op BULTINT, compare_branch ( <: )
    ; op BUGEINT, compare_branch ( >=: )
    ; ( op MAKEBLOCK
      , allocate ~words:(arg1.value +:. 1) (make_block ~size:arg1.value ~tag:arg ~length:3) )
    ; op APPTERM, appterm ~nargs:arg1.value ~slotsize:arg
    ; ( op CLOSURE
        (* The code offset is relative to its own address, pc + 2. *)
      , allocate
          ~words:(arg1.value +:. 3)
          (closure
             ~nvars:arg1.value
             ~envofs:(of_int ~width:w 2)
             ~target:(pc.value +:. 2 +: arg)
             ~pushed:false
             ~after:After.fetch
           @ [ pc <-- pc.value +:. 3 ]) )
    ; ( op CLOSUREREC
      , [ arg2 <-- arg; code_raddr <-- pc.value +:. 3; sm.set_next Execute3 ] )
    ; op GETGLOBALFIELD, get_global_field
    ; op PUSHGETGLOBALFIELD, get_global_field
    ; (* C_CALLN nargs prim: the host reads accu and sp[0 .. nargs - 2]. *)
      op C_CALLN, host_call ~nargs:arg1.value ~length:3
    ]
  in
  (* [Execute3]: CLOSUREREC. [arg1] is nfuncs, [arg2] nvars and [arg] the
     first function's code offset. Code offsets are relative to the start of
     their table, pc + 3. *)
  let execute3 =
    let nfuncs = arg1.value in
    let envofs = sll nfuncs 1 +: nfuncs -:. 1 (* 3 * nfuncs - 1 *) in
    [ ( op CLOSUREREC
      , allocate ~words:(envofs +: arg2.value +:. 1)
        @@ closure
          ~nvars:arg2.value
          ~envofs
          ~target:(pc.value +:. 3 +: arg)
          ~pushed:true
          ~after:After.closurerec
        @ [ rec_blk <-- heap.value
          ; rec_i <--. 1
          ; rec_n <-- nfuncs
          ; rec_k <--. 3
          ; rec_table <-- pc.value +:. 3
          ; rec_envofs <-- envofs
          ; pc <-- pc.value +:. 3 +: nfuncs
          ] )
    ]
  in
  (* Start (or restart) execution at pc 0 with the given initial state. *)
  let start =
    [ pc <-- i.init_pc
    ; accu <-- val_int 0
    ; sp <-- i.init_sp
    ; heap <-- i.init_heap
    ; env <-- i.init_env
    ; extra_args <--. 0
    ; globals <-- i.init_globals
    ; unimplemented <--. 0
    ; uncaught <--. 0
    ; trap_off <--. 1
    ; cur_rec <--. Layout.main_record l
    ; cur_limit <--. main_limit
    ; fx_raise <--. 0
    ; fx_unhandled <--. 0
    ; oo_id <--. 0
    ; from_lo <--. Layout.heap_start
    ; from_hi <--. Layout.heap_start + semispace_words
    ; to_lo <--. Layout.heap_start + semispace_words
    ; to_hi <--. Layout.heap_start + (2 * semispace_words)
    ; retrying <--. 0
    ; out_of_memory <--. 0
    ; collections <--. 0
    ; host_need <--. host_reserve
    ; sm.set_next Fetch
    ]
  in
  compile
    [ sm.switch
        [ Idle, [ when_ i.start start ]
        ; ( Fetch
          , [ if_
                (sp.value <: cur_limit.value)
                (* Out of stack: raise Stack_overflow (global slot 8) before
                   the next instruction can write below the stack. *)
                [ mem_addr <-- word_of globals.value +:. 8
                ; mem_store <--. 0
                ; raise_after_load <--. 1
                ; sm.set_next Memory
                ]
                [ code_raddr <-- pc.value; retrying <--. 0; sm.set_next Decode ]
            ] )
          (* After a collection: run the same instruction again, without
             counting it as a new one ([at_instruction]) and remembering that
             we have just collected. *)
        ; Fetch_after_gc, [ code_raddr <-- pc.value; sm.set_next Decode ]
        ; ( Decode
          , [ opcode <-- sel_bottom code_q 8
            ; code_raddr <-- pc.value +:. 1
            ; data_raddr <-- stack_read_address (sel_bottom code_q 8)
            ; sm.set_next Execute
            ] )
        ; ( Execute
          , [ (* The C_CALL being made, for the host. *)
              List.fold
                Opcode.[ C_CALL1, 1; C_CALL2, 2; C_CALL3, 3; C_CALL4, 4; C_CALL5, 5 ]
                ~init:(proc [])
                ~f:(fun acc (o, n) ->
                  if_ (opcode.value ==: op o) [ call <-- (of_int ~width:16 n @: sel_bottom arg 16) ] [ acc ])
            ; switch opcode.value execute
            ; (* Anything not in [execute] lands here: stop and report it. *)
              when_
                (List.fold execute ~init:vdd ~f:(fun acc (o, _) -> acc &: (opcode.value <>: o)))
                [ unimplemented <--. 1; sm.set_next Halted ]
            ] )
        ; Ccall, [ switch opcode.value (ccall_arms ~arg:(uresize (sel_bottom call.value 16) w) ~stk:data_q) ]
        ; ( Execute2
          , [ when_
                (opcode.value ==: op Opcode.C_CALLN)
                [ call <-- (sel_bottom arg1.value 16 @: sel_bottom arg 16) ]
            ; switch opcode.value execute2
            ] )
        ; Execute3, [ switch opcode.value execute3 ]
        ; ( Memory
          , [ if_
                mem_store.value
                (write mem_addr.value mem_wdata.value @ [ sm.set_next Fetch ])
                [ data_raddr <-- mem_addr.value; sm.set_next Load ]
            ] )
        ; ( Load
          , [ if_
                load_field.value
                [ (* GETGLOBALFIELD: now load the field of what we read. *)
                  mem_addr <-- word_of data_q +: field_offset.value
                ; load_field <--. 0
                ; sm.set_next Memory
                ]
                [ if_
                    load_byte.value
                    [ accu <-- val_long (uresize (mux byte_lane.value (split_lsb ~part_width:8 data_q)) w)
                    ; load_byte <--. 0
                    ]
                    [ accu <-- data_q ]
                ; if_
                    raise_after_load.value
                    [ raise_after_load <--. 0; sm.set_next Raise ]
                    [ sm.set_next Fetch ]
                ]
            ] )
        ; ( Multiply1
          , [ mul_p1 <-- sel_bottom (mul_a.value *+ mul_b.value) w; sm.set_next Multiply2 ] )
        ; Multiply2, [ mul_p2 <-- mul_p1.value; sm.set_next Multiply3 ]
        ; Multiply3, [ accu <-- val_long mul_p2.value; sm.set_next Fetch ]
        ; ( Block_fields
          , let field = blk_field.value in
            [ (* Field j comes from the accumulator (j = 0) or the stack
                 slot read in the previous cycle (j > 0). Read the slot for
                 field j + 1 now. *)
              data_raddr <-- sp.value +: field
            ; data_we <-- vdd
            ; data_waddr <-- blk.value +:. 1 +: field
            ; data_wdata <-- mux2 (field ==:. 0) accu.value data_q
            ; blk_field <-- field +:. 1
            ; when_
                (field ==: blk_size.value -:. 1)
                [ accu <-- pointer (blk.value +:. 1)
                ; sp <-- sp.value +: blk_size.value -:. 1
                ; sm.set_next Fetch
                ]
            ] )
        ; ( Host_check
          , [ if_
                i.standalone
                [ unimplemented <--. 1; sm.set_next Halted ]
                (allocate ~words:host_need.value [ sm.set_next Host_call ])
            ] )
        ; ( Copy
          , let step v = mux2 copy_down.value (v -:. 1) (v +:. 1) in
            [ (* Write the word read in the previous cycle, if any. *)
              when_
                copy_pending.value
                (write copy_wr.value data_q @ [ copy_wr <-- step copy_wr.value ])
            ; if_
                (copy_left.value ==:. 0)
                [ copy_pending <--. 0; sm.set_next Write ]
                [ data_raddr <-- copy_rd.value
                ; copy_rd <-- step copy_rd.value
                ; copy_left <-- copy_left.value -:. 1
                ; copy_pending <--. 1
                ]
            ] )
        ; ( Write
          , let index = wr_index.value in
            [ if_
                (index ==: wr_count.value)
                [ finish_sequence ]
                (write
                   (mux index (Array.to_list (Array.map wr_addr ~f:(fun v -> v.value))))
                   (mux index (Array.to_list (Array.map wr_val ~f:(fun v -> v.value))))
                 @ [ wr_index <-- index +:. 1
                   ; when_ (index +:. 1 ==: wr_count.value) [ finish_sequence ]
                   ])
            ] )
        ; (* pc <- Code_val(closure); env <- closure. *)
          Jump, [ data_raddr <-- word_of jump_closure.value; sm.set_next Jump_target ]
        ; ( Jump_target
          , [ pc <-- pc_of_code_pointer data_q
            ; env <-- jump_closure.value
            ; sm.set_next Fetch
            ] )
        ; (* Pop a return frame: pc, env, extra_args. *)
          ( Return0
          , [ if_
                (sp.value ==: cur_rec.value)
                (* The end of a fiber: return to the parent's handle_value. *)
                [ fx_old <-- cur_rec.value
                ; fx_kind <--. 0
                ; data_raddr <-- cur_rec.value +:. Layout.record_parent
                ; sm.set_next Fiber_parent
                ]
                [ data_raddr <-- sp.value; sm.set_next Return1 ]
            ] )
        ; ( Return1
          , [ data_raddr <-- sp.value +:. 1
            ; pc <-- pc_of_code_pointer data_q
            ; sm.set_next Return2
            ] )
        ; Return2, [ data_raddr <-- sp.value +:. 2; env <-- data_q; sm.set_next Return3 ]
        ; ( Return3
          , [ extra_args <-- long_val data_q; sp <-- sp.value +:. 3; sm.set_next Fetch ] )
        ; (* RESTART: env is a partial application holding its closure in
             field 2 and the arguments so far from field 3. Push those
             arguments back and continue with the original closure. *)
          ( Restart_header
          , [ arg1 <-- uresize (srl data_q 10) w -:. 3 (* number of arguments *)
            ; data_raddr <-- word_of env.value +:. 2
            ; sm.set_next Restart_env
            ] )
        ; ( Restart_env
          , let num_args = arg1.value in
            sequence
              ~copy:(`Up, word_of env.value +:. 3, sp.value -: num_args, num_args)
              After.fetch
            @ [ sp <-- sp.value -: num_args
              ; env <-- data_q
              ; extra_args <-- extra_args.value +: num_args
              ; pc <-- pc.value +:. 1
              ] )
        ; (* CLOSUREREC: fill in function i: an infix header at field 3i - 1,
             its code pointer and closure info, and push a pointer to it. *)
          ( Rec_next
          , [ if_
                (rec_i.value ==: rec_n.value)
                [ sm.set_next Fetch ]
                [ code_raddr <-- rec_table.value +: rec_i.value; sm.set_next Rec_entry ]
            ] )
        ; ( Rec_entry
          , let k = rec_k.value in
            let envofs = rec_envofs.value -:. 3 in
            let field = rec_blk.value +: k in
            sequence
              ~writes:
                [ field, header ~size:k ~tag:infix_tag
                ; field +:. 1, code_pointer (rec_table.value +: code_q)
                ; field +:. 2, closinfo_of envofs
                ; sp.value -:. 1, pointer (field +:. 1)
                ]
              After.closurerec
            @ [ sp <-- sp.value -:. 1
              ; rec_i <-- rec_i.value +:. 1
              ; rec_k <-- k +:. 3
              ; rec_envofs <-- envofs
              ] )
        ; ( Raise
          , [ if_
                (trap_off.value >+ zero w)
                [ if_
                    (cur_rec.value ==:. Layout.main_record l)
                    [ uncaught <--. 1; sm.set_next Halted ]
                    (* Out of a fiber: to the parent's handle_exn. *)
                    [ fx_old <-- cur_rec.value
                    ; fx_kind <--. 1
                    ; data_raddr <-- cur_rec.value +:. Layout.record_parent
                    ; sm.set_next Fiber_parent
                    ]
                ]
                [ sp <-- cur_rec.value +: trap_off.value; sm.set_next Raise0 ]
            ] )
        ; (* Pop the trap frame: pc, previous trap, env, extra_args. *)
          Raise0, [ data_raddr <-- sp.value; sm.set_next Raise1 ]
        ; ( Raise1
          , [ data_raddr <-- sp.value +:. 1
            ; pc <-- pc_of_code_pointer data_q
            ; sm.set_next Raise2
            ] )
        ; ( Raise2
          , [ data_raddr <-- sp.value +:. 2
            ; trap_off <-- long_val data_q
            ; sm.set_next Raise3
            ] )
        ; Raise3, [ data_raddr <-- sp.value +:. 3; env <-- data_q; sm.set_next Raise4 ]
        ; ( Raise4
          , [ extra_args <-- long_val data_q; sp <-- sp.value +:. 4; sm.set_next Fetch ] )
        ; (* Leave stack [fx_old] for its parent and call the handler
             [fx_kind] there: with the accumulator (a fiber's result or
             exception), or with (effect, continuation, last fiber). A
             finished fiber's slot is freed; a performing one is detached. *)
          Fiber_parent, [ fx_parent <-- word_of data_q; sm.set_next Parent0 ]
        ; ( Parent0
          , let is_effect = fx_kind.value ==:. 2 in
            write
              (fx_old.value
               +: mux2
                    is_effect
                    (of_int ~width:w Layout.record_parent)
                    (of_int ~width:w Layout.record_live))
              (uresize is_effect w)
            @ [ data_raddr <-- fx_parent.value +:. Layout.record_sp
              ; cur_rec <-- fx_parent.value
              ; cur_limit <-- limit_of fx_parent.value
              ; sm.set_next Parent1
              ] )
        ; Parent1, [ sp <-- data_q; data_raddr <-- data_q; sm.set_next Parent2 ]
        ; ( Parent2
          , [ trap_off <-- long_val data_q
            ; data_raddr <-- sp.value +:. 1
            ; sm.set_next Parent3
            ] )
        ; ( Parent3
          , let is_effect = fx_kind.value ==:. 2 in
            [ extra_args <-- long_val data_q +: mux2 is_effect (of_int ~width:w 2) (zero w)
            ; data_raddr <-- fx_old.value +: uresize fx_kind.value w
            ; sm.set_next Parent4
            ] )
        ; ( Parent4
          , [ accu <-- data_q
            ; jump_closure <-- data_q
            ; if_
                (fx_kind.value ==:. 2)
                (sequence
                   ~writes:
                     [ sp.value -:. 1, accu.value
                     ; sp.value, fx_cont.value
                     ; sp.value +:. 1, stack_handle fx_old.value
                     ]
                   After.jump
                 @ [ sp <-- sp.value -:. 1 ])
                (sequence ~writes:[ sp.value +:. 1, accu.value ] After.jump
                 @ [ sp <-- sp.value +:. 1 ])
            ] )
        ; (* PERFORM, with the parent's handle in data_q. On the main stack
             (no parent) the host raises Effect.Unhandled. Otherwise make the
             continuation, push a frame, and switch to the parent. *)
          ( Perform1
          , [ if_
                (data_q ==:. 1)
                (host_call ~nargs:(of_int ~width:w 1) ~length:1)
                (allocate
                   ~words:(of_int ~width:w 3)
                   (sequence
                      ~writes:
                        [ heap.value, header ~size:(of_int ~width:w 2) ~tag:(of_int ~width:w 245)
                        ; heap.value +:. 1, stack_handle cur_rec.value
                        ; heap.value +:. 2, stack_handle cur_rec.value
                        ; sp.value -:. 1, val_long extra_args.value
                        ]
                      After.perform
                    @ [ fx_parent <-- word_of data_q
                      ; fx_old <-- cur_rec.value
                      ; fx_kind <--. 2
                      ; fx_cont <-- pointer (heap.value +:. 1)
                      ; heap <-- heap.value +:. 3
                      ]))
            ] )
        ; ( Perform2
          , let base = sp.value -:. 4 in
            sequence
              ~writes:
                [ base +:. 2, env.value
                ; base +:. 1, code_pointer (pc.value +:. 1)
                ; base, val_long trap_off.value
                ; cur_rec.value +:. Layout.record_sp, base
                ]
              After.parent
            @ [ sp <-- base ] )
        ; (* RESUME and RESUMETERM: the stack in accu, the function, argument
             and last fiber on the stack. *)
          Resume1, [ fx_arg <-- data_q; data_raddr <-- sp.value +:. 2; sm.set_next Resume2 ]
        ; ( Resume2
          , let term = sp.value +: fx_n.value -:. 2 in
            [ fx_tail <-- data_q
            ; fx_raise <--. 0
            ; if_
                (accu.value ==:. 1)
                (* Already resumed: the host raises. *)
                (host_call ~nargs:(of_int ~width:w 1) ~length:1)
                [ if_
                    (opcode.value ==: op RESUME)
                    (write (sp.value -:. 2) (val_long trap_off.value)
                     @ sequence
                         ~writes:
                           [ sp.value -:. 1, val_int 0
                           ; sp.value, code_pointer (pc.value +:. 1)
                           ; sp.value +:. 1, env.value
                           ; sp.value +:. 2, val_long extra_args.value
                           ]
                         After.resume
                     @ [ sp <-- sp.value -:. 2 ])
                    (sequence
                       ~writes:
                         [ term, val_long trap_off.value; term +:. 1, val_long extra_args.value ]
                       After.resume
                     @ [ sp <-- term ])
                ]
            ] )
        ; ( Resume3
          , let tail = mux2 (fx_tail.value ==:. 1) accu.value fx_tail.value in
            write (word_of tail +:. Layout.record_parent) (stack_handle cur_rec.value)
            @ [ sm.set_next Resume4 ] )
        ; ( Resume4
          , let r = word_of accu.value in
            write (cur_rec.value +:. Layout.record_sp) sp.value
            @ [ cur_rec <-- r
              ; cur_limit <-- limit_of r
              ; data_raddr <-- r +:. Layout.record_sp
              ; sm.set_next Resume5
              ] )
        ; Resume5, [ sp <-- data_q; data_raddr <-- data_q; sm.set_next Resume6 ]
        ; ( Resume6
          , write sp.value fx_arg.value
            @ [ trap_off <-- long_val data_q
              ; extra_args <--. 0
              ; if_
                  fx_raise.value
                  [ accu <-- fx_arg.value; fx_raise <--. 0; sm.set_next Raise ]
                  [ accu <-- fx_fn.value; jump_closure <-- fx_fn.value; sm.set_next Jump ]
              ] )
        ; (* REPERFORMTERM: the effect in accu, the continuation and its last
             fiber on the stack. Pass it on to the parent's handler, or, with
             no parent, resume the continuation raising Effect.Unhandled. *)
          ( Reperform1
          , [ fx_tail <-- data_q
            ; data_raddr <-- cur_rec.value +:. Layout.record_parent
            ; sm.set_next Reperform2
            ] )
        ; ( Reperform2
          , let term = sp.value +: fx_n.value -:. 2 in
            [ if_
                (data_q ==:. 1)
                (* The host takes the continuation (or raises if it was
                   already taken), puts the exception at sp[0] and returns
                   the stack. *)
                ([ fx_unhandled <--. 1 ] @ host_call ~nargs:(of_int ~width:w 1) ~length:0)
                (sequence
                   ~writes:
                     [ term, val_long trap_off.value
                     ; term +:. 1, val_long extra_args.value
                     ; cur_rec.value +:. Layout.record_sp, term
                     ; word_of fx_tail.value +:. Layout.record_parent, stack_handle cur_rec.value
                     ]
                   After.reperform
                 @ [ sp <-- term
                   ; fx_parent <-- word_of data_q
                   ; fx_old <-- cur_rec.value
                   ; fx_kind <--. 2
                   ])
            ] )
        ; ( Reperform3
          , write (word_of fx_cont.value +:. 1) (stack_handle fx_old.value)
            @ [ sm.set_next Parent0 ] )
        ; (* The method table: [n; mask; method, tag; method, tag; ...],
             tags in order. Field 0 is Val_int(n), the index of the last tag. *)
          ( Method_meths
          , [ m_meths <-- word_of data_q; data_raddr <-- word_of data_q; sm.set_next Method_count ]
          )
        ; Method_count, [ m_li <--. 3; m_hi <-- data_q; sm.set_next Method_loop ]
        ; ( Method_loop
          , let mi = srl (m_li.value +: m_hi.value) 1 |: one w in
            [ if_
                (m_li.value <+ m_hi.value)
                [ m_mi <-- mi; data_raddr <-- m_meths.value +: mi; sm.set_next Method_compare ]
                [ data_raddr <-- m_meths.value +: m_li.value -:. 1; sm.set_next Method_found ]
            ] )
        ; ( Method_compare
          , [ if_
                (accu.value <+ data_q)
                [ m_hi <-- m_mi.value -:. 2 ]
                [ m_li <-- m_mi.value ]
            ; sm.set_next Method_loop
            ] )
        ; Method_found, [ accu <-- data_q; sm.set_next Fetch ]
        ; Reperform_read, [ data_raddr <-- sp.value; sm.set_next Reperform_unhandled ]
        ; ( Reperform_unhandled
          , let term = sp.value +: fx_n.value -:. 2 in
            sequence
              ~writes:[ term, val_long trap_off.value; term +:. 1, val_long extra_args.value ]
              After.resume
            @ [ fx_arg <-- data_q; fx_raise <--. 1; sp <-- term ] )
        ; ( Divide
          , let partial = sel_bottom div_r.value (w - 1) @: msb div_n.value in
            let fits = partial >=: div_d.value in
            [ div_r <-- mux2 fits (partial -: div_d.value) partial
            ; div_q <-- sel_bottom div_q.value (w - 1) @: fits
            ; div_n <-- sll div_n.value 1
            ; div_count <-- div_count.value -:. 1
            ; when_ (div_count.value ==:. 1) [ sm.set_next Divide_done ]
            ] )
        ; ( Divide_done
          , let negate_if c v = mux2 c (zero w -: v) v in
            [ accu
              <-- val_long
                    (mux2
                       div_mod.value
                       (negate_if div_negative_r.value div_r.value)
                       (negate_if div_negative_q.value div_q.value))
            ; sm.set_next Fetch
            ] )
        ; ( Switch_tag
          , [ switch_index <-- switch_nint.value +: uresize (sel_bottom data_q 8) w
            ; sm.set_next Switch_read
            ] )
        ; ( Switch_read
          , [ code_raddr <-- pc.value +:. 2 +: switch_index.value; sm.set_next Switch_entry ] )
        ; (* Offsets are relative to the start of the table, pc + 2. *)
          Switch_entry, [ pc <-- pc.value +:. 2 +: code_q; sm.set_next Fetch ]
        ; ( Offsetref
          , write (word_of accu.value) (data_q +: field_offset.value)
            @ [ accu <-- val_unit; sm.set_next Fetch ] )
        ; ( Vectlength
          , let size = uresize (srl data_q 10) w in
            let double_array = sel_bottom data_q 8 ==:. 254 in
            (* A float array's size is in words; two per double on 32-bit. *)
            [ accu <-- val_long (mux2 double_array (srl size 1) size); sm.set_next Fetch ] )
        ; Setvectitem, write mem_addr.value data_q @ [ sm.set_next Fetch ]
        ; ( Setbyte_value
          , [ byte_value <-- sel_bottom (long_val data_q) 8
            ; data_raddr <-- mem_addr.value
            ; sm.set_next Setbyte_write
            ] )
        ; ( Setbyte_write
          , let bytes = split_lsb ~part_width:8 data_q in
            let updated =
              List.mapi bytes ~f:(fun n b ->
                mux2 (byte_lane.value ==:. n) byte_value.value b)
            in
            write mem_addr.value (concat_lsb updated) @ [ sm.set_next Fetch ] )
        ; (* caml_bytes_of_string: copy the block whose header we just read. *)
          ( Copy_string
          , let size = uresize (srl data_q 10) w in
            let block = heap.value in
            allocate ~words:(size +:. 1)
            @@ sequence
                 ~copy:(`Up, word_of accu.value, block +:. 1, size)
                 ~writes:[ block, data_q ]
                 After.fetch
            @ [ accu <-- pointer (block +:. 1)
              ; heap <-- block +:. 1 +: size
              ; pc <-- pc.value +:. 2
              ] )
        ; ( Gc_start
          , [ to_free <-- to_lo.value
            ; weak_head <--. 0
            ; fwd_offset <--. 0
            ; fv <-- accu.value
            ; gc_ret <--. Gc_return.accu
            ; sm.set_next Fwd_check
            ] )
        ; (* Forward [fv]: if it points into from-space, make sure its block
             has been copied to to-space, and replace [fv] by the new address. *)
          ( Fwd_check
          , [ if_
                (is_from_pointer fv.value)
                [ data_raddr <-- word_of fv.value -:. 1; sm.set_next Fwd_header ]
                [ sm.set_next Fwd_return ]
            ] )
        ; ( Fwd_header
          , let h = data_q in
            let size = uresize (srl h 10) w in
            let tag = sel_bottom h 8 in
            let colour = h.:[9, 8] in
            [ if_
                (tag ==:. Layout.infix_tag)
                [ (* An infix pointer: go back [size] words to the start of
                     the closure, and remember the offset. *)
                  fwd_offset <-- fwd_offset.value +: sll size 2
                ; fv <-- fv.value -: sll size 2
                ; sm.set_next Fwd_reread
                ]
              @@ elif
                   (colour ==:. Layout.forwarded_colour)
                   [ data_raddr <-- word_of fv.value; sm.set_next Fwd_forwarded ]
              @@ elif
                   (to_free.value +: size +:. 1 >: to_hi.value)
                   (* More live data than a semispace holds. *)
                   [ out_of_memory <--. 1; sm.set_next Halted ]
                   [ (* Copy the block: header now, fields in [Fwd_copy]. *)
                     data_we <-- vdd
                   ; data_waddr <-- to_free.value
                   ; data_wdata <-- h
                   ; fwd_header <-- h
                   ; fwd_new <-- to_free.value
                   ; to_free <-- to_free.value +: size +:. 1
                   ; gc_rd <-- word_of fv.value
                   ; gc_wr <-- to_free.value +:. 1
                   ; gc_left <-- size
                   ; gc_pending <--. 0
                   ; sm.set_next Fwd_copy
                   ]
            ] )
        ; Fwd_reread, [ data_raddr <-- word_of fv.value -:. 1; sm.set_next Fwd_header ]
        ; ( Fwd_forwarded
          , [ fv <-- data_q +: fwd_offset.value; sm.set_next Fwd_return ] )
        ; ( Fwd_copy
          , [ when_
                gc_pending.value
                (write gc_wr.value data_q @ [ gc_wr <-- gc_wr.value +:. 1 ])
            ; if_
                (gc_left.value ==:. 0)
                [ gc_pending <--. 0; sm.set_next Fwd_mark_header ]
                [ data_raddr <-- gc_rd.value
                ; gc_rd <-- gc_rd.value +:. 1
                ; gc_left <-- gc_left.value -:. 1
                ; gc_pending <--. 1
                ]
            ] )
        ; (* Leave a forwarding address in the old block. *)
          ( Fwd_mark_header
          , write
              (word_of fv.value -:. 1)
              (fwd_header.value |: of_int ~width:w (Layout.forwarded_colour lsl 8))
            @ [ sm.set_next Fwd_mark_field ] )
        ; ( Fwd_mark_field
          , let new_value = pointer (fwd_new.value +:. 1) in
            write (word_of fv.value) new_value
            @ [ fv <-- new_value +: fwd_offset.value; sm.set_next Fwd_return ] )
        ; ( Fwd_return
          , [ fwd_offset <--. 0
            ; switch
                gc_ret.value
                [ ( of_int ~width:3 Gc_return.accu
                  , [ accu <-- fv.value
                    ; fv <-- env.value
                    ; gc_ret <--. Gc_return.env
                    ; sm.set_next Fwd_check
                    ] )
                ; ( of_int ~width:3 Gc_return.env
                  , [ env <-- fv.value
                    ; fv <-- globals.value
                    ; gc_ret <--. Gc_return.globals
                    ; sm.set_next Fwd_check
                    ] )
                ; ( of_int ~width:3 Gc_return.globals
                  , [ globals <-- fv.value; gc_slot <--. 0; sm.set_next Gc_slot ] )
                ; ( of_int ~width:3 Gc_return.stack
                  , write gc_index.value fv.value
                    @ [ gc_index <-- gc_index.value +:. 1; sm.set_next Gc_stack_read ] )
                ; ( of_int ~width:3 Gc_return.field
                  , write scan_field.value fv.value @ [ sm.set_next Scan_next_field ] )
                ; ( of_int ~width:3 Gc_return.ephemeron
                  , write scan_field.value fv.value
                    @ [ ep_progress <--. 1; sm.set_next Ep_next ] )
                ]
            ] )
        ; (* Roots: every live stack, from its sp to its record's three
             handlers (slots 0 .. fiber_slots, the last being the main
             stack); then words 0 to 2: the DLS, named values and host root. *)
          ( Gc_slot
          , let r = record_of_slot gc_slot.value in
            [ if_
                (gc_slot.value ==:. l.fiber_slots + 1)
                [ gc_index <--. 0
                ; gc_end <--. Layout.host_root_word + 1
                ; sm.set_next Gc_stack_read
                ]
              @@ elif
                   (gc_slot.value ==:. l.fiber_slots + 2)
                   [ scan <-- to_lo.value; sm.set_next Scan_header ]
                   [ data_raddr <-- r +:. Layout.record_live
                   ; gc_end <-- r +:. 3
                   ; sm.set_next Gc_slot_live
                   ]
            ] )
        ; ( Gc_slot_live
          , [ if_
                (data_q ==:. 0)
                [ gc_slot <-- gc_slot.value +:. 1; sm.set_next Gc_slot ]
                [ data_raddr <-- gc_end.value -:. 3 +:. Layout.record_sp
                ; sm.set_next Gc_slot_sp
                ]
            ] )
        ; ( Gc_slot_sp
          , [ gc_index <-- mux2 (gc_end.value -:. 3 ==: cur_rec.value) sp.value data_q
            ; sm.set_next Gc_stack_read
            ] )
        ; ( Gc_stack_read
          , [ if_
                (gc_index.value ==: gc_end.value)
                [ gc_slot <-- gc_slot.value +:. 1; sm.set_next Gc_slot ]
                [ data_raddr <-- gc_index.value; sm.set_next Gc_stack_value ]
            ] )
        ; ( Gc_stack_value
          , [ fv <-- data_q; gc_ret <--. Gc_return.stack; sm.set_next Fwd_check ] )
        ; (* Cheney scan: forward the fields of every block copied so far,
             which copies more blocks, until the scan catches up. *)
          ( Scan_header
          , [ if_
                (scan.value ==: to_free.value)
                [ sm.set_next Ep_start ]
                [ data_raddr <-- scan.value; sm.set_next Scan_block ]
            ] )
        ; ( Scan_block
          , let size = uresize (srl data_q 10) w in
            let tag = sel_bottom data_q 8 in
            let weak =
              (data_q.:[9, 8] ==:. Layout.weak_colour) &: (tag ==:. 0) &: (size >=:. 2)
            in
            [ scan_next <-- scan.value +: size +:. 1
            ; if_
                ((tag >=:. Layout.no_scan_tag) |: (size ==:. 0))
                [ scan <-- scan.value +: size +:. 1; sm.set_next Scan_header ]
              @@ elif
                   weak
                   (* Neither keys nor data: they wait for the ephemeron and
                      weak passes. Link the block into their list. *)
                   (write (scan.value +:. 1) (val_long weak_head.value)
                    @ [ weak_head <-- scan.value +:. 1
                      ; scan <-- scan.value +: size +:. 1
                      ; sm.set_next Scan_header
                      ])
                   [ scan_field <-- scan.value +:. 1
                   ; scan_end <-- scan.value +: size
                   ; sm.set_next Scan_field_read
                   ]
            ] )
        ; Scan_field_read, [ data_raddr <-- scan_field.value; sm.set_next Scan_field_value ]
        ; ( Scan_field_value
          , [ fv <-- data_q; gc_ret <--. Gc_return.field; sm.set_next Fwd_check ] )
        ; ( Scan_next_field
          , [ if_
                (scan_field.value ==: scan_end.value)
                [ scan <-- scan_next.value; sm.set_next Scan_header ]
                [ scan_field <-- scan_field.value +:. 1; sm.set_next Scan_field_read ]
            ] )
        ; (* The ephemeron pass. An ephemeron's data is live if the
             ephemeron is and all its keys are: copy the data of any whose
             keys have all been copied (their old headers say forwarded),
             then let the scan carry on from there, which may make more keys
             live; repeat until a pass copies nothing. *)
          Ep_start, [ ep_cur <-- weak_head.value; ep_progress <--. 0; sm.set_next Ep_block ]
        ; ( Ep_block
          , [ if_
                (ep_cur.value ==:. 0)
                [ if_ ep_progress.value [ sm.set_next Scan_header ] [ sm.set_next Wk_block ] ]
                [ data_raddr <-- ep_cur.value -:. 1; sm.set_next Ep_header ]
            ] )
        ; ( Ep_header
          , [ ep_size <-- uresize (srl data_q 10) w
            ; data_raddr <-- ep_cur.value +:. 1
            ; sm.set_next Ep_data
            ] )
        ; ( Ep_data
          , [ if_
                (is_from_pointer data_q)
                [ ep_data <-- data_q
                ; data_raddr <-- word_of data_q -:. 1
                ; sm.set_next Ep_data_hdr
                ]
                [ sm.set_next Ep_next ]
            ] )
        ; ( Ep_data_hdr
          , [ if_
                (data_q.:[9, 8] ==:. Layout.forwarded_colour)
                (* Live already: the weak pass updates the field. *)
                [ sm.set_next Ep_next ]
                [ ep_k <--. 2; sm.set_next Ep_key ]
            ] )
        ; ( Ep_key
          , [ if_
                (ep_k.value ==: ep_size.value)
                (* All keys live: the data is too. *)
                [ fv <-- ep_data.value
                ; gc_ret <--. Gc_return.ephemeron
                ; scan_field <-- ep_cur.value +:. 1
                ; sm.set_next Fwd_check
                ]
                [ data_raddr <-- ep_cur.value +: ep_k.value; sm.set_next Ep_key_val ]
            ] )
        ; ( Ep_key_val
          , [ if_
                (is_from_pointer data_q)
                [ ep_v <-- data_q; data_raddr <-- word_of data_q -:. 1; sm.set_next Ep_key_hdr ]
                [ ep_k <-- ep_k.value +:. 1; sm.set_next Ep_key ]
            ] )
        ; ( Ep_key_hdr
          , let size = uresize (srl data_q 10) w in
            [ if_
                (sel_bottom data_q 8 ==:. Layout.infix_tag)
                [ ep_v <-- ep_v.value -: sll size 2
                ; data_raddr <-- word_of (ep_v.value -: sll size 2) -:. 1
                ]
              @@ elif
                   (data_q.:[9, 8] ==:. Layout.forwarded_colour)
                   [ ep_k <-- ep_k.value +:. 1; sm.set_next Ep_key ]
                   (* A dead key (so far). *)
                   [ sm.set_next Ep_next ]
            ] )
        ; Ep_next, [ data_raddr <-- ep_cur.value; sm.set_next Ep_link ]
        ; Ep_link, [ ep_cur <-- long_val data_q; sm.set_next Ep_block ]
        ; (* Everything live is copied: now each weak block's keys. One
             that was copied (its old header says forwarded) gets its new
             address; one that wasn't is dead: cleared, with the data. *)
          ( Wk_block
          , [ if_
                (weak_head.value ==:. 0)
                [ sm.set_next Gc_done ]
                [ wk_b <-- weak_head.value
                ; data_raddr <-- weak_head.value -:. 1
                ; sm.set_next Wk_header
                ]
            ] )
        ; ( Wk_header
          , [ wk_size <-- uresize (srl data_q 10) w
            ; wk_k <--. 2
            ; wk_cleared <--. 0
            ; data_raddr <-- wk_b.value
            ; sm.set_next Wk_link
            ] )
        ; Wk_link, [ weak_head <-- long_val data_q; sm.set_next Wk_key ]
        ; ( Wk_key
          , [ if_
                (wk_k.value ==: wk_size.value)
                [ sm.set_next Wk_finish ]
                [ data_raddr <-- wk_b.value +: wk_k.value; sm.set_next Wk_key_val ]
            ] )
        ; ( Wk_key_val
          , [ if_
                (is_from_pointer data_q)
                [ wk_v <-- data_q
                ; wk_off <--. 0
                ; data_raddr <-- word_of data_q -:. 1
                ; sm.set_next Wk_key_hdr
                ]
                [ wk_k <-- wk_k.value +:. 1; sm.set_next Wk_key ]
            ] )
        ; ( Wk_key_hdr
          , let size = uresize (srl data_q 10) w in
            [ if_
                (sel_bottom data_q 8 ==:. Layout.infix_tag)
                (* Inside a closure: it lives if the closure does. *)
                [ wk_off <-- wk_off.value +: sll size 2
                ; wk_v <-- wk_v.value -: sll size 2
                ; data_raddr <-- word_of (wk_v.value -: sll size 2) -:. 1
                ]
              @@ elif
                   (data_q.:[9, 8] ==:. Layout.forwarded_colour)
                   [ data_raddr <-- word_of wk_v.value; sm.set_next Wk_key_new ]
                   (write (wk_b.value +: wk_k.value) ephe_none
                    @ [ wk_cleared <--. 1; wk_k <-- wk_k.value +:. 1; sm.set_next Wk_key ])
            ] )
        ; ( Wk_key_new
          , write (wk_b.value +: wk_k.value) (data_q +: wk_off.value)
            @ [ wk_k <-- wk_k.value +:. 1; sm.set_next Wk_key ] )
        ; (* The link back to (); the data cleared with any key, or else
             moved to its copy (or cleared if it was never copied). *)
          ( Wk_finish
          , write wk_b.value val_unit
            @ [ data_raddr <-- wk_b.value +:. 1; sm.set_next Wk_finish2 ] )
        ; ( Wk_finish2
          , [ if_
                wk_cleared.value
                (write (wk_b.value +:. 1) ephe_none @ [ sm.set_next Wk_block ])
                [ if_
                    (is_from_pointer data_q)
                    [ wk_v <-- data_q; data_raddr <-- word_of data_q -:. 1; sm.set_next Wk_data_hdr ]
                    [ sm.set_next Wk_block ]
                ]
            ] )
        ; ( Wk_data_hdr
          , [ if_
                (data_q.:[9, 8] ==:. Layout.forwarded_colour)
                [ data_raddr <-- word_of wk_v.value; sm.set_next Wk_data_new ]
                (write (wk_b.value +:. 1) ephe_none @ [ sm.set_next Wk_block ])
            ] )
        ; Wk_data_new, write (wk_b.value +:. 1) data_q @ [ sm.set_next Wk_block ]
        ; ( Gc_done
          , [ heap <-- to_free.value
            ; from_lo <-- to_lo.value
            ; from_hi <-- to_hi.value
            ; to_lo <-- from_lo.value
            ; to_hi <-- from_hi.value
            ; collections <-- collections.value +:. 1
            ; retrying <--. 1
            ; sm.set_next Fetch_after_gc
            ] )
        ; ( Host_call
          , [ if_
                i.start
                (* A new program, after the last one exited during a host
                   call (caml_sys_exit). *)
                start
              @@ elif
                   i.host_continue
                [ accu <-- i.host_result
                ; heap <-- i.host_heap
                ; sp <-- sp.value +: host_pop.value
                ; pc <-- pc.value +: host_length.value
                ; host_need <--. host_reserve
                ; if_
                    fx_unhandled.value
                    (* REPERFORMTERM: the exception is at sp[0]. (The host
                       owns the read port until we leave this state.) *)
                    [ fx_unhandled <--. 0; sm.set_next Reperform_read ]
                    [ sm.set_next Fetch ]
                ]
              @@ elif
                   i.host_raise
                   [ accu <-- i.host_result
                   ; heap <-- i.host_heap
                   ; host_need <--. host_reserve
                   ; fx_unhandled <--. 0
                   ; sm.set_next Raise
                   ]
              @@ elif
                   i.host_collect
                   [ host_need <--. host_reserve; sm.set_next Gc_start ]
              @@ elif
                   i.host_set_globals
                   (* caml_realloc_global: the host copied the global data
                      to a bigger block. *)
                   [ globals <-- i.host_result ]
              @@ elif
                   i.host_retry
                   (* Run the C_CALL again with more heap reserved, which
                      collects first if it doesn't fit. Not a new
                      instruction, and not a retry after a collection. *)
                   [ host_need <-- i.host_result
                   ; retrying <--. 0
                   ; sm.set_next Fetch_after_gc
                   ]
                   []
            ] )
        ; (* caml_ml_string_length: (4 * size - 1) minus the padding count in
             the block's last byte. *)
          ( Io_read
          , [ accu <-- val_long i.io_rdata; pc <-- pc.value +:. 2; sm.set_next Fetch ] )
        ; ( Prim_string_header
          , [ prim_index <-- uresize (srl data_q 10) w; sm.set_next Prim_string_read ] )
        ; ( Prim_string_read
          , [ data_raddr <-- word_of accu.value +: prim_index.value -:. 1
            ; sm.set_next Prim_string_last
            ] )
        ; ( Prim_string_last
          , [ accu
              <-- val_long
                    (sll prim_index.value 2 -:. 1 -: uresize (sel_top data_q 8) w)
            ; pc <-- pc.value +:. 2
            ; sm.set_next Fetch
            ] )
        ; (* Boxed integers: the operands' words... *)
          ( Box_a1
          , [ a_lo <-- data_q
            ; if_
                src64
                [ data_raddr <-- word_of accu.value +:. 2; sm.set_next Box_a2 ]
                ([ a_hi <-- sext data_q ] @ box_after_a)
            ] )
        ; Box_a2, [ a_hi <-- data_q ] @ box_after_a
        ; ( Box_b1
          , [ b_lo <-- data_q
            ; if_
                kind64
                [ data_raddr <-- word_of bx_b.value +:. 2; sm.set_next Box_b2 ]
                [ b_hi <-- sext data_q; sm.set_next Box_compute ]
            ] )
        ; Box_b2, [ b_hi <-- data_q; sm.set_next Box_compute ]
        ; (* ... the operation, in 64 bits ... *)
          ( Box_compute
          , let a = a_hi.value @: a_lo.value
            and b = b_hi.value @: b_lo.value in
            let count = mux2 kind64 (sel_bottom b_lo.value 6) (zero 1 @: sel_bottom b_lo.value 5) in
            let shifted f x = log_shift f x count in
            let result =
              List.fold
                Primitive.Boxed.
                  [ Add, a +: b
                  ; Sub, a -: b
                  ; And, a &: b
                  ; Or, a |: b
                  ; Xor, a ^: b
                  ; Neg, zero 64 -: a
                  ; Shift_left, shifted sll a
                  ; Shift_right, shifted sra a
                  ; ( Shift_right_unsigned
                    , shifted srl (mux2 kind64 a (zero w @: a_lo.value)) )
                  ]
                ~init:a (* of_int and the conversions: the value itself *)
                ~f:(fun acc (o, v) -> mux2 (bx_op.value ==: box_op o) v acc)
            in
            let negative x = msb x in
            let abs x = mux2 (negative x) (zero 64 -: x) x in
            [ if_
                (op_is [ Compare ])
                ([ accu
                   <-- mux2
                         (a <+ b)
                         (val_int (-1))
                         (mux2 (a ==: b) (val_int 0) (val_int 1))
                 ; sp <-- sp.value +:. 1
                 ]
                 @ next 2)
              @@ elif (op_is [ To_int ]) ([ accu <-- val_long a_lo.value ] @ next 2)
              @@ elif
                   (op_is [ Mul ])
                   [ bx_p0 <-- a_lo.value *: b_lo.value
                   ; bx_p1 <-- sel_bottom (a_lo.value *: b_hi.value) w
                   ; bx_p2 <-- sel_bottom (a_hi.value *: b_lo.value) w
                   ; sm.set_next Box_mul
                   ]
              @@ elif
                   (op_is [ Div; Mod ])
                   [ if_
                       (b ==:. 0)
                       (* Division_by_zero: the host raises it. *)
                       (host_call ~nargs:(of_int ~width:w 2) ~length:2)
                       [ dv_n <-- abs a
                       ; dv_d <-- abs b
                       ; dv_q <--. 0
                       ; dv_r <--. 0
                       ; dv_count <--. 64
                       ; dv_negq <-- (negative a ^: negative b)
                       ; dv_negr <-- negative a
                       ; sm.set_next Box_div
                       ]
                   ]
                   [ bx_r <-- result; sm.set_next Box_result ]
            ] )
        ; ( Box_mul
          , [ bx_r
              <-- bx_p0.value +: (uresize (bx_p1.value +: bx_p2.value) 64 |> fun x -> sll x 32)
            ; sm.set_next Box_result
            ] )
        ; ( Box_div
          , (* As DIVINT, on 64-bit magnitudes. *)
            let partial = sel_bottom dv_r.value 63 @: msb dv_n.value in
            let fits = partial >=: dv_d.value in
            [ dv_r <-- mux2 fits (partial -: dv_d.value) partial
            ; dv_q <-- sel_bottom dv_q.value 63 @: fits
            ; dv_n <-- sll dv_n.value 1
            ; dv_count <-- dv_count.value -:. 1
            ; when_ (dv_count.value ==:. 1) [ sm.set_next Box_div_done ]
            ] )
        ; ( Box_div_done
          , let negate_if c v = mux2 c (zero 64 -: v) v in
            [ bx_r
              <-- mux2
                    (op_is [ Mod ])
                    (negate_if dv_negr.value dv_r.value)
                    (negate_if dv_negq.value dv_q.value)
            ; sm.set_next Box_result
            ] )
        ; (* ... and the result, boxed: [id; lo] or [id; lo; hi]. *)
          ( Box_result
          , let out_kind =
              mux2
                (op_is [ To_int32 ])
                (box_kind Int32)
                (mux2 (op_is [ To_nativeint ]) (box_kind Nativeint) bx_kind.value)
            in
            let out64 = out_kind ==: box_kind Int64 in
            let size = mux2 out64 (of_int ~width:w 3) (of_int ~width:w 2) in
            let id =
              mux out_kind
                (List.map
                   [ Layout.custom_int32; Layout.custom_int64; Layout.custom_nativeint ]
                   ~f:(of_int ~width:w))
            in
            let block = heap.value in
            allocate
              ~words:(size +:. 1)
              (sequence
                 ~writes:
                   [ block, header ~size ~tag:(of_int ~width:w Layout.custom_tag)
                   ; block +:. 1, id
                   ; block +:. 2, sel_bottom bx_r.value w
                   ; ( block +: mux2 out64 (of_int ~width:w 3) (of_int ~width:w 2)
                     , mux2 out64 (sel_top bx_r.value w) (sel_bottom bx_r.value w) )
                   ]
                 After.fetch
               @ [ accu <-- pointer (block +:. 1)
                 ; heap <-- block +:. 1 +: size
                 ; sp <-- mux2 binary (sp.value +:. 1) sp.value
                 ; pc <-- pc.value +:. 2
                 ]) )
        ; (* caml_string_get, caml_bytes_get and caml_bytes_set: the length
             from the header and the last word, then the byte access of
             GETSTRINGCHAR or SETBYTESCHAR. Out of range: the host raises. *)
          ( Prim_byte_header
          , let size = uresize (srl data_q 10) w in
            [ data_raddr <-- word_of accu.value +: size -:. 1
            ; c_s1 <-- size
            ; sm.set_next Prim_byte_last
            ] )
        ; ( Prim_byte_last
          , [ c_s2 <-- sll c_s1.value 2 -:. 1 -: uresize (sel_top data_q 8) w
            ; sm.set_next Prim_byte_check
            ] )
        ; ( Prim_byte_check
          , let address = accu.value +: prim_index.value in
            [ if_
                (prim_index.value <: c_s2.value)
                [ if_
                    prim_store.value
                    [ mem_addr <-- word_of address
                    ; byte_lane <-- sel_bottom address 2
                    ; data_raddr <-- sp.value +:. 1
                    ; sp <-- sp.value +:. 2
                    ; accu <-- val_unit
                    ; pc <-- pc.value +:. 2
                    ; sm.set_next Setbyte_value
                    ]
                    (load_late (word_of address)
                     @ [ byte_lane <-- sel_bottom address 2
                       ; load_byte <--. 1
                       ; sp <-- sp.value +:. 1
                       ; pc <-- pc.value +:. 2
                       ])
                ]
                [ if_
                    prim_store.value
                    (host_call ~nargs:(of_int ~width:w 3) ~length:2)
                    (host_call ~nargs:(of_int ~width:w 2) ~length:2)
                ]
            ] )
        ; (* caml_blit_string/bytes: the rest of the arguments, then a byte
             at a time: read the source word, then the destination word,
             and write it back with the byte replaced. *)
          ( Blit_dst
          , [ data_raddr <-- sp.value +:. 2
            ; bl_dst <-- mux2 bl_words.value (word_of data_q +:. 2) data_q
            ; sm.set_next Blit_dst_offset
            ] )
        ; ( Blit_dst_offset
          , [ data_raddr <-- sp.value +:. 3
            ; bl_dst <-- bl_dst.value +: long_val data_q
            ; sm.set_next Blit_len
            ] )
        ; ( Blit_len
          , let len = long_val data_q in
            (* Overlapping with the destination above the source: copy from
               the end, as memmove does. *)
            let down = (bl_dst.value >: bl_src.value) &: (bl_dst.value <: bl_src.value +: len) in
            [ bl_len <-- len
            ; bl_down <-- down
            ; when_
                down
                [ bl_src <-- bl_src.value +: len -:. 1; bl_dst <-- bl_dst.value +: len -:. 1 ]
            ; sm.set_next Blit_loop
            ] )
        ; ( Blit_loop
          , [ if_
                (bl_len.value ==:. 0 |: msb bl_len.value)
                [ if_
                    bl_input.value
                    (* A file read (Fr_last): how many bytes, three arguments. *)
                    ([ accu <-- val_long bl_n.value; sp <-- sp.value +:. 3; bl_input <--. 0 ] @ next 2)
                    ([ accu <-- val_unit; sp <-- sp.value +: bl_pop.value ] @ next 2)
                ]
                [ if_
                    bl_words.value
                    [ data_raddr <-- bl_src.value; sm.set_next Wblit_word ]
                    (bs_take ~down:bl_down.value ~ret:Blit_loop (fun b ->
                       [ byte_value <-- b; data_raddr <-- word_of bl_dst.value; sm.set_next Blit_dst_word ]))
                ]
            ] )
        ; ( Wblit_word
          , let step r = mux2 bl_down.value (r -:. 1) (r +:. 1) in
            write bl_dst.value data_q
            @ [ bl_src <-- step bl_src.value
              ; bl_dst <-- step bl_dst.value
              ; bl_len <-- bl_len.value -:. 1
              ; sm.set_next Blit_loop
              ] )
        ; (* Weak arrays and ephemerons: read a slot, then answer an option
             (allocating Some v) or a bool; write a slot. *)
          Weak_read, [ data_raddr <-- mem_addr.value; sm.set_next Weak_got ]
        ; ( Weak_got
          , let empty = data_q ==: ephe_none in
            let finish = [ sp <-- sp.value +: uresize weak_pop.value w; pc <-- pc.value +:. 2 ] in
            [ if_
                weak_check.value
                ([ accu <-- val_bool ~:empty; sm.set_next Fetch ] @ finish)
                [ if_
                    empty
                    ([ accu <-- val_int 0; sm.set_next Fetch ] @ finish)
                    (allocate
                       ~words:(of_int ~width:w 2)
                       (sequence
                          ~writes:
                            [ heap.value, header ~size:(one w) ~tag:(zero w)
                            ; heap.value +:. 1, data_q
                            ]
                          After.fetch
                        @ [ accu <-- pointer (heap.value +:. 1); heap <-- heap.value +:. 2 ]
                        @ finish))
                ]
            ] )
        ; ( Weak_store
          , write mem_addr.value data_q
            @ [ accu <-- val_unit; sp <-- sp.value +: uresize weak_pop.value w ]
            @ next 2 )
        ; ( Weak_store_none
          , write mem_addr.value ephe_none
            @ [ accu <-- val_unit; sp <-- sp.value +:. 1 ]
            @ next 2 )
        ; ( Weak_fill
          , (* Field 0 (the link) is (), the rest empty. *)
            write (bl_dst.value +: bl_src.value) (mux2 (bl_src.value ==:. 1) val_unit ephe_none)
            @ [ bl_src <-- bl_src.value +:. 1
              ; when_
                  (bl_src.value ==: bl_len.value -:. 1)
                  ([ accu <-- pointer (bl_dst.value +:. 1)
                   ; heap <-- bl_dst.value +: bl_len.value
                   ]
                   @ next 2)
              ] )
        ; ( Blit_dst_word
          , let lane = sel_bottom bl_dst.value 2 in
            let updated =
              List.mapi (split_lsb ~part_width:8 data_q) ~f:(fun n b ->
                mux2 (lane ==:. n) byte_value.value b)
            in
            let step r = mux2 bl_down.value (r -:. 1) (r +:. 1) in
            write (word_of bl_dst.value) (concat_lsb updated)
            @ [ bl_dst <-- step bl_dst.value
              ; bl_len <-- bl_len.value -:. 1
              ; sm.set_next Blit_loop
              ] )
        ; (* Generic array access, with the array's header in data_q. Float
             arrays (flat doubles) and out-of-range indices are left to the
             host, which boxes the float or raises Invalid_argument. *)
          ( Ch_ofs
          , [ p_addr <-- p_b.value +: long_val data_q
            ; bs_addr <-- p_b.value +: long_val data_q
            ; data_raddr <-- sp.value +:. 2
            ; sm.set_next Ch_len
            ] )
        ; Ch_len, [ p_count <-- long_val data_q; sm.set_next Ch_mode ]
        ; ( Ch_mode
          , [ io_re <-- vdd; io_addr <--. Io_map.stdio; sm.set_next Ch_mode_got ] )
        ; ( Ch_mode_got
          , [ ch_stdio <-- lsb i.io_rdata; data_raddr <-- word_of accu.value; sm.set_next Ch_id ] )
        ; ( Ch_id
          , [ if_
                (data_q ==:. Layout.custom_channel)
                [ data_raddr <-- word_of accu.value +:. 1; sm.set_next Ch_fd ]
                (host_call ~nargs:ch_nargs.value ~length:2)
            ] )
        ; ( Ch_fd
          , let fd = long_val data_q in
            let input = ch_kind.value >=:. 3 in
            [ ch_fd <-- fd
            ; if_
                (input &: is_file_fd fd)
                (* One of the image's files: its slot. *)
                [ data_raddr <-- fd_table +: sll (fd -:. Primitive.Static.first_fd) 1
                ; sm.set_next Fr_index
                ]
              @@ elif
                (ch_stdio.value
                 &: (ch_kind.value <>:. 5)
                 &: mux2 input (fd ==:. 0) ((fd ==:. 1) |: (fd ==:. 2)))
                [ if_ (ch_kind.value ==:. 0) ([ accu <-- val_unit ] @ next 2)
                  @@ elif
                       (ch_kind.value ==:. 4 &: (p_count.value ==:. 0))
                       ([ accu <-- val_int 0; sp <-- sp.value +:. 3 ] @ next 2)
                  @@ elif input [ p_c <--. 0; sm.set_next In_poll ]
                       [ sm.set_next Tp_next ]
                ]
                (host_call ~nargs:ch_nargs.value ~length:2)
            ] )
        ; In_poll, [ io_re <-- vdd; io_addr <--. Io_map.tty_in; sm.set_next In_got ]
        ; ( In_got
          , (* A character, or none yet: wait for the first, but after that
               return what's there. *)
            [ if_
                i.io_rdata.:(8)
                [ byte_value <-- sel_bottom i.io_rdata 8
                ; if_
                    (ch_kind.value ==:. 3)
                    ([ accu <-- val_long (uresize (sel_bottom i.io_rdata 8) w) ] @ next 2)
                    [ data_raddr <-- word_of p_addr.value; sm.set_next In_store ]
                ]
                [ if_
                    (p_c.value ==:. 0)
                    [ sm.set_next In_poll ]
                    ([ accu <-- val_long p_c.value; sp <-- sp.value +:. 3 ] @ next 2)
                ]
            ] )
        ; ( In_store
          , let lane = sel_bottom p_addr.value 2 in
            let merged =
              concat_lsb
                (List.init 4 ~f:(fun k ->
                   mux2 (lane ==:. k) byte_value.value data_q.:[(8 * k) + 7, 8 * k]))
            in
            write (word_of p_addr.value) merged
            @ [ p_addr <-- p_addr.value +:. 1
              ; p_c <-- p_c.value +:. 1
              ; if_
                  (p_c.value +:. 1 ==: p_count.value)
                  ([ accu <-- val_long (p_c.value +:. 1); sp <-- sp.value +:. 3 ] @ next 2)
                  [ sm.set_next In_poll ]
              ] )
        ; ( Tp_next
          , [ if_
                (p_count.value ==:. 0)
                ([ accu <-- val_unit; sp <-- sp.value +: p_pop.value ] @ next 2)
                [ if_
                    (ch_kind.value ==:. 2)
                    (bs_take ~ret:Tp_next (fun b -> [ byte_value <-- b; sm.set_next Tp_wait ]))
                    [ sm.set_next Tp_wait ]
                ]
            ] )
        ; Tp_wait, [ io_re <-- vdd; io_addr <--. Io_map.tty; sm.set_next Tp_room ]
        ; ( Tp_room
          , [ if_
                (lsb i.io_rdata)
                [ io_we <-- vdd
                ; io_addr <--. Io_map.tty
                ; io_wdata <-- uresize byte_value.value w
                ; p_count <-- p_count.value -:. 1
                ; sm.set_next Tp_next
                ]
                [ sm.set_next Tp_wait ]
            ] )
        ; ( Ios_header
          , (* int_of_string: [+-]?[0-9][0-9_]*, else the host. *)
            [ p_count <-- size_of data_q
            ; data_raddr <-- word_of accu.value +: size_of data_q -:. 1
            ; sm.set_next Ios_last
            ] )
        ; ( Ios_last
          , [ p_c <-- sll p_count.value 2 -:. 1 -: uresize (sel_top data_q 8) w
            ; bs_addr <-- accu.value
            ; p_count <--. 0
            ; p_a <--. 0
            ; p_b <--. 0
            ; ios_neg <--. 0
            ; sm.set_next Ios_read
            ] )
        ; ( Ios_read
          , [ if_
                (p_count.value ==: p_c.value)
                [ if_
                    (p_b.value ==:. 0)
                    (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                    ([ accu <-- val_long (mux2 ios_neg.value (zero w -: p_a.value) p_a.value) ] @ next 2)
                ]
                (bs_take ~ret:Ios_read (fun c ->
                  let d = uresize (c -:. Char.to_int '0') w in
              let v = sll p_a.value 3 +: sll p_a.value 1 +: d in
              let limit = mux2 ios_neg.value (of_int ~width:w (1 lsl 30)) (of_int ~width:w ((1 lsl 30) - 1)) in
              let step = [ p_count <-- p_count.value +:. 1; sm.set_next Ios_read ] in
              [ if_
                  ((p_count.value ==:. 0) &: ((c ==:. Char.to_int '-') |: (c ==:. Char.to_int '+')))
                  ([ ios_neg <-- (c ==:. Char.to_int '-') ] @ step)
                @@ elif
                     ((c >=:. Char.to_int '0') &: (c <=:. Char.to_int '9'))
                     [ (* Overflow (or a value too big to check this way): the host. *)
                       if_
                         ((p_a.value >:. 107374182) |: (v >: limit))
                         (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                         ([ p_a <-- v; p_b <-- p_b.value +:. 1 ] @ step)
                     ]
                @@ elif ((c ==:. Char.to_int '_') &: (p_b.value <>:. 0)) step
                     (host_call ~nargs:(of_int ~width:w 1) ~length:2)
              ]))
            ] )
        ; (* float_of_string: [+-]digits[.digits][(e|E)[+-]digits], '_'
             anywhere, at most 15 significant digits and a power of ten
             up to 22: the digits (an exact double) times or over the
             power (exact too), one rounding, as strtod's (Clinger's fast
             path). Anything else: the host. *)
          ( Fs_header
          , [ p_count <-- size_of data_q
            ; data_raddr <-- word_of accu.value +: size_of data_q -:. 1
            ; sm.set_next Fs_last
            ] )
        ; ( Fs_last
          , [ p_c <-- sll p_count.value 2 -:. 1 -: uresize (sel_top data_q 8) w
            ; bs_addr <-- accu.value
            ; p_count <--. 0
            ; fs_mant <--. 0
            ; fs_digits <--. 0
            ; fs_frac <--. 0
            ; fs_phase <--. 0
            ; fs_exp <--. 0
            ; fs_exp_neg <--. 0
            ; fs_exp_digits <--. 0
            ; fs_neg <--. 0
            ; fs_any <--. 0
            ; sm.set_next Fs_read
            ] )
        ; ( Fs_read
          , let k = mux2 fs_exp_neg.value (zero w -: fs_exp.value) fs_exp.value -: fs_frac.value in
            let to_host = host_call ~nargs:(of_int ~width:w 1) ~length:2 in
            [ if_
                (p_count.value ==: p_c.value)
                [ if_
                    (~:(fs_any.value) |: ((fs_phase.value >=:. 2) &: ~:(fs_exp_digits.value)))
                    to_host
                  @@ elif
                       (fs_mant.value ==:. 0)
                       (* Zero, whatever the exponent. *)
                       [ fl_r <-- (fs_neg.value @: zero 63); fl_kind <--. 4; sm.set_next Fl_alloc ]
                  @@ elif
                       ((k >+. 22) |: (k <+. -22))
                       to_host
                       [ fa <-- fs_mant.value
                       ; fb <-- fs_power (mux2 (msb k) (zero w -: k) k)
                       ; fpu_op <--. Fpu.Op.of_uint53
                       ; fs_exp <-- k
                       ; sm.set_next Fs_convert
                       ]
                ]
                (bs_take ~ret:Fs_read (fun c ->
                  let is c' = c ==:. Char.to_int c' in
              let digit = (c >=:. Char.to_int '0') &: (c <=:. Char.to_int '9') in
              let d = uresize (c -:. Char.to_int '0') 64 in
              let step = [ p_count <-- p_count.value +:. 1; sm.set_next Fs_read ] in
              let to_host = host_call ~nargs:(of_int ~width:w 1) ~length:2 in
              let phase k = fs_phase.value ==:. k in
              [ if_ (is '_') step
                @@ elif
                     ((p_count.value ==:. 0) &: (is '-' |: is '+'))
                     ([ fs_neg <-- is '-' ] @ step)
                @@ elif
                     (digit &: (phase 0 |: phase 1))
                     [ if_
                         ((fs_mant.value ==:. 0) &: (d ==:. 0))
                         (* A leading zero: insignificant, but after the point
                            it still moves the point. *)
                         ([ fs_any <--. 1; when_ (phase 1) [ fs_frac <-- fs_frac.value +:. 1 ] ] @ step)
                         [ if_
                             (fs_digits.value ==:. 15)
                             to_host
                             ([ fs_mant <-- sll fs_mant.value 3 +: sll fs_mant.value 1 +: d
                              ; fs_digits <-- fs_digits.value +:. 1
                              ; fs_any <--. 1
                              ; when_ (phase 1) [ fs_frac <-- fs_frac.value +:. 1 ]
                              ]
                              @ step)
                         ]
                     ]
                @@ elif ((is '.') &: phase 0) ([ fs_phase <--. 1 ] @ step)
                @@ elif ((is 'e' |: is 'E') &: ~:(fs_phase.value.:(1)) &: fs_any.value) ([ fs_phase <--. 2 ] @ step)
                @@ elif
                     ((is '-' |: is '+') &: phase 2)
                     ([ fs_exp_neg <-- is '-'; fs_phase <--. 3 ] @ step)
                @@ elif
                     (digit &: fs_phase.value.:(1))
                     [ if_
                         (fs_exp.value >:. 1000)
                         to_host
                         ([ fs_exp <-- sll fs_exp.value 3 +: sll fs_exp.value 1 +: sel_bottom d w
                          ; fs_exp_digits <--. 1
                          ; fs_phase <--. 3
                          ]
                          @ step)
                     ]
                     to_host
              ]))
            ] )
        ; Fs_convert, [ fpu_start <-- vdd; sm.set_next Fs_wait1 ]
        ; ( Fs_wait1
          , [ when_
                fpu.done_
                [ fa <-- fpu.result
                ; fpu_op <-- mux2 (msb fs_exp.value) (of_int ~width:3 Fpu.Op.div) (of_int ~width:3 Fpu.Op.mul)
                ; if_
                    (fs_exp.value ==:. 0)
                    [ fl_r <-- (fs_neg.value @: fpu.result.:[62, 0]); fl_kind <--. 4; sm.set_next Fl_alloc ]
                    [ sm.set_next Fs_scale ]
                ]
            ] )
        ; Fs_scale, [ fpu_start <-- vdd; sm.set_next Fs_wait2 ]
        ; ( Fs_wait2
          , [ when_
                fpu.done_
                [ fl_r <-- (fs_neg.value @: fpu.result.:[62, 0]); fl_kind <--. 4; sm.set_next Fl_alloc ]
            ] )
        ; (* format_float: the format's length (its last word), its
             words, then the double's, then the formatter; the string. *)
          ( Fs_header_ff
          , [ p_count <-- size_of data_q
            ; if_
                ((size_of data_q ==:. 1) |: (size_of data_q ==:. 2))
                [ data_raddr <-- word_of accu.value +: size_of data_q -:. 1; sm.set_next Ff_last ]
                (host_call ~nargs:(of_int ~width:w 2) ~length:2)
            ] )
        ; ( Ff_last
          , [ ff_length <-- sll p_count.value 2 -:. 1 -: uresize (sel_top data_q 8) w
            ; data_raddr <-- word_of accu.value
            ; sm.set_next Ff_w0
            ] )
        ; ( Ff_w0
          , let byte n = data_q.:[(8 * n) + 7, 8 * n] in
            let is n c = byte n ==:. Char.to_int c in
            let digit n = (byte n >=:. Char.to_int '0') &: (byte n <=:. Char.to_int '9') in
            let value n = sel_bottom (byte n -:. Char.to_int '0') 7 in
            (* The conversion: g, f or e (Fmt_float.Style). *)
            let conv n = is n 'g' |: is n 'f' |: is n 'e' in
            let style n =
              mux2 (is n 'f') (of_int ~width:2 Fmt_float.Style.f)
                (mux2 (is n 'e') (of_int ~width:2 Fmt_float.Style.e) (of_int ~width:2 Fmt_float.Style.g))
            in
            let to_host = host_call ~nargs:(of_int ~width:w 2) ~length:2 in
            [ if_
                (~:(is 0 '%'))
                to_host
              @@ elif
                   ((ff_length.value ==:. 2) &: conv 1)
                   [ ff_precision <--. 6
                   ; ff_style <-- style 1
                   ; data_raddr <-- word_of fl_b.value
                   ; sm.set_next Ff_x0
                   ]
              @@ elif
                   ((ff_length.value ==:. 4) &: is 1 '.' &: digit 2 &: conv 3)
                   [ ff_precision <-- value 2
                   ; ff_style <-- style 3
                   ; data_raddr <-- word_of fl_b.value
                   ; sm.set_next Ff_x0
                   ]
              @@ elif
                   ((ff_length.value ==:. 5) &: is 1 '.' &: digit 2 &: digit 3)
                   [ ff_precision <-- (sll (value 2) 3 +: sll (value 2) 1) +: value 3
                   ; data_raddr <-- word_of accu.value +:. 1
                   ; sm.set_next Ff_w1
                   ]
                   to_host
            ] )
        ; ( Ff_w1
          , [ if_
                (let c = sel_bottom data_q 8 in
                 ((c ==:. Char.to_int 'g') |: (c ==:. Char.to_int 'f') |: (c ==:. Char.to_int 'e'))
                 &: (ff_precision.value <=:. 26))
                [ ff_style
                  <-- (let c = sel_bottom data_q 8 in
                       mux2 (c ==:. Char.to_int 'f') (of_int ~width:2 Fmt_float.Style.f)
                         (mux2 (c ==:. Char.to_int 'e') (of_int ~width:2 Fmt_float.Style.e)
                            (of_int ~width:2 Fmt_float.Style.g)))
                ; data_raddr <-- word_of fl_b.value
                ; sm.set_next Ff_x0
                ]
                (host_call ~nargs:(of_int ~width:w 2) ~length:2)
            ] )
        ; Ff_x0, [ fa <-- (fa.value.:[63, 32] @: data_q); data_raddr <-- word_of fl_b.value +:. 1; sm.set_next Ff_x1 ]
        ; Ff_x1, [ fa <-- (data_q @: fa.value.:[31, 0]); sm.set_next Ff_start ]
        ; Ff_start, [ ff_start <-- vdd; sm.set_next Ff_wait ]
        ; ( Ff_wait
          , [ when_
                fmt.done_
                [ if_
                    fmt.ok
                    (let words = srl (uresize fmt.length w +:. 4) 2 in
                     allocate
                       ~words:(words +:. 1)
                       (write heap.value (header ~size:words ~tag:(of_int ~width:w Layout.string_tag))
                        @ [ ff_chars <-- fmt.chars
                          ; ff_len <-- fmt.length
                          ; p_count <-- words
                          ; ff_k <--. 0
                          ; sm.set_next Ff_write
                          ]))
                    (host_call ~nargs:(of_int ~width:w 2) ~length:2)
                ]
            ] )
        ; ( Ff_write
          , (* A word of the string a cycle; the last ends with its
               padding's count. *)
            let k = ff_k.value in
            let word = mux (sel_bottom k 4) (List.init 16 ~f:(fun n -> if n < 8 then ff_chars.value.:[(32 * n) + 31, 32 * n] else zero 32)) in
            let last = k ==: p_count.value -:. 1 in
            let pad = sel_bottom (sll p_count.value 2 -:. 1 -: uresize ff_len.value w) 8 in
            let word = mux2 last (word |: (pad @: zero 24)) word in
            [ if_
                (k ==: p_count.value)
                ([ accu <-- pointer (heap.value +:. 1)
                 ; heap <-- heap.value +:. 1 +: p_count.value
                 ; sp <-- sp.value +:. 1
                 ]
                 @ next 2)
                (write (heap.value +:. 1 +: k) word @ [ ff_k <-- k +:. 1 ])
            ] )
        ; ( Fi_header
          , (* format_int "%d" or "%i" only: the format is one word, '%'
               'd' (or 'i') 0 1. *)
            [ if_
                (size_of data_q ==:. 1)
                [ data_raddr <-- word_of accu.value; sm.set_next Fi_word ]
                (host_call ~nargs:(of_int ~width:w 2) ~length:2)
            ] )
        ; ( Fi_word
          , [ if_
                ((data_q ==:. 0x01006425) |: (data_q ==:. 0x01006925))
                [ fi_buf <-- mux2 (msb p_a.value) (of_int ~width:96 (Char.to_int '-')) (zero 96)
                ; fi_len <-- mux2 (msb p_a.value) (of_int ~width:4 1) (zero 4)
                ; p_a <-- mux2 (msb p_a.value) (zero w -: p_a.value) p_a.value
                ; fi_k <--. 0
                ; fi_digit <--. 0
                ; fi_started <--. 0
                ; sm.set_next Fi_digit
                ]
              @@ elif
                   (data_q ==:. 0x01007525)
                   (* %u: the int's 31 bits, unsigned (Unsigned_long_val) *)
                   [ fi_buf <--. 0
                   ; fi_len <--. 0
                   ; p_a <-- (p_a.value &: of_int ~width:w 0x7FFF_FFFF)
                   ; fi_k <--. 0
                   ; fi_digit <--. 0
                   ; fi_started <--. 0
                   ; sm.set_next Fi_digit
                   ]
              @@ elif
                   ((data_q ==:. 0x01007825) |: (data_q ==:. 0x01005825) |: (data_q ==:. 0x01006F25))
                   [ fi_buf <--. 0
                   ; fi_len <--. 0
                   ; p_a <-- (p_a.value &: of_int ~width:w 0x7FFF_FFFF)
                   ; fi_k <--. 0
                   ; fi_started <--. 0
                   ; fi_radix
                     <-- mux2
                           (data_q ==:. 0x01007825)
                           (of_int ~width:2 1)
                           (mux2 (data_q ==:. 0x01005825) (of_int ~width:2 2) (of_int ~width:2 3))
                   ; sm.set_next Fi_radix
                   ]
                   (host_call ~nargs:(of_int ~width:w 2) ~length:2)
            ] )
        ; ( Fi_radix
          , (* Hexadecimal (8 digits) or octal (11), a bit group each, from
               the top; leading zeros skipped. *)
            let octal = fi_radix.value ==:. 3 in
            let k = fi_k.value in
            let hex_digit = mux k (List.init 16 ~f:(fun n -> if n < 8 then p_a.value.:[31 - (4 * n), 28 - (4 * n)] else zero 4)) in
            let wide = uresize p_a.value 33 in
            let oct_digit =
              mux k (List.init 16 ~f:(fun n -> if n < 11 then uresize wide.:[32 - (3 * n), 30 - (3 * n)] 4 else zero 4))
            in
            let d = mux2 octal oct_digit hex_digit in
            let last = mux2 octal (k ==:. 10) (k ==:. 7) in
            let letter = mux2 (fi_radix.value ==:. 2) (of_int ~width:8 (Char.to_int 'A' - 10)) (of_int ~width:8 (Char.to_int 'a' - 10)) in
            let c = mux2 (d <:. 10) (uresize d 8 +:. Char.to_int '0') (uresize d 8 +: letter) in
            [ when_
                (fi_started.value |: (d <>:. 0) |: last)
                [ fi_buf <-- (sll fi_buf.value 8 |: uresize c 96)
                ; fi_len <-- fi_len.value +:. 1
                ; fi_started <--. 1
                ]
            ; fi_k <-- k +:. 1
            ; when_ last [ sm.set_next Fi_alloc ]
            ] )
        ; ( Fi_digit
          , (* Decimal digits by subtracting powers of ten. *)
            let power = mux fi_k.value (List.map [1000000000; 100000000; 10000000; 1000000; 100000; 10000; 1000; 100; 10; 1] ~f:(of_int ~width:w)) in
            [ if_
                (p_a.value >=: power)
                [ p_a <-- p_a.value -: power; fi_digit <-- fi_digit.value +:. 1 ]
                [ when_
                    (fi_started.value |: (fi_digit.value <>:. 0) |: (fi_k.value ==:. 9))
                    [ fi_buf <-- (sll fi_buf.value 8 |: uresize (uresize fi_digit.value 8 +:. Char.to_int '0') 96)
                    ; fi_len <-- fi_len.value +:. 1
                    ; fi_started <--. 1
                    ]
                ; fi_digit <--. 0
                ; fi_k <-- fi_k.value +:. 1
                ; when_ (fi_k.value ==:. 9) [ sm.set_next Fi_alloc ]
                ]
            ] )
        ; ( Fi_alloc
          , (* The string: [len] bytes, the first in fi_buf's byte len - 1,
               then the padding, then its count in the last byte. *)
            let len = fi_len.value in
            let words_of l = (l + 4) / 4 in
            let byte k = fi_buf.value.:[(8 * k) + 7, 8 * k] in
            let word_for l j =
              concat_lsb
                (List.init 4 ~f:(fun i ->
                   let pos = (4 * j) + i in
                   if pos < l
                   then byte (l - 1 - pos)
                   else if pos = (4 * words_of l) - 1
                   then of_int ~width:8 ((4 * words_of l) - 1 - l)
                   else zero 8))
            in
            let word j = mux len (List.init 12 ~f:(fun l -> word_for l j)) in
            let words = mux len (List.init 12 ~f:(fun l -> of_int ~width:w (words_of l))) in
            allocate
              ~words:(of_int ~width:w 4)
              (sequence
                 ~writes:
                   [ heap.value, header ~size:words ~tag:(of_int ~width:w Layout.string_tag)
                   ; heap.value +:. 1, word 0
                   ; heap.value +:. 2, word 1
                   ; heap.value +:. 3, word 2
                   ]
                 After.fetch
               @ [ accu <-- pointer (heap.value +:. 1)
                 ; heap <-- heap.value +:. 1 +: words
                 ; sp <-- sp.value +:. 1
                 ; pc <-- pc.value +:. 2
                 ]) )
        ; ( Bc_dims
          , (* One dimension, a known kind: else the host. *)
            [ p_b <-- data_q; data_raddr <-- word_of data_q -:. 1; sm.set_next Bc_length ] )
        ; ( Bc_length
          , let k = long_val accu.value in
            let shift =
              List.fold
                [ 0, 2; 1, 3; 2, 0; 3, 0; 4, 1; 5, 1; 6, 2; 7, 3; 8, 2; 9, 2; 12, 0 ]
                ~init:(of_int ~width:3 7)
                ~f:(fun acc (kind, s) -> mux2 (k ==:. kind) (of_int ~width:3 s) acc)
            in
            [ if_
                ((size_of data_q <>:. 1) |: (shift ==:. 7))
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
                [ data_raddr <-- word_of p_b.value; sm.set_next Bc_w1; p_addr <-- uresize shift w ]
            ] )
        ; ( Bc_w1
          , (* data_q: the length (tagged); [p_addr]: log2 of an element's size. *)
            let n = long_val data_q in
            let bytes = log_shift sll n (sel_bottom p_addr.value 2) in
            let words = srl (bytes +:. 3) 2 in
            [ if_
                (msb n |: (n >:. 0x7F_FFFF))
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
                (allocate
                   ~words:(words +:. 5)
                   (write heap.value (header ~size:(words +:. 4) ~tag:(of_int ~width:w Layout.custom_tag))
                    @ [ p_b <-- heap.value; p_count <-- words; p_a <-- data_q; sm.set_next Bc_w2 ]))
            ] )
        ; ( Bc_w2
          , write (p_b.value +:. 1) (of_int ~width:w Layout.custom_bigarray)
            @ [ sm.set_next Bc_w3 ] )
        ; Bc_w3, write (p_b.value +:. 2) accu.value @ [ sm.set_next Bc_w4 ]
        ; Bc_w4, write (p_b.value +:. 3) p_c.value @ [ sm.set_next Bc_w5 ]
        ; ( Bc_w5
          , write (p_b.value +:. 4) p_a.value
            @ [ if_
                  (p_count.value ==:. 0)
                  ([ accu <-- pointer (p_b.value +:. 1)
                   ; heap <-- p_b.value +:. 5
                   ; sp <-- sp.value +:. 2
                   ]
                   @ next 2)
                  [ p_addr <-- p_b.value +:. 5; p_a <--. 0; p_pop <--. 2; sm.set_next Make_fill ]
              ] )
        ; ( Otag_header
          , [ accu <-- val_long (uresize (tag_of data_q) w) ] @ next 2 )
        ; ( Dcas_read
          , [ if_
                (data_q ==: accu.value)
                (write (of_int ~width:w Layout.dls_word) p_a.value @ [ accu <-- val_int 1 ])
                [ accu <-- val_int 0 ]
            ; sp <-- sp.value +:. 1
            ]
            @ next 2 )
        ; ( Ud_dummy
          , (* caml_update_dummy: the new value's tag and fields into the
               dummy (an empty dummy is left alone). *)
            [ p_count <-- size_of data_q
            ; if_
                (size_of data_q ==:. 0)
                ([ accu <-- val_unit; sp <-- sp.value +:. 1 ] @ next 2)
                [ data_raddr <-- word_of p_a.value -:. 1; sm.set_next Ud_value ]
            ] )
        ; ( Ud_value
          , sequence
              ~copy:(`Up, word_of p_a.value, word_of accu.value, size_of data_q)
              ~writes:
                [ ( word_of accu.value -:. 1
                  , header ~size:p_count.value ~tag:(uresize (tag_of data_q) w) )
                ]
              After.fetch
            @ [ accu <-- val_unit; sp <-- sp.value +:. 1; pc <-- pc.value +:. 2 ] )
        ; ( Rnv_root
          , (* caml_register_named_value: cons (name, value) onto the list
               at [named_values_word]. *)
            [ p_c <-- data_q ]
            @ allocate
                ~words:(of_int ~width:w 6)
                (write heap.value (header ~size:(of_int ~width:w 2) ~tag:(zero w))
                 @ [ p_b <-- heap.value; sm.set_next Rnv_2 ]) )
        ; Rnv_2, write (p_b.value +:. 1) accu.value @ [ sm.set_next Rnv_3 ]
        ; Rnv_3, write (p_b.value +:. 2) p_a.value @ [ sm.set_next Rnv_4 ]
        ; ( Rnv_4
          , write (p_b.value +:. 3) (header ~size:(of_int ~width:w 2) ~tag:(zero w))
            @ [ sm.set_next Rnv_5 ] )
        ; Rnv_5, write (p_b.value +:. 4) (pointer (p_b.value +:. 1)) @ [ sm.set_next Rnv_6 ]
        ; Rnv_6, write (p_b.value +:. 5) p_c.value @ [ sm.set_next Rnv_7 ]
        ; ( Rnv_7
          , write (of_int ~width:w Layout.named_values_word) (pointer (p_b.value +:. 4))
            @ [ heap <-- p_b.value +:. 6; accu <-- val_unit; sp <-- sp.value +:. 1 ]
            @ next 2 )
        ; ( Cc_fd
          , (* The standard channels have nothing to close; files go to the
               host. *)
            let fd = long_val data_q in
            [ ch_fd <-- fd
            ; if_ (is_file_fd fd)
                [ data_raddr <-- fd_table +: sll (fd -:. Primitive.Static.first_fd) 1
                ; sm.set_next Cc_slot
                ]
              @@ elif (fd <=:. 2) ([ accu <-- val_unit ] @ next 2)
                   (host_call ~nargs:(of_int ~width:w 1) ~length:2)
            ] )
        ; ( Cc_slot
          , (* One of the image's files: free its slot. The host's own (-2)
               it closes itself. *)
            [ if_
                (msb (long_val data_q))
                (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                (write (fd_table +: sll (ch_fd.value -:. Primitive.Static.first_fd) 1) (val_int (-1))
                 @ [ accu <-- val_unit ]
                 @ next 2)
            ] )
        ; Ab_a2, [ p_b <-- data_q; data_raddr <-- sp.value +:. 2; sm.set_next Ab_o2 ]
        ; ( Ab_o2
          , [ p_b <-- word_of p_b.value +: long_val data_q
            ; data_raddr <-- sp.value +:. 3
            ; sm.set_next Ab_len
            ] )
        ; ( Ab_len
          , [ p_count <-- long_val data_q
            ; data_raddr <-- word_of accu.value -:. 1
            ; sm.set_next Ab_header
            ] )
        ; ( Ab_header
          , [ if_
                (tag_of data_q ==:. 254)
                (host_call ~nargs:(of_int ~width:w 5) ~length:2)
                (* Downwards when the copy overlaps upwards. *)
                ([ if_
                     (p_b.value >: p_a.value)
                     (sequence ~copy:(`Down, p_a.value, p_b.value, p_count.value) After.fetch)
                     (sequence ~copy:(`Up, p_a.value, p_b.value, p_count.value) After.fetch)
                 ]
                 @ [ accu <-- val_unit; sp <-- sp.value +:. 4; pc <-- pc.value +:. 2 ])
            ] )
        ; ( Ge_table
          , (* The table [name 0; value 0; ...]: its header for the count. *)
            [ p_b <-- word_of data_q
            ; ge_table0 <-- word_of data_q
            ; data_raddr <-- word_of data_q -:. 1
            ; sm.set_next Ge_header
            ] )
        ; ( Ge_header
          , [ p_count <-- srl (size_of data_q) 1
            ; data_raddr <-- word_of accu.value -:. 1
            ; sm.set_next Ge_name_header
            ] )
        ; Ge_name_header, [ p_c <-- size_of data_q; sm.set_next Ge_entry ]
        ; ( Ge_entry
          , [ if_
                (p_count.value ==:. 0)
                [ sm.set_next Ge_not_found ]
                [ data_raddr <-- p_b.value; sm.set_next Ge_entry_name ]
            ] )
        ; ( Ge_entry_name
          , [ p_addr <-- word_of data_q; data_raddr <-- word_of data_q -:. 1; sm.set_next Ge_entry_header ] )
        ; ( Ge_entry_header
          , (* Strings of the same size in words, with equal words, are
               equal: the last byte counts the padding. *)
            [ if_
                (size_of data_q ==: p_c.value)
                [ ge_k <--. 0; sm.set_next Ge_word_arg ]
                [ p_b <-- p_b.value +:. 2; p_count <-- p_count.value -:. 1; sm.set_next Ge_entry ]
            ] )
        ; ( Ge_word_arg
          , [ if_
                (ge_k.value ==: p_c.value)
                [ data_raddr <-- p_b.value +:. 1; sm.set_next Ge_found ]
                [ data_raddr <-- word_of accu.value +: ge_k.value; sm.set_next Ge_word_entry ]
            ] )
        ; ( Ge_word_entry
          , [ ge_word <-- data_q; data_raddr <-- p_addr.value +: ge_k.value; sm.set_next Ge_compare ] )
        ; ( Ge_compare
          , [ if_
                (data_q ==: ge_word.value)
                [ ge_k <-- ge_k.value +:. 1; sm.set_next Ge_word_arg ]
                [ p_b <-- p_b.value +:. 2; p_count <-- p_count.value -:. 1; sm.set_next Ge_entry ]
            ] )
        ; ( Ge_found
          , (* data_q: the entry's value. *)
            let index = srl (p_b.value -: ge_table0.value) 1 in
            let kind k = ge_kind.value ==:. k in
            [ if_ (kind ge_getenv_opt)
                (allocate
                   ~words:(of_int ~width:w 2)
                   (write heap.value (header ~size:(of_int ~width:w 1) ~tag:(zero w))
                    @ [ p_addr <-- data_q; sm.set_next Ge_some ]))
              @@ elif
                   (kind ge_file_exists |: kind ge_directory_exists)
                   ([ accu <-- val_int 1 ] @ next 2)
              @@ elif
                   (kind ge_sys_open)
                   (* The lowest free slot of the open files. *)
                   [ p_a <-- index; p_count <--. 0; sm.set_next Op_slot ]
                   (* getenv, read_directory: the value. *)
                   ([ accu <-- data_q ] @ next 2)
            ] )
        ; ( Fr_index
          , (* A slot the host opened (-2), or a closed one: the host's. *)
            [ if_
                (msb (long_val data_q))
                (host_call ~nargs:ch_nargs.value ~length:2)
                [ p_a <-- long_val data_q
                ; data_raddr <-- fd_table +: sll (ch_fd.value -:. Primitive.Static.first_fd) 1 +:. 1
                ; sm.set_next Fr_pos
                ]
            ] )
        ; ( Fr_pos
          , [ fr_pos <-- long_val data_q
            ; data_raddr <--. Layout.static_base l + Primitive.Static.files_slot
            ; sm.set_next Fr_files
            ] )
        ; ( Fr_files
          , [ data_raddr <-- word_of data_q +: sll p_a.value 1 +:. 1; sm.set_next Fr_data ] )
        ; ( Fr_data
          , [ p_b <-- data_q; data_raddr <-- word_of data_q -:. 1; sm.set_next Fr_header ] )
        ; ( Fr_header
          , [ ge_k <-- size_of data_q
            ; data_raddr <-- word_of p_b.value +: size_of data_q -:. 1
            ; sm.set_next Fr_last
            ] )
        ; ( Fr_last
          , (* data_q: the contents' last word, whose last byte counts the
               padding. *)
            let length = sll ge_k.value 2 -:. 1 -: uresize (sel_top data_q 8) w in
            let avail = length -: fr_pos.value in
            let pos_word = fd_table +: sll (ch_fd.value -:. Primitive.Static.first_fd) 1 +:. 1 in
            [ if_
                (ch_kind.value ==:. 5)
                [ if_
                    (avail <+. 20)
                    (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                    [ bs_addr <-- p_b.value +: fr_pos.value; sm.set_next Iv_start ]
                ]
              @@ elif
                (ch_kind.value ==:. 3)
                [ if_
                    (avail ==:. 0 |: msb avail)
                    (* End_of_file: predefined exception slot 4. *)
                    (load_late (word_of globals.value +:. 4) @ [ raise_after_load <--. 1 ])
                    (write pos_word (val_long (fr_pos.value +:. 1))
                     @ [ data_raddr <-- word_of (p_b.value +: fr_pos.value); sm.set_next Fr_char ])
                ]
                (let n = mux2 (avail <+ p_count.value) avail p_count.value in
                 write pos_word (val_long (fr_pos.value +: n))
                 @ [ bl_src <-- p_b.value +: fr_pos.value
                   ; bl_dst <-- p_addr.value
                   ; bl_len <-- n
                   ; bl_n <-- n
                   ; bl_down <--. 0
                   ; bl_words <--. 0
                   ; bl_input <--. 1
                   ; sm.set_next Blit_loop
                   ])
            ] )
        ; ( Fr_char
          , [ accu
              <-- val_long
                    (uresize (mux (sel_bottom (p_b.value +: fr_pos.value) 2) (split_lsb ~part_width:8 data_q)) w)
            ]
            @ next 2 )
        ; (* ---- input_value from one of the image's files (Fr_last) ---- *)
          ( Iv_start
          , (* The header: magic, data length, objects, words (32-bit),
               words (64-bit, ignored). *)
            iv_read ~n:4 ~after:iv_after_magic )
        ; ( Iv_bytes
          , (* A big-endian number, a byte at a time, into [iv_acc]. *)
            iv_with_byte ~ret:iv_ret_bytes (fun b ->
              [ iv_acc <-- (sel_bottom iv_acc.value 56 @: b)
              ; iv_n <-- iv_n.value -:. 1
              ; when_ (iv_n.value ==:. 1) [ switch iv_after.value iv_afters ]
              ]) )
        ; ( Bs_fill
          , [ bs_word <-- data_q
            ; bs_word_addr <-- word_of bs_addr.value
            ; bs_valid <--. 1
            ; switch
                bs_ret.value
                (List.mapi bs_returns ~f:(fun k st -> of_int ~width:4 k, [ sm.set_next st ]))
            ] )
        ; ( Iv_magic
          , [ if_
                (sel_bottom iv_acc.value 32 ==:. 0x8495A6BE)
                (iv_read ~n:4 ~after:iv_after_len)
                (host_call ~nargs:(of_int ~width:w 1) ~length:2)
            ] )
        ; Iv_len, [ iv_len <-- sel_bottom iv_acc.value 32 ] @ iv_read ~n:4 ~after:iv_after_nobj
        ; Iv_nobj, [ iv_nobj <-- sel_bottom iv_acc.value 32 ] @ iv_read ~n:4 ~after:iv_after_words
        ; Iv_words, [ iv_words <-- sel_bottom iv_acc.value 32 ] @ iv_read ~n:4 ~after:iv_after_reserve
        ; ( Iv_reserve
          , (* Room for the value, the objects' table and the stack of
               fields to fill (a pair per block at most): collect first if
               need be (and start again: nothing has moved yet). *)
            let need = iv_words.value +: iv_nobj.value +: sll iv_nobj.value 1 +:. 8 in
            allocate
              ~words:need
              [ iv_heap0 <-- heap.value
              ; iv_result <-- heap.value +: iv_words.value +:. 2
              ; iv_table <-- heap.value +: iv_words.value +:. 4
              ; iv_stack <-- heap.value +: iv_words.value +:. 4 +: iv_nobj.value
              ; iv_ssp <-- heap.value +: iv_words.value +:. 4 +: iv_nobj.value
              ; iv_dest <-- heap.value +: iv_words.value +:. 2
              ; iv_cnt <--. 1
              ; iv_count <--. 0
              ; iv_push <--. 0
              ; sm.set_next Iv_code
              ] )
        ; ( Iv_code
          , iv_with_byte ~ret:iv_ret_code (fun b ->
              let small_tag = uresize b.:[3, 0] 8
              and small_size = uresize b.:[6, 4] w in
              [ iv_code <-- b
              ; iv_acc <--. 0
              ; if_ (msb b) [ iv_tag <-- small_tag; iv_size <-- small_size; sm.set_next Iv_block ]
                @@ elif b.:(6) [ iv_v <-- val_long (uresize b.:[5, 0] w); sm.set_next Iv_store ]
                @@ elif b.:(5) [ iv_strlen <-- uresize b.:[4, 0] w; sm.set_next Iv_string ]
                @@ elif (b ==:. 0x00) (iv_read ~n:1 ~after:iv_after_int)
                @@ elif (b ==:. 0x01) (iv_read ~n:2 ~after:iv_after_int)
                @@ elif (b ==:. 0x02) (iv_read ~n:4 ~after:iv_after_int)
                @@ elif (b ==:. 0x04) (iv_read ~n:1 ~after:iv_after_shared)
                @@ elif (b ==:. 0x05) (iv_read ~n:2 ~after:iv_after_shared)
                @@ elif (b ==:. 0x06) (iv_read ~n:4 ~after:iv_after_shared)
                @@ elif (b ==:. 0x08) (iv_read ~n:4 ~after:iv_after_block32)
                @@ elif (b ==:. 0x09) (iv_read ~n:1 ~after:iv_after_strlen)
                @@ elif (b ==:. 0x0A) (iv_read ~n:4 ~after:iv_after_strlen)
                @@ elif
                     ((b ==:. 0x0B) |: (b ==:. 0x0C))
                     ([ iv_little <-- (b ==:. 0x0C) ] @ iv_read ~n:8 ~after:iv_after_double)
                @@ elif
                     ((b ==:. 0x0D) |: (b ==:. 0x0E))
                     ([ iv_little <-- (b ==:. 0x0E) ] @ iv_read ~n:1 ~after:iv_after_darray)
                @@ elif
                     ((b ==:. 0x0F) |: (b ==:. 0x07))
                     ([ iv_little <-- (b ==:. 0x07) ] @ iv_read ~n:4 ~after:iv_after_darray)
                @@ elif
                     ((b ==:. 0x12) |: (b ==:. 0x19) |: (b ==:. 0x18))
                     [ iv_with_len <-- (b ==:. 0x18)
                     ; iv_name <--. 0
                     ; iv_name_len <--. 0
                     ; sm.set_next Iv_name
                     ]
                     iv_give_up
              ]) )
        ; ( Iv_int
          , (* 8, 16 or 32 bits, signed: into 31 bits, or the host. *)
            let x =
              mux2
                (iv_code.value ==:. 0x00)
                (sresize (sel_bottom iv_acc.value 8) w)
                (mux2
                   (iv_code.value ==:. 0x01)
                   (sresize (sel_bottom iv_acc.value 16) w)
                   (sel_bottom iv_acc.value 32))
            in
            [ if_
                (x.:(31) ^: x.:(30))
                iv_give_up
                [ iv_v <-- val_long x; sm.set_next Iv_store ]
            ] )
        ; ( Iv_shared
          , [ data_raddr <-- iv_table.value +: iv_count.value -: sel_bottom iv_acc.value 32
            ; sm.set_next Iv_shared_got
            ] )
        ; Iv_shared_got, [ iv_v <-- data_q; sm.set_next Iv_store ]
        ; ( Iv_block32
          , [ iv_tag <-- sel_bottom iv_acc.value 8
            ; iv_size <-- uresize (iv_acc.value.:[31, 10]) w
            ; sm.set_next Iv_block
            ] )
        ; ( Iv_block
          , [ if_
                (iv_size.value ==:. 0)
                [ iv_v <-- (of_int ~width:w Layout.(atom 0) +: sll (uresize iv_tag.value w) 2)
                ; sm.set_next Iv_store
                ]
              @@ elif
                   (iv_tag.value ==:. 248)
                   (* Objects want fresh ids: the host. *)
                   iv_give_up
                   (write heap.value (header ~size:iv_size.value ~tag:(uresize iv_tag.value w))
                    @ [ iv_v <-- pointer (heap.value +:. 1)
                      ; iv_new_dest <-- heap.value +:. 1
                      ; iv_new_cnt <-- iv_size.value
                      ; heap <-- heap.value +:. 1 +: iv_size.value
                      ; sm.set_next Iv_block2
                      ])
            ] )
        ; ( Iv_block2
          , iv_remember @ [ iv_push <--. 1; sm.set_next Iv_store ] )
        ; ( Iv_store
          , (* The value into the current field; then the new block's
               fields, if it has some, the current ones kept on the stack if
               any are left; or the next field, or back to the last ones. *)
            write iv_dest.value iv_v.value
            @ [ iv_dest <-- iv_dest.value +:. 1
              ; iv_cnt <-- iv_cnt.value -:. 1
              ; if_
                  iv_push.value
                  [ iv_push <--. 0
                  ; if_
                      (iv_cnt.value ==:. 1)
                      [ iv_dest <-- iv_new_dest.value; iv_cnt <-- iv_new_cnt.value; sm.set_next Iv_code ]
                      [ sm.set_next Iv_spill ]
                  ]
                  [ if_ (iv_cnt.value ==:. 1) [ sm.set_next Iv_pop ] [ sm.set_next Iv_code ] ]
              ] )
        ; (* One write a cycle: the data port takes one. *)
          Iv_spill, write iv_ssp.value iv_dest.value @ [ sm.set_next Iv_spill2 ]
        ; ( Iv_spill2
          , write (iv_ssp.value +:. 1) iv_cnt.value
            @ [ iv_ssp <-- iv_ssp.value +:. 2
              ; iv_dest <-- iv_new_dest.value
              ; iv_cnt <-- iv_new_cnt.value
              ; sm.set_next Iv_code
              ] )
        ; ( Iv_pop
          , [ if_
                (iv_ssp.value ==: iv_stack.value)
                [ data_raddr <-- iv_result.value; sm.set_next Iv_done ]
                [ data_raddr <-- iv_ssp.value -:. 2; sm.set_next Iv_pop1 ]
            ] )
        ; Iv_pop1, [ iv_dest <-- data_q; data_raddr <-- iv_ssp.value -:. 1; sm.set_next Iv_pop2 ]
        ; Iv_pop2, [ iv_cnt <-- data_q; iv_ssp <-- iv_ssp.value -:. 2; sm.set_next Iv_code ]
        ; Iv_strlen, [ iv_strlen <-- sel_bottom iv_acc.value 32; sm.set_next Iv_string ]
        ; ( Iv_string
          , let words = srl iv_strlen.value 2 +:. 1 in
            write heap.value (header ~size:words ~tag:(of_int ~width:w Layout.string_tag))
            @ [ iv_v <-- pointer (heap.value +:. 1)
              ; iv_strw <-- heap.value +:. 1
              ; iv_strwords <-- words
              ; heap <-- heap.value +:. 1 +: words
              ; sm.set_next Iv_string2
              ] )
        ; ( Iv_string2
          , iv_remember @ [ iv_strk <--. 0; iv_word <--. 0; sm.set_next Iv_strbyte ] )
        ; ( Iv_strbyte
          , (* Byte k of the block: the string's, then zeros, then the last
               byte counting them. *)
            let k = iv_strk.value in
            let total = sll iv_strwords.value 2 in
            let put byte =
              let word = iv_word.value |: log_shift sll (uresize byte w) (sll (uresize (sel_bottom k 2) 5) 3) in
              [ iv_strk <-- k +:. 1
              ; if_
                  (sel_bottom k 2 ==:. 3)
                  (write (iv_strw.value +: srl k 2) word @ [ iv_word <--. 0 ])
                  [ iv_word <-- word ]
              ]
            in
            [ if_ (k ==: total) [ sm.set_next Iv_store ]
              @@ elif (k <: iv_strlen.value) (iv_with_byte ~ret:iv_ret_strbyte put)
              @@ elif (k ==: total -:. 1) (put (sel_bottom (total -:. 1 -: iv_strlen.value) 8))
                   (put (zero 8))
            ] )
        ; ( Iv_double
          , write heap.value (header ~size:(of_int ~width:w 2) ~tag:(of_int ~width:w Layout.double_tag))
            @ [ iv_v <-- pointer (heap.value +:. 1)
              ; iv_dw <-- heap.value +:. 1
              ; heap <-- heap.value +:. 3
              ; iv_dn <--. 1
              ; sm.set_next Iv_double2
              ] )
        ; Iv_double2, iv_remember @ [ sm.set_next Iv_darray_elem ]
        ; ( Iv_darray_n
          , let n = sel_bottom iv_acc.value 32 in
            [ if_
                (n ==:. 0)
                [ iv_v <-- of_int ~width:w (Layout.atom 0); sm.set_next Iv_store ]
                (write heap.value (header ~size:(sll n 1) ~tag:(of_int ~width:w 254))
                 @ [ iv_v <-- pointer (heap.value +:. 1)
                   ; iv_dw <-- heap.value +:. 1
                   ; iv_dn <-- n
                   ; heap <-- heap.value +:. 1 +: sll n 1
                   ; sm.set_next Iv_darray2
                   ])
            ] )
        ; Iv_darray2, iv_remember @ iv_read ~n:8 ~after:iv_after_delem
        ; ( Iv_darray_elem
          , (* A double's 8 bytes (big-endian in [iv_acc], or little and so
               reversed): low word, then high. *)
            let x = mux2 iv_little.value (concat_lsb (List.rev (split_lsb ~part_width:8 iv_acc.value))) iv_acc.value in
            write iv_dw.value (sel_bottom x 32)
            @ [ iv_acc <-- x; sm.set_next Iv_darray_hi ] )
        ; ( Iv_darray_hi
          , write (iv_dw.value +:. 1) (sel_top iv_acc.value 32)
            @ [ iv_dw <-- iv_dw.value +:. 2
              ; iv_dn <-- iv_dn.value -:. 1
              ; if_ (iv_dn.value ==:. 1) [ sm.set_next Iv_store ] (iv_read ~n:8 ~after:iv_after_delem)
              ] )
        ; ( Iv_name
          , (* A custom block's identifier, up to its 0. *)
            iv_with_byte ~ret:iv_ret_name (fun b ->
              [ if_
                  (b ==:. 0)
                  [ if_ iv_with_len.value (iv_read ~n:12 ~after:iv_after_custom) [ sm.set_next Iv_custom ] ]
                  [ iv_name <-- (sel_bottom iv_name.value 8 @: b)
                  ; iv_name_len <-- iv_name_len.value +:. 1
                  ]
              ]) )
        ; ( Iv_custom
          , let named s = (iv_name_len.value ==:. 2) &: (iv_name.value ==:. (Char.to_int s.[0] lsl 8) lor Char.to_int s.[1]) in
            [ if_ (named "_j") ([ iv_size <--. 2 ] @ iv_read ~n:8 ~after:iv_after_c1)
              @@ elif (named "_i") ([ iv_size <--. 1 ] @ iv_read ~n:4 ~after:iv_after_c1)
              @@ elif (named "_n") ([ iv_size <--. 1 ] @ iv_read ~n:1 ~after:iv_after_cn)
                   iv_give_up
            ] )
        ; ( Iv_cn
          , (* A nativeint: 1 then 4 bytes (32-bit), else too large. *)
            [ if_ (sel_bottom iv_acc.value 8 ==:. 1) (iv_read ~n:4 ~after:iv_after_c1) iv_give_up ] )
        ; ( Iv_c1
          , write heap.value (header ~size:(iv_size.value +:. 1) ~tag:(of_int ~width:w Layout.custom_tag))
            @ [ iv_v <-- pointer (heap.value +:. 1)
              ; iv_dw <-- heap.value +:. 1
              ; heap <-- heap.value +:. 2 +: iv_size.value
              ; sm.set_next Iv_c2
              ] )
        ; ( Iv_c2
          , write
              iv_dw.value
              (mux2
                 (iv_size.value ==:. 2)
                 (of_int ~width:w Layout.custom_int64)
                 (mux2
                    (iv_name.value ==:. (Char.to_int '_' lsl 8) lor Char.to_int 'n')
                    (of_int ~width:w Layout.custom_nativeint)
                    (of_int ~width:w Layout.custom_int32)))
            @ [ sm.set_next Iv_c3 ] )
        ; Iv_c3, write (iv_dw.value +:. 1) (sel_bottom iv_acc.value 32) @ [ sm.set_next Iv_c4 ]
        ; ( Iv_c4
          , [ when_ (iv_size.value ==:. 2) (write (iv_dw.value +:. 2) (sel_top iv_acc.value 32))
            ; sm.set_next Iv_c5
            ] )
        ; Iv_c5, iv_remember @ [ sm.set_next Iv_store ]
        ; ( Iv_done
          , (* The value, and the file's position after the object. *)
            [ accu <-- data_q
            ; data_raddr <-- iv_result.value
            ; sm.set_next Iv_done2
            ] )
        ; ( Iv_done2
          , write
              (fd_table +: sll (ch_fd.value -:. Primitive.Static.first_fd) 1 +:. 1)
              (val_long (fr_pos.value +:. 20 +: iv_len.value))
            @ [ accu <-- data_q ]
            @ next 2 )
        ; (* Floats: the arguments' bits (a double's low word first), then
             the FPU, a new sign or a comparison. *)
          Fl_a0, [ fa <-- (fa.value.:[63, 32] @: data_q); data_raddr <-- word_of accu.value +:. 1; sm.set_next Fl_a1 ]
        ; ( Fl_a1
          , [ fa <-- (data_q @: fa.value.:[31, 0])
            ; if_
                (fl_binary fl_kind.value)
                [ data_raddr <-- word_of fl_b.value; sm.set_next Fl_b0 ]
                [ sm.set_next Fl_op ]
            ] )
        ; Fl_b0, [ fb <-- (fb.value.:[63, 32] @: data_q); data_raddr <-- word_of fl_b.value +:. 1; sm.set_next Fl_b1 ]
        ; Fl_b1, [ fb <-- (data_q @: fb.value.:[31, 0]); sm.set_next Fl_op ]
        ; ( Fl_op
          , let k = fl_kind.value in
            let a = fa.value
            and b = fb.value in
            let nan x = (x.:[62, 52] ==:. 2047) &: (x.:[51, 0] <>:. 0) in
            let unordered = nan a |: nan b in
            (* Keys ordered as the values are (not NaNs; +0 = -0). *)
            let key x = mux2 (msb x) ~:x (x |: of_int64 ~width:64 Int64.min_value) in
            let zeros = (a.:[62, 0] ==:. 0) &: (b.:[62, 0] ==:. 0) in
            let eq = ~:unordered &: (zeros |: (a ==: b)) in
            let lt = ~:unordered &: ~:zeros &: (key a <: key b) in
            let gt = ~:unordered &: ~:zeros &: (key a >: key b) in
            let answer v = [ accu <-- v; sp <-- sp.value +:. 1 ] @ next 2 in
            (* caml_power_float: y an integer, |y| <= 64 (else the host);
               x ** 0 is 1 whatever x is. *)
            let ey = b.:[62, 52] in
            let my = vdd @: b.:[51, 0] in
            let shift = sel_bottom (of_int ~width:11 1075 -: ey) 6 in
            let whole = log_shift srl my shift in
            let integral = (ey >=:. 1023) &: (ey <=:. 1029) &: (log_shift sll whole shift ==: my) in
            let n = sel_bottom whole 8 in
            let y_zero = b.:[62, 0] ==:. 0 in
            [ if_ ((k <=:. 5) |: (k ==:. 16)) [ fpu_start <-- vdd; sm.set_next Fl_wait ]
              @@ elif
                   (k ==:. 17)
                   [ if_
                       y_zero
                       [ fl_r <-- of_int64 ~width:64 (Int64.bits_of_float 1.); sm.set_next Fl_alloc ]
                     @@ elif
                          integral
                          [ powi_n <-- mux2 (msb b) (zero 8 -: n) n
                          ; sm.set_next Fl_power
                          ]
                          (host_call ~nargs:(of_int ~width:w 2) ~length:2)
                   ]
              @@ elif (k ==:. 6) [ fl_r <-- (a ^: of_int64 ~width:64 Int64.min_value); sm.set_next Fl_alloc ]
              @@ elif (k ==:. 7) [ fl_r <-- (gnd @: a.:[62, 0]); sm.set_next Fl_alloc ]
              @@ elif (k ==:. 8) (answer (val_bool eq))
              @@ elif (k ==:. 9) (answer (val_bool ~:eq))
              @@ elif (k ==:. 10) (answer (val_bool lt))
              @@ elif (k ==:. 11) (answer (val_bool (lt |: eq)))
              @@ elif (k ==:. 12) (answer (val_bool gt))
              @@ elif (k ==:. 13) (answer (val_bool (gt |: eq)))
              @@ elif
                   (k ==:. 15)
                   (* classify_float: FP_normal, FP_subnormal, FP_zero,
                      FP_infinite, FP_nan; one argument. *)
                   (let ex = a.:[62, 52]
                    and frac = a.:[51, 0] in
                    [ accu
                      <-- mux2
                            (ex ==:. 2047)
                            (mux2 (frac ==:. 0) (val_int 3) (val_int 4))
                            (mux2
                               (ex ==:. 0)
                               (mux2 (frac ==:. 0) (val_int 2) (val_int 1))
                               (val_int 0))
                    ]
                    @ next 2)
                   (* caml_float_compare: a total order, NaNs equal and
                      below everything. *)
                   (answer
                      (mux2
                         unordered
                         (mux2 (nan a &: nan b) (val_int 0) (mux2 (nan a) (val_int (-1)) (val_int 1)))
                         (mux2 lt (val_int (-1)) (mux2 gt (val_int 1) (val_int 0)))))
            ] )
        ; Fl_power, [ powi_start <-- vdd; sm.set_next Fl_power_wait ]
        ; (* The firmware: registering its table; calling an entry. *)
          Fwr_slot, [ fw_addr <-- data_q; sm.set_next Fw_closure ]
        ; Fw_slot, [ fw_addr <-- data_q; sm.set_next Fw_slot2 ]
        ; Fw_slot2, [ data_raddr <-- word_of globals.value +: fw_addr.value; sm.set_next Fw_table ]
        ; Fw_table, [ fw_addr <-- data_q; sm.set_next Fw_table2 ]
        ; ( Fw_table2
          , [ data_raddr <-- word_of fw_addr.value +: uresize fw_k.value w; sm.set_next Fw_closure ] )
        ; ( Fw_closure
          , [ if_
                (fw_n.value ==:. 0)
                (* Registering: [fw_addr] the slot. The end of the firmware's
                   initialisation: object ids start again for the program,
                   as they would without the firmware (the firmware's own
                   objects never meet the program's). *)
                (write (word_of globals.value +: fw_addr.value) accu.value
                 @ [ accu <-- val_unit; oo_id <--. 0 ]
                 @ next 2)
                [ switch
                    fw_n.value
                    (List.init 5 ~f:(fun k ->
                       of_int ~width:3 (k + 1), apply ~length:2 ~closure:data_q (k + 1)))
                ]
            ] )
        ; (* Sys.time: the cycles as a double, divided by the clock's rate. *)
          Tm_convert, [ fpu_start <-- vdd; sm.set_next Tm_wait1 ]
        ; ( Tm_wait1
          , [ when_
                fpu.done_
                [ fa <-- fpu.result
                ; fb <-- of_int64 ~width:64 (Int64.bits_of_float (Float.of_int clock_hz))
                ; fpu_op <--. Fpu.Op.div
                ; sm.set_next Tm_divide
                ]
            ] )
        ; Tm_divide, [ fpu_start <-- vdd; sm.set_next Tm_wait2 ]
        ; ( Tm_wait2
          , [ when_ fpu.done_ [ fl_r <-- fpu.result; fl_kind <--. 4; sm.set_next Fl_alloc ] ] )
        ; ( Fl_power_wait
          , [ when_
                powi.done_
                [ if_
                    powi.ok
                    [ fl_r <-- powi.result; sm.set_next Fl_alloc ]
                    (host_call ~nargs:(of_int ~width:w 2) ~length:2)
                ]
            ] )
        ; ( Fl_wait
          , [ when_
                fpu.done_
                [ if_
                    (fl_kind.value ==:. 5)
                    ([ accu <-- val_long (sel_bottom fpu.result 32) ] @ next 2)
                    [ fl_r <-- fpu.result; sm.set_next Fl_alloc ]
                ]
            ] )
        ; ( Fl_alloc
          , allocate
              ~words:(of_int ~width:w 3)
              (sequence
                 ~writes:
                   [ heap.value, header ~size:(of_int ~width:w 2) ~tag:(of_int ~width:w Layout.double_tag)
                   ; heap.value +:. 1, fl_r.value.:[31, 0]
                   ; heap.value +:. 2, fl_r.value.:[63, 32]
                   ]
                 After.fetch
               @ [ accu <-- pointer (heap.value +:. 1)
                 ; heap <-- heap.value +:. 3
                 ; sp <-- sp.value +: uresize (fl_binary fl_kind.value) w
                 ; pc <-- pc.value +:. 2
                 ]) )
        ; (* caml_reify_bytecode: copy the code after the top of the code,
             renumbering its C_CALLs' operands through the static area's
             table, then RETURN 1, as the host does; then the (bytecode,
             closure) pair. Anything unexpected (an unknown opcode, a
             primitive beyond the table, a view): the host, before the
             code's top or the heap have moved. *)
          ( Rf_f0
          , [ if_
                (data_q ==:. Layout.custom_bigarray)
                [ data_raddr <-- word_of accu.value +:. 1; sm.set_next Rf_f1 ]
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
            ] )
        ; ( Rf_f1
          , [ if_
                (ba_element_shift (long_val data_q) ==:. 0)
                [ data_raddr <-- word_of accu.value +:. 3; sm.set_next Rf_f3 ]
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
            ] )
        ; ( Rf_f3
          , let bytes = long_val data_q in
            [ if_
                (sel_bottom bytes 2 <>:. 0)
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
                [ rf_n <-- srl bytes 2
                ; rf_src <-- word_of accu.value +:. 4
                ; data_raddr <-- static_word Primitive.Static.code_top
                ; sm.set_next Rf_top
                ]
            ] )
        ; ( Rf_top
          , [ rf_base <-- long_val data_q
            ; data_raddr <-- static_word Primitive.Static.primitive_count
            ; sm.set_next Rf_count
            ] )
        ; ( Rf_count
          , let base = rf_base.value in
            [ rf_count <-- data_q
            ; if_
                (base +: rf_n.value +:. 2 >:. l.code_words)
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
                (allocate
                   ~words:(of_int ~width:w 9)
                   [ rf_k <--. 0
                   ; rf_next <--. 0
                   ; rf_prim <-- ones w
                   ; rf_special <--. 0
                   ; sm.set_next Rf_read
                   ])
            ] )
        ; ( Rf_read
          , [ if_
                (rf_k.value ==: rf_n.value)
                [ sm.set_next Rf_ret1 ]
                [ data_raddr <-- rf_src.value +: rf_k.value; sm.set_next Rf_word ]
            ] )
        ; ( Rf_word
          , let word = data_q in
            let k = rf_k.value in
            let copy = write_code (rf_base.value +: k) word @ [ rf_k <-- k +:. 1; sm.set_next Rf_read ] in
            let opc = sel_bottom word 8 in
            let length = rf_length opc in
            [ if_
                (k ==: rf_next.value)
                [ if_
                    ((sel_top word (w - 8) <>:. 0) |: (length ==:. 0))
                    (host_call ~nargs:(of_int ~width:w 3) ~length:2)
                    (copy
                     @ [ rf_next <-- k +: uresize length w
                       ; rf_prim
                         <-- mux2
                               (rf_is opc rf_primitive1)
                               (k +:. 1)
                               (mux2 (rf_is opc rf_primitive2) (k +:. 2) (ones w))
                       ; rf_special
                         <-- mux2
                               (opc ==: op Opcode.SWITCH)
                               (of_int ~width:2 1)
                               (mux2 (opc ==: op Opcode.CLOSUREREC) (of_int ~width:2 2) (zero 2))
                       ])
                ]
              @@ elif
                   (k ==: rf_prim.value)
                   [ if_
                       (word >=: rf_count.value)
                       (host_call ~nargs:(of_int ~width:w 3) ~length:2)
                       [ data_raddr <-- static_word Primitive.Static.primitive_ids +: word
                       ; sm.set_next Rf_prim
                       ]
                   ]
                   (copy
                    @ [ when_
                          (rf_special.value <>:. 0)
                          [ rf_next
                            <-- rf_next.value
                                +: mux2
                                     (rf_special.value ==:. 1)
                                     (uresize (sel_bottom word 16) w +: srl word 16)
                                     word
                          ; rf_special <--. 0
                          ]
                      ])
            ] )
        ; ( Rf_prim
          , write_code (rf_base.value +: rf_k.value) data_q
            @ [ rf_k <-- rf_k.value +:. 1; sm.set_next Rf_read ] )
        ; ( Rf_ret1
          , write_code (rf_base.value +: rf_n.value) (of_int ~width:w (Opcode.to_int RETURN))
            @ [ sm.set_next Rf_ret2 ] )
        ; ( Rf_ret2
          , write_code (rf_base.value +: rf_n.value +:. 1) (one w)
            @ write
                (static_word Primitive.Static.code_top)
                (val_long (rf_base.value +: rf_n.value +:. 2))
            @ [ sm.set_next Rf_b1 ] )
        ; (* The closure, the bytecode (an abstract block: where and how
             long) and the pair. *)
          ( Rf_b1
          , write heap.value (header ~size:(of_int ~width:w 2) ~tag:(of_int ~width:w Layout.closure_tag))
            @ [ sm.set_next Rf_b2 ] )
        ; ( Rf_b2
          , write (heap.value +:. 1) (of_int ~width:w Layout.code_pointer_base |: sll rf_base.value 2)
            @ [ sm.set_next Rf_b3 ] )
        ; ( Rf_b3
          , write (heap.value +:. 2) (of_int ~width:w (Layout.closinfo ~arity:0 ~delta:2))
            @ [ sm.set_next Rf_b4 ] )
        ; ( Rf_b4
          , write (heap.value +:. 3) (header ~size:(of_int ~width:w 2) ~tag:(of_int ~width:w 251))
            @ [ sm.set_next Rf_b5 ] )
        ; Rf_b5, write (heap.value +:. 4) (val_long rf_base.value) @ [ sm.set_next Rf_b6 ]
        ; ( Rf_b6
          , write (heap.value +:. 5) (val_long (rf_n.value +:. 2))
            @ sequence
                ~writes:
                  [ heap.value +:. 6, header ~size:(of_int ~width:w 2) ~tag:(zero w)
                  ; heap.value +:. 7, pointer (heap.value +:. 4)
                  ; heap.value +:. 8, pointer (heap.value +:. 1)
                  ]
                After.fetch
            @ [ accu <-- pointer (heap.value +:. 7)
              ; heap <-- heap.value +:. 9
              ; sp <-- sp.value +:. 2
              ; pc <-- pc.value +:. 2
              ] )
        ; (* caml_ba_sub (ba, ofs, len), C layout: a view of [len]
             elements from [ofs], onto [ba]'s parent if it's a view itself. *)
          Bs_len, [ p_count <-- long_val data_q; data_raddr <-- word_of accu.value; sm.set_next Bs_f0 ]
        ; ( Bs_f0
          , [ ba_view <-- (data_q ==:. Layout.custom_bigarray_view)
            ; data_raddr <-- word_of accu.value +:. 1
            ; sm.set_next Bs_f1
            ] )
        ; Bs_f1, [ p_b <-- data_q; data_raddr <-- word_of accu.value +:. 2; sm.set_next Bs_f2 ]
        ; Bs_f2, [ p_c <-- data_q; data_raddr <-- word_of accu.value +:. 3; sm.set_next Bs_f3 ]
        ; ( Bs_f3
          , let length = long_val data_q in
            let shift = ba_element_shift (long_val p_b.value) in
            [ ba_shift <-- uresize shift w
            ; if_
                ((p_c.value <>: val_int 0)
                 |: (shift ==:. 7)
                 |: msb p_a.value
                 |: msb p_count.value
                 |: (p_a.value +: p_count.value >: length))
                (* Fortran layout, bad bounds: the host. *)
                ([ p_c <--. 0 ] @ host_call ~nargs:(of_int ~width:w 3) ~length:2)
                [ p_c <--. 0
                ; if_
                    ba_view.value
                    [ data_raddr <-- word_of accu.value +:. 4; sm.set_next Bs_f4 ]
                    [ ba_parent <-- accu.value; ba_ofs <--. 0; sm.set_next Bs_w1 ]
                ]
            ] )
        ; Bs_f4, [ ba_parent <-- data_q; data_raddr <-- word_of accu.value +:. 5; sm.set_next Bs_f5 ]
        ; Bs_f5, [ ba_ofs <-- long_val data_q; sm.set_next Bs_w1 ]
        ; ( Bs_w1
          , allocate
              ~words:(of_int ~width:w 7)
              (write heap.value (header ~size:(of_int ~width:w 6) ~tag:(zero w))
               @ [ p_c <-- heap.value; heap <-- heap.value +:. 7; sm.set_next Bs_w2 ]) )
        ; ( Bs_w2
          , write (p_c.value +:. 1) (of_int ~width:w Layout.custom_bigarray_view)
            @ [ sm.set_next Bs_w3 ] )
        ; Bs_w3, write (p_c.value +:. 2) p_b.value @ [ sm.set_next Bs_w4 ]
        ; Bs_w4, write (p_c.value +:. 3) (val_int 0) @ [ sm.set_next Bs_w5 ]
        ; Bs_w5, write (p_c.value +:. 4) (val_long p_count.value) @ [ sm.set_next Bs_w6 ]
        ; Bs_w6, write (p_c.value +:. 5) ba_parent.value @ [ sm.set_next Bs_w7 ]
        ; ( Bs_w7
          , write
              (p_c.value +:. 6)
              (val_long (ba_ofs.value +: log_shift sll p_a.value (sel_bottom ba_shift.value 2)))
            @ [ accu <-- pointer (p_c.value +:. 1); sp <-- sp.value +:. 2; p_c <--. 0 ]
            @ next 2 )
        ; (* caml_ba_blit (src, dst): resolve src, then dst, then copy. *)
          ( Bb_f0
          , let cur = mux2 ba_second.value p_addr.value accu.value in
            [ ba_view <-- (data_q ==:. Layout.custom_bigarray_view)
            ; data_raddr <-- word_of cur +:. 1
            ; sm.set_next Bb_f1
            ] )
        ; ( Bb_f1
          , let cur = mux2 ba_second.value p_addr.value accu.value in
            [ ba_shift <-- uresize (ba_element_shift (long_val data_q)) w
            ; data_raddr <-- word_of cur +:. 3
            ; sm.set_next Bb_f3
            ] )
        ; ( Bb_f3
          , let cur = mux2 ba_second.value p_addr.value accu.value in
            [ if_
                (ba_shift.value ==:. 7)
                (host_call ~nargs:(of_int ~width:w 2) ~length:2)
                [ when_
                    ~:(ba_second.value)
                    [ bl_len <-- log_shift sll (long_val data_q) (sel_bottom ba_shift.value 2) ]
                ; if_
                    ba_view.value
                    [ data_raddr <-- word_of cur +:. 4; sm.set_next Bb_f4 ]
                    (ba_found (cur +:. 16))
                ]
            ] )
        ; Bb_f4, [ ba_parent <-- data_q; data_raddr <-- word_of (mux2 ba_second.value p_addr.value accu.value) +:. 5; sm.set_next Bb_f5 ]
        ; Bb_f5, ba_found (ba_parent.value +:. 16 +: long_val data_q)
        ; ( Lz_header
          , let with_tag t = write (word_of accu.value -:. 1) (header ~size:(size_of data_q) ~tag:(of_int ~width:w t)) in
            [ if_ (p_c.value ==:. 0) (with_tag 250 @ [ accu <-- val_unit ] @ next 2)
              @@ elif
                   (p_c.value ==:. 2)
                   (with_tag 246 @ [ accu <-- val_unit ] @ next 2)
                   [ if_
                       (tag_of data_q ==:. 246)
                       (with_tag 244 @ [ accu <-- val_int 0 ] @ next 2)
                       ([ accu <-- val_int 1 ] @ next 2)
                   ]
            ; p_c <--. 0
            ] )
        ; (* caml_realloc_global: the global data grown (rounded up to the
             runtime's 256 words), zeros after the old, as the runtime does. *)
          ( Rg_check
          , let actual = size_of data_q
            and requested = long_val accu.value in
            let n = (requested +:. 0x100) &: ~:(of_int ~width:w 0xFF) in
            [ if_
                (requested <: actual)
                ([ accu <-- val_unit ] @ next 2)
                (allocate
                   ~words:(n +:. 1)
                   (write heap.value (header ~size:n ~tag:(zero w))
                    @ [ p_b <-- heap.value
                      ; p_c <-- actual
                      ; p_addr <-- heap.value +:. 1 +: actual
                      ; p_count <-- n -: actual
                      ; sm.set_next Rg_fill
                      ]))
            ] )
        ; ( Rg_fill
          , [ if_
                (p_count.value ==:. 0)
                (sequence
                   ~copy:(`Up, word_of globals.value, p_b.value +:. 1, p_c.value)
                   After.fetch
                 @ [ globals <-- pointer (p_b.value +:. 1)
                   ; accu <-- val_unit
                   ; heap <-- p_addr.value
                   ; pc <-- pc.value +:. 2
                   ])
                (write p_addr.value (val_int 0)
                 @ [ p_addr <-- p_addr.value +:. 1; p_count <-- p_count.value -:. 1 ])
            ] )
        ; ( Op_slot
          , [ if_
                (p_count.value ==:. Primitive.Static.fd_slots)
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
                [ data_raddr <-- fd_table +: sll p_count.value 1; sm.set_next Op_check ]
            ] )
        ; ( Op_check
          , [ if_
                (data_q ==: val_int (-1))
                (write (fd_table +: sll p_count.value 1) (val_long p_a.value)
                 @ [ sm.set_next Op_claim ])
                [ p_count <-- p_count.value +:. 1; sm.set_next Op_slot ]
            ] )
        ; ( Op_claim
          , write (fd_table +: sll p_count.value 1 +:. 1) (val_int 0)
            @ [ accu <-- val_long (p_count.value +:. Primitive.Static.first_fd)
              ; sp <-- sp.value +:. 2
              ]
            @ next 2 )
        ; ( Ge_some
          , write (heap.value +:. 1) p_addr.value
            @ [ accu <-- pointer (heap.value +:. 1); heap <-- heap.value +:. 2 ]
            @ next 2 )
        ; ( Ge_not_found
          , let kind k = ge_kind.value ==:. k in
            [ if_ (kind ge_getenv_opt) ([ accu <-- val_int 0 ] @ next 2)
              @@ elif
                   (kind ge_file_exists)
                   (* Not a file: a directory? *)
                   [ ge_kind <--. ge_directory_exists
                   ; data_raddr <--. Layout.static_base l + Primitive.Static.directories_slot
                   ; sm.set_next Ge_table
                   ]
              @@ elif
                   (kind ge_directory_exists)
                   (* Not in the image: the host's file system's answer
                      (the user's own files, .ocamlinit...); none without
                      one. *)
                   [ if_
                       i.standalone
                       ([ accu <-- val_int 0 ] @ next 2)
                       (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                   ]
              @@ elif
                   (kind ge_read_directory)
                   [ if_
                       i.standalone
                       ([ accu <-- atom0 ] @ next 2)
                       (host_call ~nargs:(of_int ~width:w 1) ~length:2)
                   ]
              @@ elif (kind ge_sys_open) (host_call ~nargs:(of_int ~width:w 3) ~length:2)
                   (* Not_found: predefined exception slot 6. *)
                   (load_late (word_of globals.value +:. 6) @ [ raise_after_load <--. 1 ])
            ] )
        ; ( Lx_lexbuf
          , [ lx_lexbuf <-- data_q; lx_i <--. 0; sm.set_next Lx_load_req ] )
        ; ( Lx_load_req
          , (* The tables' fields, then the lexbuf's. *)
            [ data_raddr
              <-- mux
                    lx_i.value
                    (List.init 11 ~f:(fun n -> word_of accu.value +:. n)
                     @ List.map [ 1; 2; 5; 6; 7; 8; 9 ] ~f:(fun n -> word_of lx_lexbuf.value +:. n))
            ; sm.set_next Lx_load_got
            ] )
        ; ( Lx_load_got
          , [ switch
                lx_i.value
                (List.init 11 ~f:(fun n -> of_int ~width:5 n, [ lx_tables.(n) <-- data_q ])
                 @ List.mapi
                     [ lx_buffer, false; lx_len, true; lx_curr, true; lx_last_pos, true
                     ; lx_last_action, true; lx_eof, false; lx_mem, false ]
                     ~f:(fun k (r, number) ->
                       of_int ~width:5 (11 + k), [ r <-- (if number then long_val data_q else data_q) ]))
            ; lx_i <-- lx_i.value +:. 1
            ; if_ (lx_i.value ==:. 17) [ sm.set_next Lx_init ] [ sm.set_next Lx_load_req ]
            ] )
        ; ( Lx_init
          , [ if_
                (msb lx_state.value)
                [ lx_state <-- zero w -: lx_state.value -:. 1 ]
                [ lx_last_pos <-- lx_curr.value
                ; lx_start <-- lx_curr.value
                ; lx_start_set <--. 1
                ; lx_last_action <-- ones w
                ]
            ; bs_addr <-- lx_buffer.value +: lx_curr.value
            ; sm.set_next Lx_step
            ] )
        ; Lx_step, lx_read_short lx_tables.(0).value lx_state.value Lx_base
        ; ( Lx_base
          , let base = lx_signed in
            [ lx_base <-- base
            ; if_
                (msb base)
                [ lx_result <-- zero w -: base -:. 1
                ; if_
                    lx_new.value
                    (lx_read_short lx_tables.(5).value lx_state.value Lx_base_code)
                    [ lx_i <--. 0; sm.set_next Lx_wb ]
                ]
                (lx_read_short lx_tables.(1).value lx_state.value Lx_backtrk)
            ] )
        ; Lx_base_code, lx_run ~pc:lx_unsigned ~some:false ~ret:lx_ret_finish
        ; ( Lx_backtrk
          , let bt = lx_signed in
            [ if_
                (msb bt)
                [ sm.set_next Lx_char ]
                [ lx_bt <-- bt
                ; if_
                    lx_new.value
                    (lx_read_short lx_tables.(6).value lx_state.value Lx_backtrk_code)
                    [ sm.set_next Lx_bt_apply ]
                ]
            ] )
        ; Lx_backtrk_code, lx_run ~pc:lx_unsigned ~some:false ~ret:lx_ret_bt
        ; ( Lx_bt_apply
          , [ lx_last_pos <-- lx_curr.value; lx_last_action <-- lx_bt.value; sm.set_next Lx_char ] )
        ; ( Lx_char
          , [ if_
                (lx_curr.value >=+ lx_len.value)
                [ if_
                    (lx_eof.value ==: val_int 0)
                    [ lx_result <-- zero w -: lx_state.value -:. 1; lx_i <--. 0; sm.set_next Lx_wb ]
                    [ lx_c <--. 256; sm.set_next Lx_check_req ]
                ]
                (bs_take ~ret:Lx_char (fun b ->
                   [ lx_c <-- uresize b w; lx_curr <-- lx_curr.value +:. 1; sm.set_next Lx_check_req ]))
            ] )
        ; ( Lx_check_req
          , [ lx_pstate <-- lx_state.value ]
            @ lx_read_short lx_tables.(4).value (lx_base.value +: lx_c.value) Lx_check )
        ; ( Lx_check
          , [ if_
                (lx_signed ==: lx_state.value)
                (lx_read_short lx_tables.(3).value (lx_base.value +: lx_c.value) Lx_newstate)
                (lx_read_short lx_tables.(2).value lx_state.value Lx_newstate)
            ] )
        ; ( Lx_newstate
          , let st = lx_signed in
            [ lx_state <-- st
            ; if_
                (msb st)
                [ lx_curr <-- lx_last_pos.value
                ; lx_result <-- lx_last_action.value
                ; lx_fail <-- (lx_last_action.value ==: ones w)
                ; lx_i <--. 0
                ; sm.set_next Lx_wb
                ]
                [ if_
                    lx_new.value
                    (lx_read_short lx_tables.(5).value lx_pstate.value Lx_bc)
                    [ sm.set_next Lx_after ]
                ]
            ] )
        ; ( Lx_bc
          , [ lx_bc <-- lx_unsigned ]
            @ lx_read_short lx_tables.(9).value (lx_unsigned +: lx_c.value) Lx_cc )
        ; ( Lx_cc
          , [ if_
                (lx_signed ==: lx_pstate.value)
                (lx_read_short lx_tables.(8).value (lx_bc.value +: lx_c.value) Lx_pcoff)
                (lx_read_short lx_tables.(7).value lx_pstate.value Lx_pcoff)
            ] )
        ; ( Lx_pcoff
          , [ if_
                (lx_unsigned ==:. 0)
                [ sm.set_next Lx_after ]
                (lx_run ~pc:lx_unsigned ~some:true ~ret:lx_ret_after)
            ] )
        ; ( Lx_after
          , [ when_ (lx_c.value ==:. 256) [ lx_eof <-- val_int 0 ]; sm.set_next Lx_step ] )
        ; (* Memory moves: (dst, src) byte pairs from code[pc] until dst is
             0xff; src 0xff is the current position, or -1. *)
          Lx_run, lx_read_byte lx_tables.(10).value lx_run_pc.value Lx_run_dst
        ; ( Lx_run_dst
          , [ if_
                (lx_byte ==:. 0xff)
                [ switch
                    lx_ret.value
                    [ of_int ~width:2 lx_ret_finish, [ lx_i <--. 0; sm.set_next Lx_wb ]
                    ; of_int ~width:2 lx_ret_bt, [ sm.set_next Lx_bt_apply ]
                    ; of_int ~width:2 lx_ret_after, [ sm.set_next Lx_after ]
                    ]
                ]
                ([ lx_run_dst <-- lx_byte ]
                 @ lx_read_byte lx_tables.(10).value (lx_run_pc.value +:. 1) Lx_run_src)
            ] )
        ; ( Lx_run_src
          , [ if_
                (lx_byte ==:. 0xff)
                (write
                   (word_of lx_mem.value +: lx_run_dst.value)
                   (mux2 lx_run_some.value (val_long lx_curr.value) (val_int (-1)))
                 @ [ lx_run_pc <-- lx_run_pc.value +:. 2; sm.set_next Lx_run ])
                [ data_raddr <-- word_of lx_mem.value +: lx_byte; sm.set_next Lx_run_val ]
            ] )
        ; ( Lx_run_val
          , write (word_of lx_mem.value +: lx_run_dst.value) data_q
            @ [ lx_run_pc <-- lx_run_pc.value +:. 2; sm.set_next Lx_run ] )
        ; ( Lx_wb
          , (* The lexbuf's fields back: curr, last pos, last action, eof,
               start; then the result (or the empty token, for the host). *)
            let field n = word_of lx_lexbuf.value +:. n in
            [ switch
                lx_i.value
                [ of_int ~width:5 0, write (field 5) (val_long lx_curr.value)
                ; of_int ~width:5 1, write (field 6) (val_long lx_last_pos.value)
                ; of_int ~width:5 2, write (field 7) (val_long lx_last_action.value)
                ; of_int ~width:5 3, write (field 8) lx_eof.value
                ; of_int ~width:5 4, [ when_ lx_start_set.value (write (field 4) (val_long lx_start.value)) ]
                ]
            ; lx_i <-- lx_i.value +:. 1
            ; when_
                (lx_i.value ==:. 4)
                [ if_
                    lx_fail.value
                    ([ accu <-- val_int Primitive.lex_empty_token ]
                     @ host_call ~nargs:(of_int ~width:w 3) ~length:2)
                    ([ accu <-- val_long lx_result.value; sp <-- sp.value +:. 2 ] @ next 2)
                ]
            ] )
        ; ( Dup_header
          , (* caml_obj_dup: the same header (without its colour) and
               fields; an empty block is itself. *)
            let n = size_of data_q in
            [ if_
                (n ==:. 0)
                (next 2)
                (alloc_copy
                   ~n
                   ~hd:(header ~size:n ~tag:(uresize (tag_of data_q) w))
                   ~src:(word_of accu.value)
                   ~pop:0)
            ] )
        ; ( Make_check
          , (* [p_c] set: v is an int (no header read). *)
            [ if_
                (~:(p_c.value.:(0)) &: (tag_of data_q ==:. Layout.double_tag))
                (host_call ~nargs:(of_int ~width:w 2) ~length:2)
                (let n = long_val accu.value in
                 allocate
                   ~words:(n +:. 1)
                   (write heap.value (header ~size:n ~tag:(zero w))
                    @ [ p_addr <-- heap.value +:. 1
                      ; p_count <-- n
                      ; p_b <-- heap.value
                      ; p_pop <--. 1
                      ; sm.set_next Make_fill
                      ]))
            ; p_c <--. 0
            ] )
        ; ( Make_fill
          , write p_addr.value p_a.value
            @ [ p_addr <-- p_addr.value +:. 1
              ; p_count <-- p_count.value -:. 1
              ; when_
                  (p_count.value ==:. 1)
                  ([ accu <-- pointer (p_b.value +:. 1)
                   ; heap <-- p_addr.value +:. 1
                   ; sp <-- sp.value +: p_pop.value
                   ]
                   @ next 2)
              ] )
        ; ( Sub_len
          , [ p_b <-- long_val data_q; data_raddr <-- word_of accu.value -:. 1; sm.set_next Sub_header ] )
        ; ( Sub_header
          , [ if_
                (tag_of data_q ==:. 254)
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
              @@ elif
                   (p_b.value ==:. 0)
                   ([ accu <-- atom0; sp <-- sp.value +:. 2 ] @ next 2)
                   (alloc_copy
                      ~n:p_b.value
                      ~hd:(header ~size:p_b.value ~tag:(uresize (tag_of data_q) w))
                      ~src:(word_of accu.value +: p_a.value)
                      ~pop:2)
            ] )
        ; ( Fadd_n
          , [ p_b <-- data_q; data_raddr <-- p_a.value; sm.set_next Fadd_old ] )
        ; ( Fadd_old
          , (* Tagged: (2a + 1) + (2b + 1) - 1. *)
            write p_a.value (data_q +: p_b.value -:. 1)
            @ [ accu <-- data_q; sp <-- sp.value +:. 2 ]
            @ next 2 )
        ; ( Bas_v
          , [ byte_value <-- sel_bottom (long_val data_q) 8
            ; data_raddr <-- word_of accu.value
            ; sm.set_next Bas_id
            ] )
        ; ( Bas_id
          , [ if_
                (data_q ==:. Layout.custom_bigarray)
                [ data_raddr <-- word_of accu.value +:. 1; sm.set_next Bas_kind ]
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
            ] )
        ; ( Bas_kind
          , let k = long_val data_q in
            [ if_
                ((k ==:. 2) |: (k ==:. 3) |: (k ==:. 12))
                [ data_raddr <-- word_of accu.value +:. 3; sm.set_next Bas_len ]
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
            ] )
        ; ( Bas_len
          , (* Unsigned: a negative index is out of range too. *)
            [ if_
                (p_a.value <: long_val data_q)
                [ p_addr <-- accu.value +:. 16 +: p_a.value
                ; p_count <--. 1
                ; p_pop <--. 2
                ; sm.set_next Bst_read
                ]
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
            ] )
        ; ( Afill_len
          , [ p_count <-- long_val data_q; data_raddr <-- sp.value +:. 2; sm.set_next Afill_v ] )
        ; ( Afill_v
          , [ p_b <-- data_q; data_raddr <-- word_of accu.value -:. 1; sm.set_next Afill_hdr ] )
        ; ( Afill_hdr
          , [ if_
                (tag_of data_q ==:. 254)
                (host_call ~nargs:(of_int ~width:w 4) ~length:2)
                [ sm.set_next Afill_loop ]
            ] )
        ; ( Afill_loop
          , [ if_
                (p_count.value ==:. 0)
                ([ accu <-- val_unit; sp <-- sp.value +:. 3 ] @ next 2)
                (write p_a.value p_b.value
                 @ [ p_a <-- p_a.value +:. 1; p_count <-- p_count.value -:. 1 ])
            ] )
        ; ( Cas_old
          , [ p_b <-- data_q; data_raddr <-- sp.value +:. 2; sm.set_next Cas_new ] )
        ; ( Cas_new
          , [ p_c <-- data_q; data_raddr <-- p_a.value; sm.set_next Cas_cmp ] )
        ; ( Cas_cmp
          , [ if_
                (data_q ==: p_b.value)
                (write p_a.value p_c.value @ [ accu <-- val_int 1 ])
                [ accu <-- val_int 0 ]
            ; sp <-- sp.value +:. 3
            ; p_c <--. 0
            ]
            @ next 2 )
        ; ( Fb_len
          , [ p_count <-- long_val data_q; data_raddr <-- sp.value +:. 2; sm.set_next Fb_c ] )
        ; ( Fb_c
          , [ byte_value <-- sel_bottom (long_val data_q) 8; p_pop <--. 3; sm.set_next Bst_read ] )
        ; ( Bst_read
          , (* Store [byte_value] in [p_count] bytes from byte address
               [p_addr], each a read and a write of its word. *)
            [ if_
                (p_count.value ==:. 0)
                ([ accu <-- val_unit; sp <-- sp.value +: p_pop.value ] @ next 2)
                [ data_raddr <-- word_of p_addr.value; sm.set_next Bst_write ]
            ] )
        ; ( Bst_write
          , let lane = sel_bottom p_addr.value 2 in
            let merged =
              concat_lsb
                (List.init 4 ~f:(fun k ->
                   mux2 (lane ==:. k) byte_value.value data_q.:[(8 * k) + 7, 8 * k]))
            in
            write (word_of p_addr.value) merged
            @ [ p_addr <-- p_addr.value +:. 1
              ; p_count <-- p_count.value -:. 1
              ; sm.set_next Bst_read
              ] )
        ; ( Prim_array_get
          , let size = uresize (srl data_q 10) w in
            let fast = (sel_bottom data_q 8 <>:. 254) &: (prim_index.value <: size) in
            [ if_
                fast
                (load_late (word_of accu.value +: prim_index.value)
                 @ [ sp <-- sp.value +:. 1; pc <-- pc.value +:. 2 ])
                (host_call ~nargs:(of_int ~width:w 2) ~length:2)
            ] )
        ; ( Prim_array_set
          , let size = uresize (srl data_q 10) w in
            let fast = (sel_bottom data_q 8 <>:. 254) &: (prim_index.value <: size) in
            [ if_
                fast
                [ mem_addr <-- word_of accu.value +: prim_index.value
                ; data_raddr <-- sp.value +:. 1 (* the new value *)
                ; sm.set_next Prim_array_set_value
                ]
                (host_call ~nargs:(of_int ~width:w 3) ~length:2)
            ] )
        ; ( Prim_array_set_value
          , write mem_addr.value data_q
            @ [ accu <-- val_unit
              ; sp <-- sp.value +:. 2
              ; pc <-- pc.value +:. 2
              ; sm.set_next Fetch
              ] )
        ; (* ---- Flat float blocks ---- *)
          ( Floatblock_element
          , [ if_
                (fb_i.value ==: fb_n.value)
                [ accu <-- pointer (fb_blk.value +:. 1)
                ; sp <-- sp.value +: fb_n.value -:. 1
                ; sm.set_next Fetch
                ]
                [ data_raddr <-- word_of fb_src.value; sm.set_next Floatblock_lo ]
            ] )
        ; ( Floatblock_lo
          , write (fb_blk.value +:. 1 +: sll fb_i.value 1) data_q
            @ [ data_raddr <-- word_of fb_src.value +:. 1; sm.set_next Floatblock_hi ] )
        ; ( Floatblock_hi
          , write (fb_blk.value +:. 2 +: sll fb_i.value 1) data_q
            @ [ fb_i <-- fb_i.value +:. 1
              ; if_
                  (fb_i.value +:. 1 <: fb_n.value)
                  (* Element i + 1 is the boxed double at sp[i]. *)
                  [ data_raddr <-- sp.value +: fb_i.value; sm.set_next Floatblock_next ]
                  [ sm.set_next Floatblock_element ]
              ] )
        ; Floatblock_next, [ fb_src <-- data_q; sm.set_next Floatblock_element ]
        ; (* GETFLOATFIELD: [fb_src] is the flat field, [fb_blk] the new box. *)
          Getfloat_read, [ data_raddr <-- fb_src.value; sm.set_next Getfloat_lo ]
        ; ( Getfloat_lo
          , write (fb_blk.value +:. 1) data_q
            @ [ data_raddr <-- fb_src.value +:. 1; sm.set_next Getfloat_hi ] )
        ; ( Getfloat_hi
          , write (fb_blk.value +:. 2) data_q
            @ [ accu <-- pointer (fb_blk.value +:. 1); sm.set_next Fetch ] )
        ; (* SETFLOATFIELD: [fb_src] is the boxed double, [fb_blk] the field. *)
          Setfloat_read, [ data_raddr <-- word_of fb_src.value; sm.set_next Setfloat_lo ]
        ; ( Setfloat_lo
          , write fb_blk.value data_q
            @ [ data_raddr <-- word_of fb_src.value +:. 1; sm.set_next Setfloat_hi ] )
        ; Setfloat_hi, write (fb_blk.value +:. 1) data_q @ [ sm.set_next Fetch ]
        ; (* ---- caml_compare and friends, after runtime/compare.c ----
             [c_v1], [c_v2]: the values being compared now. The work stack
             (v1, v2, next field, size) is scratch space at [heap]. Anything
             rare restarts the whole comparison as a host call: nothing has
             changed but scratch memory. *)
          ( Cmp_item
          , let v1 = c_v1.value
            and v2 = c_v2.value in
            [ if_
                ((v1 ==: v2) &: cmp_total)
                [ sm.set_next Cmp_next ]
              @@ elif
                   (lsb v1)
                   [ if_
                       (v1 ==: v2)
                       [ sm.set_next Cmp_next ]
                     @@ elif
                          (lsb v2)
                          (cmp_result (long_val v1 -: long_val v2))
                          [ data_raddr <-- word_of v2 -:. 1; sm.set_next Cmp_long_block ]
                   ]
              @@ elif
                   (lsb v2)
                   [ data_raddr <-- word_of v1 -:. 1; sm.set_next Cmp_block_long ]
                   [ data_raddr <-- word_of v1 -:. 1; sm.set_next Cmp_header1 ]
            ] )
        ; ( Cmp_long_block
          , (* An int is less than a block, unless the block is a Forward. *)
            [ if_ (sel_bottom data_q 8 ==:. 250) cmp_fallback (cmp_result (ones w)) ] )
        ; ( Cmp_block_long
          , [ if_ (sel_bottom data_q 8 ==:. 250) cmp_fallback (cmp_result (one w)) ] )
        ; ( Cmp_header1
          , [ c_t1 <-- uresize (sel_bottom data_q 8) w
            ; c_s1 <-- uresize (srl data_q 10) w
            ; data_raddr <-- word_of c_v2.value -:. 1
            ; sm.set_next Cmp_header2
            ] )
        ; ( Cmp_header2
          , let t1 = c_t1.value in
            let t2 = uresize (sel_bottom data_q 8) w in
            let s1 = c_s1.value in
            let s2 = uresize (srl data_q 10) w in
            let norm t = mux2 (t ==:. Layout.infix_tag) (of_int ~width:w Layout.closure_tag) t in
            let is t = t1 ==:. t in
            [ c_s2 <-- s2
            ; if_
                ((t1 ==:. 250) |: (t2 ==:. 250))
                cmp_fallback
              @@ elif ((norm t1) <>: (norm t2)) (cmp_result (norm t1 -: norm t2))
              @@ elif
                   (is Layout.string_tag)
                   [ data_raddr <-- word_of c_v1.value +: s1 -:. 1
                   ; sm.set_next Cmp_string_length1
                   ]
              @@ elif
                   (is Layout.double_tag)
                   [ c_idx <--. 0; c_n <--. 1; sm.set_next Cmp_double ]
              @@ elif
                   (is 254)
                   [ if_
                       (srl s1 1 <>: srl s2 1)
                       (cmp_result (srl s1 1 -: srl s2 1))
                       [ c_idx <--. 0; c_n <-- srl s1 1; sm.set_next Cmp_double ]
                   ]
              @@ elif
                   (is Layout.custom_tag)
                   [ data_raddr <-- word_of c_v1.value; sm.set_next Cmp_custom1 ]
              @@ elif
                   (is 251 |: is Layout.closure_tag |: is Layout.infix_tag |: is 245 |: is 248)
                   (* Abstract, functional, continuation, object: the host. *)
                   cmp_fallback
              @@ elif (s1 <>: s2) (cmp_result (s1 -: s2))
              @@ elif (s1 ==:. 0) [ sm.set_next Cmp_next ]
              @@ elif
                   (s1 ==:. 1)
                   [ c_idx <--. 0; sm.set_next Cmp_descend ]
              @@ elif
                   (c_sp.value ==:. cmp_stack_entries)
                   cmp_fallback
                   (* Remember fields 1 .. size-1, carry on with field 0. *)
                   [ sm.set_next Cmp_push0 ]
            ] )
        ; Cmp_push0, write cmp_top c_v1.value @ [ sm.set_next Cmp_push1 ]
        ; Cmp_push1, write (cmp_top +:. 1) c_v2.value @ [ sm.set_next Cmp_push2 ]
        ; Cmp_push2, write (cmp_top +:. 2) (one w) @ [ sm.set_next Cmp_push3 ]
        ; ( Cmp_push3
          , write (cmp_top +:. 3) c_s1.value
            @ [ c_sp <-- c_sp.value +:. 1; c_idx <--. 0; sm.set_next Cmp_descend ] )
        ; (* Compare field [c_idx] of both. *)
          ( Cmp_descend
          , [ data_raddr <-- word_of c_v1.value +: c_idx.value; sm.set_next Cmp_field1 ] )
        ; ( Cmp_field1
          , [ c_v1 <-- data_q
            ; data_raddr <-- word_of c_v2.value +: c_idx.value
            ; sm.set_next Cmp_field2
            ] )
        ; Cmp_field2, [ c_v2 <-- data_q; sm.set_next Cmp_item ]
        ; ( Cmp_next
          , [ if_
                (c_sp.value ==:. 0)
                (cmp_result (zero w))
                [ c_top <-- cmp_top_below
                ; data_raddr <-- cmp_top_below +:. 2
                ; sm.set_next Cmp_next_index
                ]
            ] )
        ; ( Cmp_next_index
          , [ c_idx <-- data_q; data_raddr <-- c_top.value +:. 3; sm.set_next Cmp_next_size ] )
        ; ( Cmp_next_size
          , [ if_
                (c_idx.value +:. 1 ==: data_q)
                [ c_sp <-- c_sp.value -:. 1 ]
                (write (c_top.value +:. 2) (c_idx.value +:. 1))
            ; data_raddr <-- c_top.value
            ; sm.set_next Cmp_next_v1
            ] )
        ; ( Cmp_next_v1
          , [ c_v1 <-- data_q; data_raddr <-- c_top.value +:. 1; sm.set_next Cmp_next_v2 ] )
        ; Cmp_next_v2, [ c_v2 <-- data_q; sm.set_next Cmp_descend ]
        ; (* Strings: lengths, then 32-bit words byte-swapped (= memcmp), the
             last one masked to the common length, then the lengths. *)
          ( Cmp_string_length1
          , [ c_len1 <-- sll c_s1.value 2 -:. 1 -: uresize (sel_top data_q 8) w
            ; data_raddr <-- word_of c_v2.value +: c_s2.value -:. 1
            ; sm.set_next Cmp_string_length2
            ] )
        ; ( Cmp_string_length2
          , [ c_len2 <-- sll c_s2.value 2 -:. 1 -: uresize (sel_top data_q 8) w
            ; c_idx <--. 0
            ; sm.set_next Cmp_string_word
            ] )
        ; ( Cmp_string_word
          , let n = mux2 (c_len1.value <: c_len2.value) c_len1.value c_len2.value in
            [ if_
                (sll c_idx.value 2 <: n)
                [ data_raddr <-- word_of c_v1.value +: c_idx.value
                ; sm.set_next Cmp_string_w1
                ]
              @@ elif
                   (c_len1.value <>: c_len2.value)
                   (cmp_result (c_len1.value -: c_len2.value))
                   [ sm.set_next Cmp_next ]
            ] )
        ; ( Cmp_string_w1
          , [ c_w1 <-- data_q
            ; data_raddr <-- word_of c_v2.value +: c_idx.value
            ; sm.set_next Cmp_string_w2
            ] )
        ; ( Cmp_string_w2
          , let n = mux2 (c_len1.value <: c_len2.value) c_len1.value c_len2.value in
            let left = n -: sll c_idx.value 2 in
            let mask =
              mux2
                (left >=:. 4)
                (ones w)
                (mux (sel_bottom left 2) (List.map [ 0; 0xFF; 0xFFFF; 0xFF_FFFF ] ~f:(of_int ~width:w)))
            in
            let bswap v = concat_lsb (List.rev (split_lsb ~part_width:8 v)) in
            let a = bswap (c_w1.value &: mask)
            and b = bswap (data_q &: mask) in
            [ if_
                (a <>: b)
                (cmp_result (mux2 (a <: b) (ones w) (one w)))
                [ c_idx <-- c_idx.value +:. 1; sm.set_next Cmp_string_word ]
            ] )
        ; (* Doubles: element [c_idx] of [c_n] (1 for a boxed float). *)
          ( Cmp_double
          , [ if_
                (c_idx.value ==: c_n.value)
                [ sm.set_next Cmp_next ]
                [ data_raddr <-- word_of c_v1.value +: sll c_idx.value 1
                ; sm.set_next Cmp_double_lo1
                ]
            ] )
        ; ( Cmp_double_lo1
          , [ c_lo1 <-- data_q
            ; data_raddr <-- word_of c_v1.value +: sll c_idx.value 1 +:. 1
            ; sm.set_next Cmp_double_hi1
            ] )
        ; ( Cmp_double_hi1
          , [ c_hi1 <-- data_q
            ; data_raddr <-- word_of c_v2.value +: sll c_idx.value 1
            ; sm.set_next Cmp_double_lo2
            ] )
        ; ( Cmp_double_lo2
          , [ c_lo2 <-- data_q
            ; data_raddr <-- word_of c_v2.value +: sll c_idx.value 1 +:. 1
            ; sm.set_next Cmp_double_hi2
            ] )
        ; ( Cmp_double_hi2
          , let x = c_hi1.value @: c_lo1.value
            and y = data_q @: c_lo2.value in
            let nan v = (v.:[62, 52] ==:. 0x7FF) &: (sel_bottom v 52 <>:. 0) in
            let both_zero = (sel_bottom x 63 ==:. 0) &: (sel_bottom y 63 ==:. 0) in
            (* IEEE order as unsigned integers: flip negatives, set the sign
               bit of positives. *)
            let key v = mux2 (msb v) ~:v (v ^: (one 1 @: zero 63)) in
            let continue = [ c_idx <-- c_idx.value +:. 1; sm.set_next Cmp_double ] in
            [ if_
                (~:(nan x) &: ~:(nan y))
                [ if_
                    (both_zero |: (x ==: y))
                    continue
                    (cmp_result (mux2 (key x <: key y) (ones w) (one w)))
                ]
              @@ elif ~:cmp_total [ c_unordered <--. 1; sm.set_next Cmp_done ]
              @@ elif ~:(nan x) (cmp_result (one w))
              @@ elif ~:(nan y) (cmp_result (ones w))
                   continue
            ] )
        ; (* Custom blocks: only the boxed integers in hardware. *)
          ( Cmp_custom1
          , [ c_w1 <-- data_q; data_raddr <-- word_of c_v2.value; sm.set_next Cmp_custom2 ] )
        ; ( Cmp_custom2
          , let boxed id =
              (id ==:. Layout.custom_int64)
              |: (id ==:. Layout.custom_int32)
              |: (id ==:. Layout.custom_nativeint)
            in
            [ c_int64 <-- (c_w1.value ==:. Layout.custom_int64)
            ; if_
                (~:(boxed c_w1.value) |: ~:(boxed data_q))
                cmp_fallback
              @@ elif
                   (c_w1.value <>: data_q)
                   (* Different kinds: by identifier, "_i" < "_j" < "_n". *)
                   (cmp_result (mux2 (c_w1.value <: data_q) (ones w) (one w)))
                   [ data_raddr <-- word_of c_v1.value +:. 1; sm.set_next Cmp_boxed_lo1 ]
            ] )
        ; ( Cmp_boxed_lo1
          , [ c_lo1 <-- data_q
            ; data_raddr <-- word_of c_v1.value +:. 2
            ; sm.set_next Cmp_boxed_hi1
            ] )
        ; ( Cmp_boxed_hi1
          , [ c_hi1 <-- data_q
            ; data_raddr <-- word_of c_v2.value +:. 1
            ; sm.set_next Cmp_boxed_lo2
            ] )
        ; ( Cmp_boxed_lo2
          , [ c_lo2 <-- data_q
            ; data_raddr <-- word_of c_v2.value +:. 2
            ; sm.set_next Cmp_boxed_hi2
            ] )
        ; ( Cmp_boxed_hi2
          , (* Int64: hi:lo signed; Int32 and Nativeint: the low word signed. *)
            let x = mux2 c_int64.value (c_hi1.value @: c_lo1.value) (sresize c_lo1.value 64)
            and y = mux2 c_int64.value (data_q @: c_lo2.value) (sresize c_lo2.value 64) in
            [ if_
                (x ==: y)
                [ sm.set_next Cmp_next ]
                (cmp_result (mux2 (x <+ y) (ones w) (one w)))
            ] )
        ; ( Cmp_done
          , let r = c_res.value in
            let unordered = c_unordered.value in
            let negative = msb r
            and is_zero = r ==:. 0 in
            let result =
              mux
                c_kind.value
                [ (* compare *)
                  mux2 negative (val_int (-1)) (mux2 is_zero (val_int 0) (val_int 1))
                ; (* equal *) val_bool (~:unordered &: is_zero)
                ; (* notequal *) val_bool (unordered |: ~:is_zero)
                ; (* lessthan *) val_bool (~:unordered &: negative)
                ; (* lessequal *) val_bool (~:unordered &: (negative |: is_zero))
                ; (* greaterthan *) val_bool (~:unordered &: ~:negative &: ~:is_zero)
                ; (* greaterequal *) val_bool (~:unordered &: ~:negative)
                ]
            in
            [ accu <-- result; sp <-- sp.value +:. 1; pc <-- pc.value +:. 2; sm.set_next Fetch ] )
        ; (* ---- caml_hash, after runtime/hash.c ---- *)
          ( Hash_seed
          , [ h_hash <-- long_val data_q; data_raddr <-- sp.value +:. 2; sm.set_next Hash_obj ] )
        ; ( Hash_obj
          , (* queue[0] = obj; the queue lives at [heap]. *)
            write heap.value data_q @ [ h_rd <--. 0; h_wr <--. 1; sm.set_next Hash_loop ] )
        ; ( Hash_loop
          , [ if_
                ((h_rd.value <: h_wr.value) &: (h_num.value >+ zero w))
                [ data_raddr <-- heap.value +: h_rd.value
                ; h_rd <-- h_rd.value +:. 1
                ; sm.set_next Hash_value
                ]
                [ sm.set_next Hash_final1 ]
            ] )
        ; Hash_value, [ h_v <-- data_q; h_darr <--. 0; sm.set_next Hash_dispatch ]
        ; ( Hash_dispatch
          , [ if_
                (lsb h_v.value |: msb h_v.value)
                (* An integer (or a code pointer): mix the raw word. *)
                (mix h_v.value Mix_return.loop @ [ h_num <-- h_num.value -:. 1 ])
                [ data_raddr <-- word_of h_v.value -:. 1; sm.set_next Hash_header ]
            ] )
        ; ( Hash_header
          , let tag = sel_bottom data_q 8 in
            let size = uresize (srl data_q 10) w in
            let clean = data_q &: of_int ~width:w (lnot 0x300 land Layout.mask32) in
            let is t = tag ==:. t in
            [ h_size <-- size
            ; if_
                (is Layout.string_tag)
                [ data_raddr <-- word_of h_v.value +: size -:. 1
                ; sm.set_next Hash_string_last
                ]
              @@ elif
                   (is Layout.double_tag)
                   [ h_daddr <-- word_of h_v.value
                   ; data_raddr <-- word_of h_v.value
                   ; h_num <-- h_num.value -:. 1
                   ; sm.set_next Hash_double_lo
                   ]
              @@ elif
                   (is 254)
                   [ h_idx <--. 0
                   ; h_end <-- srl size 1
                   ; h_darr <--. 1
                   ; sm.set_next Hash_double_array
                   ]
              @@ elif
                   (is Layout.infix_tag)
                   (* Mix the offset, then hash the enclosing closure. *)
                   (mix (sll size 2) Mix_return.redispatch
                    @ [ h_v <-- h_v.value -: sll size 2 ])
              @@ elif
                   (is 250)
                   [ data_raddr <-- word_of h_v.value; sm.set_next Hash_forward ]
              @@ elif
                   (is 248)
                   [ data_raddr <-- word_of h_v.value +:. 1; sm.set_next Hash_object ]
              @@ elif
                   (is Layout.custom_tag)
                   [ data_raddr <-- word_of h_v.value; sm.set_next Hash_custom ]
              @@ elif (is Layout.closure_tag) (mix clean Mix_return.closinfo)
              @@ elif
                   (is 251 |: is 245)
                   (* Abstract blocks and continuations: nothing. *)
                   [ sm.set_next Hash_loop ]
                   (* Others: the header, then the fields into the queue. *)
                   (mix clean Mix_return.enqueue @ [ h_idx <--. 0 ])
            ] )
        ; Hash_forward, [ h_v <-- data_q; sm.set_next Hash_dispatch ]
        ; ( Hash_object
          , (* Oid_val: Long_val(Field(v, 1)) *)
            mix (long_val data_q) Mix_return.loop @ [ h_num <-- h_num.value -:. 1 ] )
        ; ( Hash_custom
          , let id v = data_q ==:. v in
            [ h_int64 <-- id Layout.custom_int64
            ; if_
                (id Layout.custom_int64 |: id Layout.custom_int32 |: id Layout.custom_nativeint)
                [ data_raddr <-- word_of h_v.value +:. 1; sm.set_next Hash_custom_lo ]
                [ sm.set_next Hash_loop ]
            ] )
        ; ( Hash_custom_lo
          , [ if_
                h_int64.value
                [ h_tmp <-- data_q
                ; data_raddr <-- word_of h_v.value +:. 2
                ; sm.set_next Hash_custom_hi
                ]
                (mix data_q Mix_return.loop @ [ h_num <-- h_num.value -:. 1 ])
            ] )
        ; ( Hash_custom_hi
          , (* int64_hash: hi ^ lo *)
            mix (h_tmp.value ^: data_q) Mix_return.loop @ [ h_num <-- h_num.value -:. 1 ] )
        ; ( Hash_closinfo
          , (* Start_env_closinfo, then mix fields 0 .. startenv - 1. *)
            [ h_end <-- srl (data_q &: of_int ~width:w 0xFF_FFFF) 1
            ; h_idx <--. 0
            ; sm.set_next Hash_closure_field
            ] )
        ; ( Hash_closure_field
          , [ if_
                (h_idx.value <: h_end.value)
                [ data_raddr <-- word_of h_v.value +: h_idx.value
                ; sm.set_next Hash_closure_read
                ]
                [ sm.set_next Hash_enqueue ]
            ] )
        ; ( Hash_closure_read
          , mix data_q Mix_return.closure_field
            @ [ h_num <-- h_num.value -:. 1; h_idx <-- h_idx.value +:. 1 ] )
        ; ( Hash_enqueue
          , [ if_
                ((h_idx.value <: h_size.value) &: (h_wr.value <: h_sz.value))
                [ data_raddr <-- word_of h_v.value +: h_idx.value
                ; sm.set_next Hash_enqueue_write
                ]
                [ sm.set_next Hash_loop ]
            ] )
        ; ( Hash_enqueue_write
          , write (heap.value +: h_wr.value) data_q
            @ [ h_wr <-- h_wr.value +:. 1
              ; h_idx <-- h_idx.value +:. 1
              ; sm.set_next Hash_enqueue
              ] )
        ; ( Hash_string_last
          , [ h_len <-- sll h_size.value 2 -:. 1 -: uresize (sel_top data_q 8) w
            ; h_idx <--. 0
            ; sm.set_next Hash_string_word
            ] )
        ; ( Hash_string_word
          , [ if_
                (sll h_idx.value 2 +:. 4 <=: h_len.value)
                [ data_raddr <-- word_of h_v.value +: h_idx.value
                ; sm.set_next Hash_string_read
                ]
              @@ elif
                   (sel_bottom h_len.value 2 <>:. 0)
                   [ data_raddr <-- word_of h_v.value +: h_idx.value
                   ; sm.set_next Hash_string_tail
                   ]
                   [ sm.set_next Hash_string_length ]
            ] )
        ; ( Hash_string_read
          , mix data_q Mix_return.string_word @ [ h_idx <-- h_idx.value +:. 1 ] )
        ; ( Hash_string_tail
          , (* The last 1-3 bytes, little-endian. *)
            let mask =
              mux
                (sel_bottom h_len.value 2)
                (List.map [ 0; 0xFF; 0xFFFF; 0xFF_FFFF ] ~f:(of_int ~width:w))
            in
            mix (data_q &: mask) Mix_return.string_length )
        ; ( Hash_string_length
          , [ h_hash <-- h_hash.value ^: h_len.value
            ; h_num <-- h_num.value -:. 1
            ; sm.set_next Hash_loop
            ] )
        ; ( Hash_double_lo
          , [ h_tmp <-- data_q; data_raddr <-- h_daddr.value +:. 1; sm.set_next Hash_double_hi ]
          )
        ; ( Hash_double_hi
          , (* caml_hash_mix_double: all NaNs alike, -0 as +0; low word first. *)
            let hi = data_q
            and lo = h_tmp.value in
            let nan =
              (hi &: of_int ~width:w 0x7FF0_0000 ==:. 0x7FF0_0000)
              &: (lo |: (hi &: of_int ~width:w 0xF_FFFF) <>:. 0)
            in
            let negative_zero = (hi ==:. 0x8000_0000) &: (lo ==:. 0) in
            mix (mux2 nan (one w) lo) Mix_return.double_hi
            @ [ h_tmp
                <-- mux2 nan (of_int ~width:w 0x7FF0_0000) (mux2 negative_zero (zero w) hi)
              ] )
        ; ( Hash_double_array
          , [ if_
                ((h_idx.value <: h_end.value) &: (h_num.value >+ zero w))
                [ h_daddr <-- word_of h_v.value +: sll h_idx.value 1
                ; data_raddr <-- word_of h_v.value +: sll h_idx.value 1
                ; sm.set_next Hash_double_lo
                ]
                [ sm.set_next Hash_loop ]
            ] )
        ; (* MIX(h, d), three cycles: two multiplications by constants. *)
          ( Mix1
          , [ mix_p <-- sel_bottom (mix_d.value *: of_int ~width:w 0xcc9e2d51) w
            ; sm.set_next Mix2
            ] )
        ; ( Mix2
          , [ mix_p <-- sel_bottom (rotl mix_p.value 15 *: of_int ~width:w 0x1b873593) w
            ; sm.set_next Mix3
            ] )
        ; ( Mix3
          , let t = rotl (h_hash.value ^: mix_p.value) 13 in
            [ h_hash <-- t +: sll t 2 +: of_int ~width:w 0xe6546b64
            ; switch
                mix_ret.value
                [ of_int ~width:4 Mix_return.loop, [ sm.set_next Hash_loop ]
                ; of_int ~width:4 Mix_return.redispatch, [ sm.set_next Hash_dispatch ]
                ; ( of_int ~width:4 Mix_return.closinfo
                  , [ data_raddr <-- word_of h_v.value +:. 1; sm.set_next Hash_closinfo ] )
                ; of_int ~width:4 Mix_return.closure_field, [ sm.set_next Hash_closure_field ]
                ; of_int ~width:4 Mix_return.enqueue, [ sm.set_next Hash_enqueue ]
                ; of_int ~width:4 Mix_return.string_word, [ sm.set_next Hash_string_word ]
                ; of_int ~width:4 Mix_return.string_length, [ sm.set_next Hash_string_length ]
                ; ( of_int ~width:4 Mix_return.double_hi
                  , [ mix_d <-- h_tmp.value
                    ; mix_ret <--. Mix_return.double_done
                    ; sm.set_next Mix1
                    ] )
                ; ( of_int ~width:4 Mix_return.double_done
                  , [ if_
                        h_darr.value
                        [ h_num <-- h_num.value -:. 1
                        ; h_idx <-- h_idx.value +:. 1
                        ; sm.set_next Hash_double_array
                        ]
                        [ sm.set_next Hash_loop ]
                    ] )
                ]
            ] )
        ; (* FINAL_MIX, and fold into a non-negative OCaml int. *)
          ( Hash_final1
          , let h = h_hash.value in
            [ mix_p <-- sel_bottom ((h ^: srl h 16) *: of_int ~width:w 0x85ebca6b) w
            ; sm.set_next Hash_final2
            ] )
        ; ( Hash_final2
          , let t = mix_p.value ^: srl mix_p.value 13 in
            [ mix_p <-- sel_bottom (t *: of_int ~width:w 0xc2b2ae35) w
            ; sm.set_next Hash_final3
            ] )
        ; ( Hash_final3
          , let h = mix_p.value ^: srl mix_p.value 16 in
            [ accu <-- val_long (h &: of_int ~width:w 0x3FFF_FFFF)
            ; sp <-- sp.value +:. 3
            ; pc <-- pc.value +:. 2
            ; sm.set_next Fetch
            ] )
        ; Halted, [ when_ i.start start ]

        ]
    ; (* The byte stream's word goes stale: a write to it, an instruction's
         end, a collection, the host's writes. *)
      when_
        (sm.is Fetch
         |: sm.is Gc_start
         |: sm.is Host_call
         |: (data_we.value &: (data_waddr.value ==: bs_word_addr.value)))
        [ bs_valid <--. 0 ]
    ];
  { O.running
  ; halted = sm.is Halted
  ; unimplemented = unimplemented.value
  ; uncaught = uncaught.value
  ; out_of_memory = out_of_memory.value
  ; collections = collections.value
  ; globals = globals.value
  ; host_call = sm.is Host_call
  ; heap = heap.value
  ; host_reserved = host_need.value
  ; call = call.value
  ; at_instruction = sm.is Fetch &: enable
  ; pc = pc.value
  ; accu = accu.value
  ; sp = sp.value
  ; stack_high = cur_rec.value
  ; env = env.value
  ; opcode = opcode.value
  ; code_raddr = code_raddr.value
  ; data_raddr = data_raddr.value
  ; data_we = data_we.value &: enable
  ; data_waddr = data_waddr.value
  ; data_wdata = data_wdata.value
  ; code_we = code_we.value &: enable
  ; code_waddr = code_waddr.value
  ; code_wdata = code_wdata.value
  ; io_addr = io_addr.value
  ; io_re = io_re.value &: enable
  ; io_we = io_we.value &: enable
  ; io_wdata = io_wdata.value
  }
;;
