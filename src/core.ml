(* The ZINC core: executes OCaml bytecode directly.

   A simple multi-cycle machine, written for clarity rather than speed. Both
   memories are synchronous block RAMs: an address presented in one cycle gives
   its data in the next. Every instruction goes through:

   - [Fetch]: read code[pc].
   - [Decode]: the opcode is available. Read the first operand, code[pc+1], and
     the stack slot the instruction needs, if any.
   - [Execute]: the operand and stack slot are available. Most instructions
     finish here; others continue in [Load] (a value read from memory into the
     accumulator) or [Block_fields] (filling in a newly allocated block).

   Registers follow ocamlrun's interpreter (runtime/interp.c): [pc], [accu],
   [sp], [env] and the allocation pointer [heap]. [pc] holds the code address of
   the current opcode, [sp] the word address of the top of the stack.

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
    ; load_code_we : 'a
    ; load_code_addr : 'a [@bits Layout.code_bits]
    ; load_code_data : 'a [@bits 32]
    ; load_data_we : 'a
    ; load_data_addr : 'a [@bits Layout.data_bits]
    ; load_data_data : 'a [@bits 32]
    ; peek_addr : 'a [@bits Layout.data_bits] (* read data memory while stopped *)
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { running : 'a
    ; halted : 'a
    ; unimplemented : 'a
    ; at_instruction : 'a (* high for one cycle as each instruction starts *)
    ; pc : 'a [@bits 32]
    ; accu : 'a [@bits 32]
    ; sp : 'a [@bits 32]
    ; env : 'a [@bits 32]
    ; opcode : 'a [@bits 8]
    ; peek_data : 'a [@bits 32] (* data[peek_addr], one cycle later *)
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
    | Memory
    | Load
    | Multiply1
    | Multiply2
    | Multiply3
    | Block_fields
    | Halted
  [@@deriving compare, enumerate, sexp_of]
end

let op o = of_int ~width:8 (Opcode.to_int o)
let val_int n = of_int ~width:w (Layout.val_int n)
let val_unit = val_int 0
let val_bool b = mux2 b (val_int 1) (val_int 0)

(* Tagged integer arithmetic, as in runtime/caml/mlvalues.h. *)
let long_val v = sra v 1
let val_long n = sll n 1 |: one w

let create (i : _ I.t) : _ O.t =
  let open Always in
  let spec = Reg_spec.create ~clock:i.clock ~clear:i.clear () in
  let sm = State_machine.create (module State) spec in
  let reg () = Variable.reg spec ~width:w in
  let pc = reg () in
  let accu = reg () in
  let sp = reg () in
  let env = reg () in
  let heap = reg () in
  let globals = reg () in
  let opcode = Variable.reg spec ~width:8 in
  let arg1 = reg () in (* first operand, kept for [Execute2] *)
  (* MULINT is pipelined: operands, product and a second product register, so
     that synthesis can put all three inside the DSP blocks. Without this, the
     path from the stack RAM through two cascaded DSPs to [accu] took 15.6 ns
     on Vivado, against a 10 ns clock. *)
  (* A memory access whose address depends on the instruction's operand is
     done a cycle later, from registers: the operand comes straight out of the
     code RAM, and adding it to sp or globals in the same cycle as addressing
     the data RAM was the critical path (11 ns). *)
  let mem_addr = reg () in
  let mem_wdata = reg () in
  let mem_store = Variable.reg spec ~width:1 in
  let mul_a = reg () in
  let mul_b = reg () in
  let mul_p1 = reg () in
  let mul_p2 = reg () in
  let unimplemented = Variable.reg spec ~width:1 in
  (* Block allocation in progress: header word address, size, next field. *)
  let blk = reg () in
  let blk_size = reg () in
  let blk_field = reg () in
  (* Memory ports, driven from the state machine below. *)
  let wire width = Variable.wire ~default:(zero width) in
  let code_raddr = wire w in
  let data_raddr = wire w in
  let data_we = Variable.wire ~default:gnd in
  let data_waddr = wire w in
  let data_wdata = wire w in
  let code_q =
    (Ram.create
       ~name:"code"
       ~collision_mode:Read_before_write
       ~size:Layout.code_words
       ~write_ports:
         [| { write_clock = i.clock
            ; write_address = i.load_code_addr
            ; write_enable = i.load_code_we
            ; write_data = i.load_code_data
            }
         |]
       ~read_ports:
         [| { read_clock = i.clock
            ; read_address = sel_bottom code_raddr.value Layout.code_bits
            ; read_enable = vdd
            }
         |]
       ()).(0)
  in
  let running = ~:(sm.is Idle) &: ~:(sm.is Halted) in
  let data_q =
    (Ram.create
       ~name:"data"
       ~collision_mode:Read_before_write
       ~size:Layout.data_words
       ~write_ports:
         [| { write_clock = i.clock
            ; write_address =
                mux2
                  running
                  (sel_bottom data_waddr.value Layout.data_bits)
                  i.load_data_addr
            ; write_enable = mux2 running data_we.value i.load_data_we
            ; write_data = mux2 running data_wdata.value i.load_data_data
            }
         |]
       ~read_ports:
         [| { read_clock = i.clock
            ; read_address =
                mux2 running (sel_bottom data_raddr.value Layout.data_bits) i.peek_addr
            ; read_enable = vdd
            }
         |]
       ()).(0)
  in
  (* Operand and stack top, valid in [Execute]. *)
  let arg = code_q in
  let stk = data_q in
  let word_of v = srl v 2 in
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
  (* Decode: the stack slot each instruction reads, relative to sp. *)
  (* Decode: the stack slot each instruction reads, relative to sp. The
     opcode arrives late in the cycle (straight from the code RAM), so rather
     than adding the offset to sp after decoding, compute sp+0 .. sp+7 in
     parallel and let the opcode only select one. *)
  let stack_read_address opc =
    let nth base n = op (Option.value_exn (Opcode.of_int (Opcode.to_int base + n))) in
    let offset =
      List.init 8 ~f:(fun n -> nth ACC0 n, n) @ List.init 7 ~f:(fun n -> nth PUSHACC1 n, n)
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
  let consts base f =
    List.init 4 ~f:(fun n -> op (Option.value_exn (Opcode.of_int (Opcode.to_int base + n))), f n)
  in
  (* Binary integer operations: accu <- accu op *sp++. *)
  let binop f = [ accu <-- f accu.value stk; sp <-- sp.value +:. 1 ] @ next 1 in
  (* Start a block of [size] fields with tag [tag]: write its header now and
     the fields in [Block_fields]. Field 0 is the accumulator, the rest are
     popped from the stack. *)
  let make_block ~size ~tag ~length =
    write heap.value (sll size 10 |: uresize tag w)
    @ [ blk <-- heap.value
      ; blk_size <-- size
      ; blk_field <--. 0
      ; heap <-- heap.value +: size +:. 1
      ; pc <-- pc.value +:. length
      ; sm.set_next Block_fields
      ]
  in
  let two_operand =
    Opcode.[ BEQ; BNEQ; BLTINT; BLEINT; BGTINT; BGEINT; BULTINT; BUGEINT; MAKEBLOCK ]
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
    ; List.init 8 ~f:(fun n ->
        op (Option.value_exn (Opcode.of_int (Opcode.to_int ACC0 + n))), [ accu <-- stk ] @ next 1)
    ; [ op PUSH, push @ next 1; op PUSHACC0, push @ next 1 ]
    ; List.init 7 ~f:(fun n ->
        ( op (Option.value_exn (Opcode.of_int (Opcode.to_int PUSHACC1 + n)))
        , push @ [ accu <-- stk ] @ next 1 ))
    ; [ op ACC, load_late (sp.value +: arg) @ [ pc <-- pc.value +:. 2 ]
      ; op PUSHACC, push @ load_late (sp.value +: arg -:. 1) @ [ pc <-- pc.value +:. 2 ]
      ; op POP, [ sp <-- sp.value +: arg ] @ next 2
      ; ( op ASSIGN
        , store_late (sp.value +: arg) accu.value
          @ [ accu <-- val_unit; pc <-- pc.value +:. 2 ] )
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
      ; op ATOM0, [ accu <-- of_int ~width:w (Layout.atom 0) ] @ next 1
      ; op PUSHATOM0, push @ [ accu <-- of_int ~width:w (Layout.atom 0) ] @ next 1
      ; op MAKEBLOCK1, make_block ~size:(of_int ~width:w 1) ~tag:arg ~length:2
      ; op MAKEBLOCK2, make_block ~size:(of_int ~width:w 2) ~tag:arg ~length:2
      ; op MAKEBLOCK3, make_block ~size:(of_int ~width:w 3) ~tag:arg ~length:2
      ; op GETFIELD0, load (word_of accu.value) @ [ pc <-- pc.value +:. 1 ]
      ; op GETFIELD1, load (word_of accu.value +:. 1) @ [ pc <-- pc.value +:. 1 ]
      ; op GETFIELD2, load (word_of accu.value +:. 2) @ [ pc <-- pc.value +:. 1 ]
      ; op GETFIELD3, load (word_of accu.value +:. 3) @ [ pc <-- pc.value +:. 1 ]
      ; op GETFIELD, load_late (word_of accu.value +: arg) @ [ pc <-- pc.value +:. 2 ]
      ; op STOP, [ sm.set_next Halted ]
        (* No signals or other domains to service. *)
      ; op CHECK_SIGNALS, next 1
      ]
      (* Two-operand instructions: keep the first operand and read the second
         in [Execute2]. *)
    ; List.map two_operand ~f:(fun o ->
        op o, [ arg1 <-- arg; code_raddr <-- pc.value +:. 2; sm.set_next Execute2 ])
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
    [ op BEQ, compare_branch ( ==: )
    ; op BNEQ, compare_branch ( <>: )
    ; op BLTINT, compare_branch ( <+ )
    ; op BLEINT, compare_branch ( <=+ )
    ; op BGTINT, compare_branch ( >+ )
    ; op BGEINT, compare_branch ( >=+ )
    ; op BULTINT, compare_branch ( <: )
    ; op BUGEINT, compare_branch ( >=: )
    ; op MAKEBLOCK, make_block ~size:arg1.value ~tag:arg ~length:3
    ]
  in
  (* Start (or restart) execution at pc 0 with the given initial state. *)
  let start =
    [ pc <--. 0
    ; accu <-- val_int 0
    ; sp <-- i.init_sp
    ; heap <-- i.init_heap
    ; env <-- i.init_env
    ; globals <-- i.init_globals
    ; unimplemented <--. 0
    ; sm.set_next Fetch
    ]
  in
  compile
    [ sm.switch
        [ Idle, [ when_ i.start start ]
        ; Fetch, [ code_raddr <-- pc.value; sm.set_next Decode ]
        ; ( Decode
          , [ opcode <-- sel_bottom code_q 8
            ; code_raddr <-- pc.value +:. 1
            ; data_raddr <-- stack_read_address (sel_bottom code_q 8)
            ; sm.set_next Execute
            ] )
        ; ( Execute
          , [ switch opcode.value execute
            ; (* Anything not in [execute] lands here: stop and report it. *)
              when_
                (List.fold execute ~init:vdd ~f:(fun acc (o, _) -> acc &: (opcode.value <>: o)))
                [ unimplemented <--. 1; sm.set_next Halted ]
            ] )
        ; Execute2, [ switch opcode.value execute2 ]
        ; ( Memory
          , [ if_
                mem_store.value
                (write mem_addr.value mem_wdata.value @ [ sm.set_next Fetch ])
                [ data_raddr <-- mem_addr.value; sm.set_next Load ]
            ] )
        ; Load, [ accu <-- data_q; sm.set_next Fetch ]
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
                [ accu <-- sll (blk.value +:. 1) 2
                ; sp <-- sp.value +: blk_size.value -:. 1
                ; sm.set_next Fetch
                ]
            ] )
        ; Halted, [ when_ i.start start ]
        ]
    ];
  { O.running
  ; halted = sm.is Halted
  ; unimplemented = unimplemented.value
  ; at_instruction = sm.is Fetch
  ; pc = pc.value
  ; accu = accu.value
  ; sp = sp.value
  ; env = env.value
  ; opcode = opcode.value
  ; peek_data = data_q
  }
;;
