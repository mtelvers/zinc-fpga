(* Run a bytecode executable on the simulated core and check it, instruction by
   instruction, against ocamlrund's trace of the same executable.

   At the start of every instruction the core raises [at_instruction]. At that
   point its pc, accumulator, environment, stack depth and stack contents must
   match the corresponding step of the trace. Values are compared by shape
   (an integer, or a block's tag and size), since the core is 32-bit and
   ocamlrund is 64-bit. *)

open! Base
open Hardcaml
open Zinc_isa
open Zinc_fpga
open Zinc_host
(* The machine, and the SD card's pins (Io's), for a model of a card. *)
module O = struct
  type 'a t =
    { machine : 'a Machine.O.t
    ; sd_sck : 'a
    ; sd_mosi : 'a
    ; sd_cs_n : 'a
    }
  [@@deriving hardcaml]
end

module Sim = Cyclesim.With_interface (Machine.I) (O)

type outcome =
  | Matched of { steps : int }
  | Mismatch of
      { step : int (* 1-based, as in the trace's ##N *)
      ; instruction : string
      ; what : string
      ; expected : Sexp.t
      ; got : Sexp.t
      }
  | Unimplemented of
      { step : int
      ; opcode : string
      }
  | Uncaught_exception of { steps : int } (* and matched the trace up to here *)
  | Out_of_memory of { steps : int }
  | Exited of
      { steps : int
      ; code : int
      }
  | Unsupported_host_call of
      { step : int
      ; primitive : string
      }
  | Ran_off_end_of_trace of { steps : int }
  | Out_of_cycles of { steps : int }
  | Standalone_halted of { steps : int } (* ~standalone: run, not compared *)
[@@deriving sexp_of]

type t =
  { outcome : outcome
  ; module_slot : int option (* global slot of the main module *)
  ; cycles : int
  ; collections : int
  ; accu : int (* the accumulator when the core stopped *)
  ; output : string (* what the program wrote to stdout and stderr *)
  ; host_calls : int
  ; host_primitives : string list (* the primitives the host ran, each once, in order *)
  ; console : string list (* the console's rows of cells at the end, in memory order, trimmed *)
  ; read_word : int -> int
  ; globals : int
  ; heap : int (* when the core stopped *)
  ; sp : int
  ; host_reserved : int
  }

(* The memory to simulate: block RAM, or caches in front of a backing memory
   that answers after [latency] cycles. *)
type memory =
  | Bram
  | Cached of
      { code_index_bits : int
      ; data_index_bits : int
      ; latency : int
      }

let run
  ?(max_cycles = 1_000_000)
  ?(layout = Layout.bram)
  ?semispace_words
  ?(memory = Bram)
  ?environment
  ?(keyboard = "")
  ?files
  ?system
  ?firmware
  ?(standalone = false)
  ?(interrupts = [])
  ?sd
  ~byte
  ~trace
  ()
  =
  let image =
    Static_answers.add
      ?environment
      ?files
      (Image.create ~layout ?firmware:(Option.map firmware ~f:Bytecode_exe.read) (Bytecode_exe.read byte))
  in
  (* The program's own code; the firmware's (run where ocamlrund runs a C
     primitive) is after it, and its steps aren't compared: a C_CALL to it is
     one step, as in ocamlrund. *)
  let program_length =
    match image.firmware with
    | Some f -> f.code_start
    | None -> Array.length image.code
  in
  let in_firmware pc =
    match image.firmware with
    | Some f -> pc >= f.code_start && pc < f.code_end
    | None -> false
  in
  Host_calls.State.reset ();
  (* Steps outside the program are the runtime's own code: raise_unhandled_effect
     (ACC 0; RAISE), which the core does directly. *)
  let all_steps = Trace.read trace |> Array.of_list in
  let reference =
    Array.filter all_steps ~f:(fun (r : Trace.step) -> r.pc < program_length)
  in
  (* Code compiled at run time (caml_reify_bytecode) is elsewhere in
     ocamlrund than in the core: each fragment's offset (theirs - ours) is
     learnt from the first closure or code pointer into it compared, and
     their steps there are compared with ours. Their other steps outside
     the program are the runtime's own code. *)
  let code_length = program_length in
  let in_program pc = pc >= 0 && pc < code_length in
  (* (our start, theirs - ours) per fragment; ours are contiguous, so each
     runs to the next one's start. *)
  let offsets = ref [] in
  let ours their =
    List.find_map !offsets ~f:(fun (start, d) ->
      let pc = their - d in
      let next =
        List.fold !offsets ~init:layout.code_words ~f:(fun acc (s, _) ->
          if s > start && s < acc then s else acc)
      in
      if pc >= start && pc < next then Some pc else None)
  in
  let next_step = ref 0 in
  let skip_runtime () =
    while
      !next_step < Array.length all_steps
      && (let pc = all_steps.(!next_step).pc in
          (not (in_program pc)) && Option.is_none (ours pc))
    do
      Int.incr next_step
    done
  in
  let finished () =
    skip_runtime ();
    !next_step >= Array.length all_steps
  in
  let same_code their mine =
    their = mine
    || ((not (in_program their))
        && mine >= code_length
        &&
        match ours their with
        | Some pc when pc = mine -> true
        | _ ->
          (* A new fragment: its closure points at its start. *)
          offsets := (mine, their - mine) :: !offsets;
          true)
  in
  let machine_memory =
    match memory with
    | Bram -> Machine.Bram
    | Cached { code_index_bits; data_index_bits; latency = _ } ->
      Machine.Cached { code_index_bits; data_index_bits }
  in
  let sim =
    Sim.create
      ~config:Cyclesim.Config.trace_all
      (* The keyboard's pins are extra inputs, not Machine.I's. *)
      ~circuit_config:{ Circuit.Config.default with port_checks = Relaxed }
      (fun (i : _ Machine.I.t) ->
        (* The machine with the board's I/O registers, as on the board. *)
        let io_rdata = Signal.wire 32 in
        let interrupt = Signal.wire 1 in
        let o =
          Machine.create
            ~layout
            ?semispace_words
            ~memory:machine_memory
            { i with io_rdata; interrupt = Signal.(i.interrupt |: interrupt) }
        in
        let io =
          Io.create
            ~clock:i.clock
            ~clear:i.clear
            o.core
            { ps2_clk = Signal.input "ps2_clk" 1
            ; ps2_data = Signal.input "ps2_data" 1
          ; sd_miso = Signal.input "sd_miso" 1
          ; sd_card_detect = Signal.gnd
          ; eth = { crs_dv = Signal.gnd; rxd = Signal.zero 2; rx_er = Signal.gnd }
          ; stdio_set = Signal.gnd
          ; stdio_value = Signal.gnd
          ; inject_valid = Signal.gnd
          ; inject_byte = Signal.zero 8
          ; boot_ms = Signal.zero 32
          ; switches = Signal.zero 16
          ; buttons = Signal.zero 5
          }
        in
        Signal.(io_rdata <== io.rdata);
        Signal.(interrupt <== io.interrupt);
        { O.machine = o; sd_sck = io.sd_sck; sd_mosi = io.sd_mosi; sd_cs_n = io.sd_cs_n })
  in
  let lookup name = Option.value_exn (Cyclesim.lookup_mem_by_name sim name) in
  let to_bits v = Bits.of_int ~width:32 (v land Layout.mask32) in
  let mem_get m address = Bits.to_int (Cyclesim.Memory.to_bits m ~address) in
  let mem_set m address v = Cyclesim.Memory.of_bits m ~address (to_bits v) in
  (* [read_word] and [write_word]: data memory as the core sees it. With
     caches, a word lives in the data cache if its line is there (and maybe
     dirty), else in the backing memory; writes go to both. *)
  let read_word, write_word, write_code, service_backing =
    match memory with
    | Bram ->
      let code_mem = lookup "code"
      and data_mem = lookup "data" in
      Array.iteri image.code ~f:(fun address v -> mem_set code_mem address v);
      List.iter image.data ~f:(fun (address, v) -> mem_set data_mem address v);
      mem_get data_mem, mem_set data_mem, mem_set code_mem, fun () -> ()
    | Cached { data_index_bits; latency; _ } ->
      (* Sparse: the address space is 17M words. *)
      let backing = Hashtbl.create (module Int) in
      let get a = Option.value (Hashtbl.find backing a) ~default:0 in
      let set a v = Hashtbl.set backing ~key:a ~data:(v land Layout.mask32) in
      Array.iteri image.code ~f:(fun pc v -> set (Memory.code_base_word + pc) v);
      List.iter image.data ~f:(fun (address, v) -> set address v);
      let data = lookup "dcache_data"
      and tags = lookup "dcache_tag" in
      let tag_bits = Layout.data_bits - Cache.offset_bits - data_index_bits in
      let slots = Cache.line_words lsl data_index_bits in
      let cached address =
        let line = (address lsr Cache.offset_bits) land ((1 lsl data_index_bits) - 1) in
        let entry = mem_get tags line in
        if entry lsr tag_bits = 1
           && entry land ((1 lsl tag_bits) - 1)
              = address lsr (Cache.offset_bits + data_index_bits)
        then Some (address land (slots - 1))
        else None
      in
      let o = (Cyclesim.outputs sim).machine in
      let read address =
        if Bits.to_bool !(o.pending_we) && Bits.to_int !(o.pending_addr) = address
        then Bits.to_int !(o.pending_data)
        else (
        match cached address with
        | Some slot -> mem_get data slot
        | None -> get address)
      in
      let write address v =
        set address v;
        Option.iter (cached address) ~f:(fun slot -> mem_set data slot v)
      in
      (* The backing memory: accept a request [latency] cycles after it
         appears, and answer a read [latency] cycles after that. *)
      let i = Cyclesim.inputs sim
      and o = (Cyclesim.outputs sim).machine in
      let state = ref `Idle in
      let service () =
        i.mem_ready := Bits.gnd;
        i.mem_rvalid := Bits.gnd;
        match !state with
        | `Idle -> if Bits.to_bool !(o.mem_valid) then state := `Accepting latency
        | `Accepting n when n > 0 -> state := `Accepting (n - 1)
        | `Accepting _ ->
          i.mem_ready := Bits.vdd;
          let word = Cache.line_words * Bits.to_int !(o.mem_addr) in
          if Bits.to_bool !(o.mem_we)
          then (
            let d = !(o.mem_wdata) in
            for n = 0 to Cache.line_words - 1 do
              set (word + n) (Bits.to_int (Bits.select d ((32 * n) + 31) (32 * n)))
            done;
            state := `Idle)
          else state := `Responding (latency, word)
        | `Responding (n, word) when n > 0 -> state := `Responding (n - 1, word)
        | `Responding (_, word) ->
          i.mem_rvalid := Bits.vdd;
          i.mem_rdata
          := Bits.concat_lsb (List.init Cache.line_words ~f:(fun n -> to_bits (get (word + n))));
          state := `Idle
      in
      (* Code: the same, for the code cache. *)
      let code_data = lookup "ccache_data"
      and code_tags = lookup "ccache_tag" in
      let code_index_bits =
        match memory with
        | Cached { code_index_bits; _ } -> code_index_bits
        | Bram -> assert false
      in
      let code_tag_bits = Layout.code_bits - Cache.offset_bits - code_index_bits in
      let write_code address v =
        set (Memory.code_base_word + address) v;
        let line = (address lsr Cache.offset_bits) land ((1 lsl code_index_bits) - 1) in
        let entry = mem_get code_tags line in
        if entry lsr code_tag_bits = 1
           && entry land ((1 lsl code_tag_bits) - 1)
              = address lsr (Cache.offset_bits + code_index_bits)
        then mem_set code_data (address land ((Cache.line_words lsl code_index_bits) - 1)) v
      in
      read, write, write_code, service
  in
  let i = Cyclesim.inputs sim in
  let o = (Cyclesim.outputs sim).machine.core in
  (* The keyboard: [keyboard] typed as PS/2 frames (scan code set 2, each
     key's make code then F0 and the code again), a bit every 32 cycles. *)
  let ps2_clk = Cyclesim.in_port sim "ps2_clk"
  and ps2_data = Cyclesim.in_port sim "ps2_data" in
  let ps2_levels =
    let code c =
      match c with
      | '\n' -> 0x5A
      | '\b' -> 0x66
      | ' ' -> 0x29
      | c ->
        (match List.find Line_editor.keys ~f:(fun (_, p, _) -> Char.equal p c) with
         | Some (k, _, _) -> k
         | None -> failwith (Printf.sprintf "lockstep keyboard: no key for %C" c))
    in
    let frame b =
      let bits = List.init 8 ~f:(fun n -> (b lsr n) land 1 = 1) in
      let parity = not (List.count bits ~f:Fn.id % 2 = 1) in
      (* Each bit: data set, clock high then low, 16 cycles each. *)
      List.concat_map ((false :: bits) @ [ parity; true ]) ~f:(fun d ->
        List.init 16 ~f:(fun _ -> true, d) @ List.init 16 ~f:(fun _ -> false, d))
      @ List.init 200 ~f:(fun _ -> true, true)
    in
    (* '\001' is a pause of 500,000 cycles (10 ms); other control characters
       Ctrl and a letter ('\003' Ctrl-C), but '\n', '\b' and '\t' their keys;
       shifted characters with Shift. *)
    String.to_list keyboard
    |> List.concat_map ~f:(fun c ->
      if Char.equal c '\001'
      then List.init 500_000 ~f:(fun _ -> true, true)
      else
        List.concat_map
          ~f:frame
          (let n = Char.to_int c in
           if n >= 2 && n <= 26 && not (List.mem [ 8; 9; 10 ] n ~equal:Int.equal)
           then (
             let k = code (Char.of_int_exn (n + 0x60)) in
             [ 0x14; k; 0xF0; k; 0xF0; 0x14 ])
           else (
             match List.find Line_editor.keys ~f:(fun (_, p, _) -> Char.equal p c) with
             | Some (k, _, _) -> [ k; 0xF0; k ]
             | None ->
               (match List.find Line_editor.keys ~f:(fun (_, _, s) -> Char.equal s c) with
                | Some (k, _, _) -> [ 0x12; k; 0xF0; k; 0xF0; 0x12 ]
                | None -> failwith (Printf.sprintf "lockstep keyboard: no key for %C" c)))))
    |> Queue.of_list
  in
  (* An SD card: [sd ~sck ~mosi ~cs_n] each cycle gives its data out. *)
  let sd_miso = Cyclesim.in_port sim "sd_miso" in
  sd_miso := Bits.vdd;
  let sd_pins = Cyclesim.outputs sim in
  let cycle () =
    Option.iter sd ~f:(fun sd ->
      sd_miso
      := Bits.of_bool
           (sd
              ~sck:(Bits.to_bool !(sd_pins.sd_sck))
              ~mosi:(Bits.to_bool !(sd_pins.sd_mosi))
              ~cs_n:(Bits.to_bool !(sd_pins.sd_cs_n))));
    service_backing ();
    (match Queue.dequeue ps2_levels with
     | Some (c, d) ->
       ps2_clk := Bits.of_bool c;
       ps2_data := Bits.of_bool d
     | None ->
       ps2_clk := Bits.vdd;
       ps2_data := Bits.vdd);
    Cyclesim.cycle sim
  in
  i.init_sp := to_bits (Layout.stack_top layout);
  i.init_heap := to_bits image.heap;
  i.init_env := to_bits image.env;
  i.init_globals := to_bits image.globals;
  i.init_pc := to_bits image.start_pc;
  (* Standalone: no host. The run isn't compared with the trace (a
     primitive without a host raises where the reference returns). *)
  i.standalone := Bits.of_bool standalone;
  i.start := Bits.vdd;
  cycle ();
  i.start := Bits.gnd;
  let get s = Bits.to_int !s in
  let output = Buffer.create 64 in
  let host_calls = ref 0 in
  let host_primitives = ref [] in
  let host_output =
    { Host_calls.write = (fun ~fd:_ s -> Buffer.add_string output s); flush = (fun ~fd:_ -> ()) }
  in
  let memory =
    { Host_calls.read_word; write_word; write_code }
  in
  (* Run the C primitive the core is waiting on, then let it continue. *)
  let host_call () =
    Int.incr host_calls;
    (* The firmware may not call the host: standalone there is none. *)
    if in_firmware (get o.pc)
    then
      failwith
        (Printf.sprintf
           "the firmware called the host (%s) at pc %d"
           (Option.value
              (Host_calls.primitive_name ~call:(get o.call) image (get o.pc))
              ~default:"?")
           (get o.pc));
    (match Host_calls.primitive_name ~call:(get o.call) image (get o.pc) with
     | Some name when not (List.mem !host_primitives name ~equal:String.equal) ->
       host_primitives := name :: !host_primitives
     | _ -> ());
    let result, heap =
      Host_calls.handle
        ~call:(get o.call)
        ~opcode:(get o.opcode)
        ?environment
        ?system
        ~image
        ~memory
        ~output:host_output
        ~globals:(get o.globals)
        ~collections:(get o.collections)
        ~pc:(get o.pc)
        ~accu:(get o.accu)
        ~sp:(get o.sp)
        ~heap:(get o.heap)
        ~reserved:(get o.host_reserved)
        ()
    in
    match result with
    | Exit code -> Some code
    | Collect ->
      i.host_collect := Bits.vdd;
      cycle ();
      i.host_collect := Bits.gnd;
      None
    | Return _ | Raise _ | Retry _ | Set_globals _ ->
      let value, signal =
        match result with
        | Return v -> v, i.host_continue
        | Raise exn -> exn, i.host_raise
        | Retry words -> words, i.host_retry
        | Set_globals globals ->
          i.host_result := to_bits globals;
          i.host_set_globals := Bits.vdd;
          cycle ();
          i.host_set_globals := Bits.gnd;
          Layout.val_unit, i.host_continue
        | Exit _ | Collect -> assert false
      in
      i.host_result := to_bits value;
      i.host_heap := to_bits heap;
      signal := Bits.vdd;
      cycle ();
      signal := Bits.gnd;
      None
  in
  (* Describe a core value the way ocamlrund does. *)
  let describe v : Trace.Value.t =
    if Layout.is_int v
    then Long (Layout.int_of_value v)
    else if Layout.is_code_pointer v
    then Code (Layout.pc_of_code_pointer v)
    else (
      let word = Layout.word_of_pointer v in
      if word < 1 || word >= layout.data_words
      then Other (Printf.sprintf "pointer 0x%x outside data memory" v)
      else (
        let h = read_word (word - 1) in
        let tag = Layout.header_tag h
        and size = Layout.header_size h in
        if tag = Layout.closure_tag
        then Closure { size; code = Layout.pc_of_code_pointer (read_word word) }
        else if tag = Layout.custom_tag
                || (tag = 0 && size = 6 && read_word word = Layout.custom_bigarray_view)
        then (* a bigarray view is a scanned block here (its parent) *) Custom
        else if tag = 254
        then Float_array
        else if tag = Layout.double_tag
        then (
          let bits =
            let lo = Int64.of_int (read_word word)
            and hi = Int64.of_int (read_word (word + 1)) in
            Int64.(lo lor shift_left hi 32)
          in
          Float (Printf.sprintf "%g" (Int64.float_of_bits bits)))
        else if tag = Layout.string_tag
        then (
          let s = Heap.string_of_block ~read_word word in
          String
            { length = String.length s
            ; prefix =
                String.map (String.prefix s 31) ~f:(fun c ->
                  if Char.is_print c then c else '?')
            })
        else Block { tag; size }))
  in
  (* A stack handle (Val_ptr of a stack record) is an address on both
     sides, so only check that ocamlrund's is one too: an integer. *)
  let is_stack_handle v =
    v land 3 = 1
    &&
    let word = Layout.word_of_pointer v in
    word = Layout.main_record layout
    || List.exists
         (List.init layout.fiber_slots ~f:(Layout.fiber_record layout))
         ~f:(Int.equal word)
  in
  let stack_handle_matches (expected : Trace.Value.t) v =
    is_stack_handle v
    &&
    match expected with
    | Long _ -> true
    | _ -> false
  in
  (* Weak arrays and ephemerons are abstract blocks (tag 251) in the runtime;
     here they are ordinary blocks (tag 0) of the same size, holding their
     contents strongly, so that the collector follows them. *)
  let weak_block_matches (expected : Trace.Value.t) (got : Trace.Value.t) =
    match expected, got with
    | Other s, Block { tag = 0; size } ->
      String.is_prefix s ~prefix:(Printf.sprintf "abstract[s%d]" size)
    | _ -> false
  in
  let check step (r : Trace.step) =
    let instruction = r.instruction in
    let mismatch what expected got =
      Some (Mismatch { step; instruction; what; expected; got })
    in
    let value what (expected : Trace.Value.t) v =
      let got = describe v in
      if Trace.Value.equal expected got
         || (match expected, got with
             | Closure { size; code }, Closure { size = size'; code = code' } ->
               size = size' && same_code code code'
             | Code their, Code mine -> same_code their mine
             | _ -> false)
         || stack_handle_matches expected v
         || weak_block_matches expected got
      then None
      else mismatch what (Trace.Value.sexp_of_t expected) (Trace.Value.sexp_of_t got)
    in
    let pc = get o.pc in
    let sp = get o.sp in
    let opcode_name =
      Option.value_map
        (Opcode.of_int (if pc < Array.length image.code then image.code.(pc) else -1))
        ~default:"?"
        ~f:Opcode.to_string
    in
    let checks =
      [ (fun () ->
          if pc = r.pc || Option.equal Int.equal (ours r.pc) (Some pc)
          then None
          else mismatch "pc" (Int.sexp_of_t r.pc) (Int.sexp_of_t pc))
      ; (fun () ->
          let name = Trace.opcode_name r in
          if String.equal name opcode_name || not (in_program pc)
          then None
          else mismatch "opcode" (String.sexp_of_t name) (String.sexp_of_t opcode_name))
      ]
      @
      match r.values with
      | None -> []
      | Some r ->
        [ (fun () -> value "accu" r.accu (get o.accu))
        ; (fun () -> value "env" r.env (get o.env))
        ; (fun () ->
            let depth = get o.stack_high - sp in
            if depth = r.depth
            then None
            else mismatch "stack depth" (Int.sexp_of_t r.depth) (Int.sexp_of_t depth))
        ]
        @ List.mapi r.stack ~f:(fun n expected () ->
          value (Printf.sprintf "stack[%d]" (n + 1)) expected (read_word (sp + n)))
    in
    List.find_map checks ~f:(fun f -> f ())
  in
  (* Ctrl-C at each of [interrupts] (cycles). *)
  let rec loop ~cycles ~steps =
    i.interrupt := Bits.of_bool (List.mem interrupts cycles ~equal:Int.equal);
    if get o.host_call = 1
    then (
      match host_call () with
      | None -> loop ~cycles:(cycles + 1) ~steps
      | Some code -> cycles, Exited { steps; code }
      | exception Host_calls.Unsupported primitive ->
        cycles, Unsupported_host_call { step = steps; primitive })
    else if get o.unimplemented = 1
    then (
      let opcode =
        Option.value_map (Opcode.of_int (get o.opcode)) ~default:"?" ~f:Opcode.to_string
      in
      (* For a C call, name the primitive rather than the instruction. *)
      let opcode =
        match
          match Opcode.of_int (get o.opcode) with
          | Some (C_CALL1 | C_CALL2 | C_CALL3 | C_CALL4 | C_CALL5 | C_CALLN) ->
            Host_calls.primitive_name ~call:(get o.call) image (get o.pc)
          | _ -> None
        with
        | Some name -> opcode ^ " " ^ name
        | None -> opcode
      in
      cycles, Unimplemented { step = steps; opcode })
    else if get o.out_of_memory = 1
    then cycles, Out_of_memory { steps }
    else if get o.uncaught = 1
    then
      ( cycles
      , if finished ()
        then Uncaught_exception { steps }
        else
          Mismatch
            { step = steps
            ; instruction = "uncaught exception"
            ; what = "number of instructions"
            ; expected = Int.sexp_of_t (Array.length reference)
            ; got = Int.sexp_of_t steps
            } )
    else if get o.halted = 1 && standalone
    then cycles, Standalone_halted { steps }
    else if get o.halted = 1
    then
      ( cycles
      , if finished ()
        then Matched { steps }
        else
          Mismatch
            { step = steps
            ; instruction = "STOP"
            ; what = "number of instructions"
            ; expected = Int.sexp_of_t (Array.length reference)
            ; got = Int.sexp_of_t steps
            } )
    else if cycles >= max_cycles
    then cycles, Out_of_cycles { steps }
    else if get o.at_instruction = 1 && in_firmware (get o.pc)
    then (
      cycle ();
      loop ~cycles:(cycles + 1) ~steps)
    else if get o.at_instruction = 1 && standalone
    then (
      cycle ();
      loop ~cycles:(cycles + 1) ~steps:(steps + 1))
    else if get o.at_instruction = 1
    then
      if finished ()
      then cycles, Ran_off_end_of_trace { steps }
      else (
        match check (steps + 1) all_steps.(!next_step) with
        | Some failure -> cycles, failure
        | None ->
          Int.incr next_step;
          cycle ();
          loop ~cycles:(cycles + 1) ~steps:(steps + 1))
    else (
      cycle ();
      loop ~cycles:(cycles + 1) ~steps)
  in
  let cycles, outcome = loop ~cycles:0 ~steps:0 in
  (* The main module is the last thing a program stores in a global. *)
  let module_slot =
    Array.to_list reference
    |> List.filter_map ~f:(fun (r : Trace.step) ->
      match String.lsplit2 r.instruction ~on:' ' with
      | Some ("SETGLOBAL", n) -> Some (Int.of_string n)
      | _ -> None)
    |> List.last
  in
  { outcome
  ; module_slot
  ; cycles
  ; collections = get o.collections
  ; accu = get o.accu
  ; output = Buffer.contents output
  ; host_calls = !host_calls
  ; host_primitives = List.rev !host_primitives
  ; console =
      (match Cyclesim.lookup_mem_by_name sim "console_cells" with
       | None -> []
       | Some m ->
         List.init Console.rows ~f:(fun r ->
           String.init Console.columns ~f:(fun c ->
             match mem_get m ((r * Console.columns) + c) land 0xFF with
             | 0 -> ' '
             | v -> Char.of_int_exn v)
           |> String.rstrip)
         |> List.filter ~f:(fun l -> not (String.is_empty l)))
  ; read_word
  ; globals = get o.globals
  ; heap = get o.heap
  ; sp = get o.sp
  ; host_reserved = get o.host_reserved
  }
;;

(* The main module's global block, as the program left it. *)
let main_module t ?depth () =
  Heap.global ~read_word:t.read_word ~globals:t.globals ?depth (Option.value_exn t.module_slot)
;;

(* Global slot [n], as the program left it. *)
let global t ?depth n = Heap.global ~read_word:t.read_word ~globals:t.globals ?depth n
