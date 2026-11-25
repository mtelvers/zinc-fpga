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
module Sim = Cyclesim.With_interface (Core.I) (Core.O)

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
[@@deriving sexp_of]

type t =
  { outcome : outcome
  ; module_slot : int option (* global slot of the main module *)
  ; cycles : int
  ; collections : int
  ; accu : int (* the accumulator when the core stopped *)
  ; output : string (* what the program wrote to stdout and stderr *)
  ; host_calls : int
  ; read_word : int -> int
  ; globals : int
  }

let run ?(max_cycles = 1_000_000) ?semispace_words ?environment ~byte ~trace () =
  let image = Image.create (Bytecode_exe.read byte) in
  (* Steps outside the program are the runtime's own code: raise_unhandled_effect
     (ACC 0; RAISE), which the core does directly. *)
  let reference =
    Trace.read trace
    |> List.filter ~f:(fun (r : Trace.step) -> r.pc < Array.length image.code)
    |> Array.of_list
  in
  let sim = Sim.create ~config:Cyclesim.Config.trace_all (Core.create ?semispace_words) in
  let memory name = Option.value_exn (Cyclesim.lookup_mem_by_name sim name) in
  let code_mem = memory "code" in
  let data_mem = memory "data" in
  let to_bits v = Bits.of_int ~width:32 (v land Layout.mask32) in
  Array.iteri image.code ~f:(fun address v ->
    Cyclesim.Memory.of_bits code_mem ~address (to_bits v));
  List.iter image.data ~f:(fun (address, v) ->
    Cyclesim.Memory.of_bits data_mem ~address (to_bits v));
  let read_word address = Bits.to_int (Cyclesim.Memory.to_bits data_mem ~address) in
  let i = Cyclesim.inputs sim in
  let o = Cyclesim.outputs sim in
  i.init_sp := to_bits Layout.stack_top;
  i.init_heap := to_bits image.heap;
  i.init_env := to_bits image.env;
  i.init_globals := to_bits image.globals;
  i.start := Bits.vdd;
  Cyclesim.cycle sim;
  i.start := Bits.gnd;
  let get s = Bits.to_int !s in
  let output = Buffer.create 64 in
  let host_calls = ref 0 in
  let host_output =
    { Host_calls.write = (fun ~fd:_ s -> Buffer.add_string output s); flush = (fun ~fd:_ -> ()) }
  in
  let memory =
    { Host_calls.read_word
    ; write_word =
        (fun address v -> Cyclesim.Memory.of_bits data_mem ~address (to_bits v))
    }
  in
  (* Run the C primitive the core is waiting on, then let it continue. *)
  let host_call () =
    Int.incr host_calls;
    let result, heap =
      Host_calls.handle
        ?environment
        ~image
        ~memory
        ~output:host_output
        ~globals:(get o.globals)
        ~pc:(get o.pc)
        ~accu:(get o.accu)
        ~sp:(get o.sp)
        ~heap:(get o.heap)
        ~reserved:(get o.host_reserved)
        ()
    in
    match result with
    | Exit code -> Some code
    | Return _ | Raise _ | Retry _ ->
      let value, signal =
        match result with
        | Return v -> v, i.host_continue
        | Raise exn -> exn, i.host_raise
        | Retry words -> words, i.host_retry
        | Exit _ -> assert false
      in
      i.host_result := to_bits value;
      i.host_heap := to_bits heap;
      signal := Bits.vdd;
      Cyclesim.cycle sim;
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
      if word < 1 || word >= Layout.data_words
      then Other (Printf.sprintf "pointer 0x%x outside data memory" v)
      else (
        let h = read_word (word - 1) in
        let tag = Layout.header_tag h
        and size = Layout.header_size h in
        if tag = Layout.closure_tag
        then Closure { size; code = Layout.pc_of_code_pointer (read_word word) }
        else if tag = Layout.custom_tag
        then Custom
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
    word = Layout.main_record
    || List.exists (List.init Layout.fiber_slots ~f:Layout.fiber_record) ~f:(Int.equal word)
  in
  let stack_handle_matches (expected : Trace.Value.t) v =
    is_stack_handle v
    &&
    match expected with
    | Long _ -> true
    | _ -> false
  in
  let check step (r : Trace.step) =
    let instruction = r.instruction in
    let mismatch what expected got =
      Some (Mismatch { step; instruction; what; expected; got })
    in
    let value what (expected : Trace.Value.t) v =
      let got = describe v in
      if Trace.Value.equal expected got || stack_handle_matches expected v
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
          if pc = r.pc then None else mismatch "pc" (Int.sexp_of_t r.pc) (Int.sexp_of_t pc))
      ; (fun () ->
          let name = Trace.opcode_name r in
          if String.equal name opcode_name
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
  let rec loop ~cycles ~steps =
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
        match List.Assoc.find image.primitive_at (get o.pc) ~equal:Int.equal with
        | Some name -> opcode ^ " " ^ name
        | None -> opcode
      in
      cycles, Unimplemented { step = steps; opcode })
    else if get o.out_of_memory = 1
    then cycles, Out_of_memory { steps }
    else if get o.uncaught = 1
    then
      ( cycles
      , if steps = Array.length reference
        then Uncaught_exception { steps }
        else
          Mismatch
            { step = steps
            ; instruction = "uncaught exception"
            ; what = "number of instructions"
            ; expected = Int.sexp_of_t (Array.length reference)
            ; got = Int.sexp_of_t steps
            } )
    else if get o.halted = 1
    then
      ( cycles
      , if steps = Array.length reference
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
    else if get o.at_instruction = 1
    then
      if steps >= Array.length reference
      then cycles, Ran_off_end_of_trace { steps }
      else (
        match check (steps + 1) reference.(steps) with
        | Some failure -> cycles, failure
        | None ->
          Cyclesim.cycle sim;
          loop ~cycles:(cycles + 1) ~steps:(steps + 1))
    else (
      Cyclesim.cycle sim;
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
  ; read_word
  ; globals = get o.globals
  }
;;

(* The main module's global block, as the program left it. *)
let main_module t ?depth () =
  Heap.global ~read_word:t.read_word ~globals:t.globals ?depth (Option.value_exn t.module_slot)
;;

(* Global slot [n], as the program left it. *)
let global t ?depth n = Heap.global ~read_word:t.read_word ~globals:t.globals ?depth n
