(* Run a bytecode executable on the simulated core and check it, instruction by
   instruction, against ocamlrund's trace of the same executable.

   At the start of every instruction the core raises [at_instruction]. At that
   point its pc, accumulator, environment, stack depth and stack contents must
   match the corresponding step of the trace. Values are compared by shape
   (an integer, or a block's tag and size), since the core is 32-bit and
   ocamlrund is 64-bit. *)

open! Base
open Hardcaml
open Zinc_fpga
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
  | Ran_off_end_of_trace of { steps : int }
  | Out_of_cycles of { steps : int }
[@@deriving sexp_of]

(* A value read back from the core's memory, for printing results. *)
type value =
  | Int of int
  | Block of
      { tag : int
      ; fields : value list
      }
  | Pointer of int (* not followed further *)
[@@deriving sexp_of]

type t =
  { outcome : outcome
  ; cycles : int
  ; read_word : int -> int
  ; globals : int
  }

let run ?(max_cycles = 1_000_000) ~byte ~trace () =
  let image = Image.create (Bytecode_exe.read byte) in
  let reference = Array.of_list (Trace.read trace) in
  let sim = Sim.create ~config:Cyclesim.Config.trace_all Core.create in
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
  (* Describe a core value the way ocamlrund does. *)
  let describe v : Trace.Value.t =
    if Layout.is_int v
    then Long (Layout.int_of_value v)
    else (
      let word = Layout.word_of_pointer v in
      if word < 1 || word >= Layout.data_words
      then Other (Printf.sprintf "pointer 0x%x outside data memory" v)
      else (
        let h = read_word (word - 1) in
        Block { tag = Layout.header_tag h; size = Layout.header_size h }))
  in
  let check step (r : Trace.step) =
    let instruction = r.instruction in
    let mismatch what expected got =
      Some (Mismatch { step; instruction; what; expected; got })
    in
    let value what (expected : Trace.Value.t) v =
      let got = describe v in
      if Trace.Value.equal expected got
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
      ; (fun () -> value "accu" r.accu (get o.accu))
      ; (fun () -> value "env" r.env (get o.env))
      ; (fun () ->
          let depth = Layout.stack_top - sp in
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
    if get o.unimplemented = 1
    then (
      let opcode =
        Option.value_map (Opcode.of_int (get o.opcode)) ~default:"?" ~f:Opcode.to_string
      in
      cycles, Unimplemented { step = steps; opcode })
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
  { outcome; cycles; read_word; globals = image.globals }
;;

(* Read a value from the core's memory, following pointers [depth] levels. *)
let rec read t ?(depth = 3) v =
  if Layout.is_int v
  then Int (Layout.int_of_value v)
  else if depth = 0
  then Pointer v
  else (
    let word = Layout.word_of_pointer v in
    let h = t.read_word (word - 1) in
    Block
      { tag = Layout.header_tag h
      ; fields =
          List.init (Layout.header_size h) ~f:(fun n ->
            read t ~depth:(depth - 1) (t.read_word (word + n)))
      })
;;

(* Global slot [n], as the program left it. *)
let global t ?depth n =
  read t ?depth (t.read_word (Layout.word_of_pointer t.globals + n))
;;
