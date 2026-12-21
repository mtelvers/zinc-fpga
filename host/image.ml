(* A memory image for the ZINC core: the bytecode for code memory, plus the
   initial contents of data memory (atoms and the global data) laid out as in
   [Zinc_fpga.Layout]. This does on the host what ocamlrun's loader does at
   startup, in particular unmarshalling the DATA section into the heap. *)

open! Base
open Zinc_isa
module Obj = Stdlib.Obj

type firmware =
  { code_start : int (* its code, then its entries' stubs: [code_start, code_end) *)
  ; code_end : int
  ; slot : int (* the global slot of its table of entry points *)
  ; stubs : int (* the first entry's stub *)
  }

type t =
  { code : int array (* with C_CALL operands renumbered, see [Primitive] *)
  ; primitive_at : (int * string) list (* pc of each C_CALL -> primitive name *)
  ; data : (int * int) list (* (word address, 32-bit word) *)
  ; heap : int (* first free heap word *)
  ; globals : int (* value: pointer to the global data block *)
  ; env : int (* value: initial environment, Atom(0) *)
  ; layout : Layout.t
  ; primitives : string array
    (* the PRIM section: C_CALL operands index it (with firmware, the
       program's then the firmware's) *)
  ; exe : Bytecode_exe.t (* with firmware, its SYMB section shifted *)
  ; start_pc : int (* where execution starts: the firmware's initialisation, or 0 *)
  ; firmware : firmware option
  }

(* Pack bytes into little-endian 32-bit words. *)
let words_of_bytes (b : string) =
  Array.init (String.length b / 4) ~f:(fun i -> Bytecode_exe.le32 b (4 * i))
;;

(* An OCaml string as a 32-bit block body: the bytes, padded so that the last
   byte of the block holds (block bytes - 1 - length). *)
let string_body s =
  let len = String.length s in
  let wosize = (len + 4) / 4 in
  let bytes = Bytes.make (wosize * 4) '\000' in
  Bytes.From_string.blit ~src:s ~src_pos:0 ~dst:bytes ~dst_pos:0 ~len;
  Bytes.set bytes ((wosize * 4) - 1) (Char.of_int_exn ((wosize * 4) - 1 - len));
  words_of_bytes (Bytes.to_string bytes)
;;

(* Walk the code instruction by instruction, renumbering C_CALL operands from
   the executable's PRIM table to [Primitive.id]. *)
(* What a C_CALL to the program's primitive [index] becomes: a primitive
   the firmware implements, when the image has firmware; else the core's,
   or the host's. *)
let primitive_id ~(layout : Layout.t) ?(firmware = false) primitives index =
  let name = primitives.(index) in
  match if firmware then Primitive.Firmware.id name else None with
  | Some id -> id
  | None ->
    (* Static answers need the layout's static area (see Static_answers). *)
    let needs_static =
      Option.is_some (Primitive.Static.id name)
      || List.mem Primitive.Static.also_needed_by name ~equal:String.equal
    in
    let id = if needs_static && layout.static_words = 0 then None else Primitive.id_of_name name in
    Option.value id ~default:(Primitive.host_base + index)
;;
(* Walk the code instruction by instruction: C_CALL operands (indices into
   the PRIM table, plus [prim_offset]) become [Primitive] ids; global
   indices pass through [global]. *)
let relocate ~(layout : Layout.t) ?(firmware = false) ?(prim_offset = 0) ?(global = Fn.id) code primitives =
  let code = Array.copy code in
  let found = ref [] in
  let remap ~pc ~at =
    let index = code.(at) + prim_offset in
    found := (pc, primitives.(index)) :: !found;
    code.(at) <- primitive_id ~layout ~firmware primitives index
  in
  let rec walk pc =
    if pc < Array.length code
    then (
      let op =
        match Opcode.of_int code.(pc) with
        | Some op -> op
        | None -> failwith (Printf.sprintf "image: bad opcode %d at %d" code.(pc) pc)
      in
      let length =
        match Opcode.shape op with
        | Primitive ->
          remap ~pc ~at:(pc + 1);
          2
        | Uint_Primitive ->
          remap ~pc ~at:(pc + 2);
          3
        | Switch ->
          let n = code.(pc + 1) in
          2 + (n land 0xFFFF) + (n lsr 16)
        | Closurerec -> 3 + code.(pc + 1)
        | Getglobal | Setglobal | Getglobal_Uint ->
          code.(pc + 1) <- global code.(pc + 1);
          1 + Option.value_exn (Opcode.operand_words op)
        | _ -> 1 + Option.value_exn (Opcode.operand_words op)
      in
      walk (pc + length))
  in
  walk 0;
  code, List.rev !found
;;

let renumber_primitives ~layout ?firmware code primitives =
  relocate ~layout ?firmware code primitives
;;

(* The SYMB section (Symtable's {cnt; tbl}, tbl a map from global names to
   indices): the number of predefined globals (the exceptions, shared), and
   the section with every other index shifted by [shift]. *)
let symb_predefined symb =
  let v : Obj.t = Stdlib.Marshal.from_string symb 0 in
  let rec count (t : Obj.t) =
    if Obj.is_int t
    then 0
    else
      (if Obj.tag (Obj.field t 1) = 1 then 1 else 0)
      + count (Obj.field t 0)
      + count (Obj.field t 3)
  in
  count (Obj.field v 1)
;;

(* A predefined exception's global index, by name (e.g. "Failure"). *)
let symb_predefined_index symb name =
  let v : Obj.t = Stdlib.Marshal.from_string symb 0 in
  let rec find (t : Obj.t) =
    if Obj.is_int t
    then None
    else (
      let key = Obj.field t 1 in
      if Obj.tag key = 1 && String.equal (Obj.obj (Obj.field key 0) : string) name
      then Some (Obj.obj (Obj.field t 2) : int)
      else Option.first_some (find (Obj.field t 0)) (find (Obj.field t 3)))
  in
  find (Obj.field v 1)
;;

let symb_shift symb ~predefined ~shift =
  let v : Obj.t = Stdlib.Marshal.from_string symb 0 in
  let rec walk (t : Obj.t) =
    if not (Obj.is_int t)
    then (
      let d : int = Obj.obj (Obj.field t 2) in
      if d >= predefined then Obj.set_field t 2 (Obj.repr (d + shift));
      walk (Obj.field t 0);
      walk (Obj.field t 3))
  in
  walk (Obj.field v 1);
  Obj.set_field v 0 (Obj.repr ((Obj.obj (Obj.field v 0) : int) + shift));
  Stdlib.Marshal.to_string v []
;;
(* An entry's stub, where the core jumps from a C_CALL to it (Core:
   firmware_call) with its [n] arguments on the stack and the return address
   (past the C_CALL) in accu. Make the return frame (PUSH_RETADDR takes env
   and extra_args, still the caller's, and the return address is put in),
   copy the arguments above it, move it below them, and apply entry [k] of
   the table in global [slot] (whose RETURN then pops the arguments and the
   frame, as the C_CALL would have). *)
let stub ~slot ~k ~n =
  let op o = Opcode.to_int o in
  let frame = [ op PUSH; op PUSH_RETADDR; 0; op ACC; 3; op ASSIGN; 0 ] in
  (* The frame (0 .. 2), the return address (3), the arguments (4 ..). *)
  let copy_args = List.concat (List.init n ~f:(fun _ -> [ op ACC; n + 3; op PUSH ])) in
  (* Copies (0 .. n-1), the frame (n .. n+2), the return address, the
     arguments. The frame goes to the bottom, the copies above it. *)
  let move_frame =
    List.concat_map [ 2; 1; 0 ] ~f:(fun j -> [ op ACC; n + j; op ASSIGN; (2 * n) + 1 + j ])
  in
  let move_args = List.concat (List.init n ~f:(fun i -> [ op ACC; i; op ASSIGN; n + 1 + i ])) in
  frame
  @ copy_args
  @ move_frame
  @ move_args
  @ [ op POP; n + 1; op GETGLOBALFIELD; slot; k; op APPLY; n ]
;;

(* With [firmware] (a bytecode executable, see firmware/), in a layout with
   a static area: its code after the program's, run first up to its
   registering its table of entry points, which becomes a branch to
   SETGLOBAL of the table's slot and a branch to the program's start; then
   its entries' stubs (see [stub]); one global data block, the predefined exceptions (shared), the
   firmware's globals, a slot for its table of entry points, then the
   program's, shifted (in its code and its SYMB section too, so that the
   toplevel numbers new globals after all of them). In the firmware's code,
   its calls to caml_fresh_oo_id (its exceptions) constants below zero, so that
   the program's object ids are as without the firmware. *)
let create ?(layout = Layout.bram) ?firmware (exe : Bytecode_exe.t) =
  let firmware = if layout.static_words > 0 then firmware else None in
  let data = ref [] in
  let heap = ref Layout.heap_start in
  let store word v = data := (word, v land Layout.mask32) :: !data in
  (* Allocate a block and return its value (pointer to field 0). *)
  let alloc ~tag ~size =
    let h = !heap in
    store h (Layout.header ~size ~tag);
    heap := h + 1 + size;
    if !heap > Layout.heap_start + Layout.semispace_words layout
    then failwith "image: global data doesn't fit in a semispace";
    h + 1
  in
  for i = 0 to 255 do
    store (Layout.atom_base + i) (Layout.header ~size:0 ~tag:i)
  done;
  store Layout.dls_word Layout.val_unit;
  store Layout.named_values_word (Layout.val_int 0);
  store Layout.host_root_word (Layout.val_int 0);
  (* Stack records: the main stack's is in use and has no parent; the fiber
     slots are free. *)
  let record r ~live =
    List.iter [ 0; 1; 2 ] ~f:(fun n -> store (r + n) Layout.val_unit);
    store (r + Layout.record_parent) 1;
    store (r + Layout.record_sp) r;
    store (r + Layout.record_live) live
  in
  record (Layout.main_record layout) ~live:1;
  for k = 0 to layout.fiber_slots - 1 do
    record (Layout.fiber_record layout k) ~live:0
  done;
  (* Values already copied, so that sharing (and any cycles) are preserved. *)
  let seen = ref [] in
  let rec copy (o : Obj.t) =
    if Obj.is_int o
    then (
      let n : int = Obj.obj o in
      if n < Layout.min_int31 || n > Layout.max_int31
      then failwith (Printf.sprintf "image: integer %d doesn't fit in 31 bits" n);
      Layout.val_int n)
    else (
      match List.Assoc.find !seen o ~equal:phys_equal with
      | Some v -> v
      | None ->
        let tag = Obj.tag o in
        if tag = Obj.string_tag
        then (
          let body = string_body (Obj.obj o : string) in
          let w = alloc ~tag ~size:(Array.length body) in
          Array.iteri body ~f:(fun i x -> store (w + i) x);
          remember o w)
        else if tag = Obj.double_array_tag
        then (
          (* Flat doubles: two words each on 32-bit, low word first. *)
          let n = Obj.size o in
          let w = alloc ~tag ~size:(2 * n) in
          for i = 0 to n - 1 do
            let bits = Int64.bits_of_float (Obj.double_field o i) in
            store (w + (2 * i)) (Int64.to_int_trunc bits);
            store (w + (2 * i) + 1) (Int64.to_int_trunc (Int64.shift_right_logical bits 32))
          done;
          remember o w)
        else if tag = Obj.double_tag
        then (
          let bits = Int64.bits_of_float (Obj.obj o : float) in
          let w = alloc ~tag ~size:2 in
          store w (Int64.to_int_trunc bits);
          store (w + 1) (Int64.to_int_trunc (Int64.shift_right_logical bits 32));
          remember o w)
        else if tag = Obj.custom_tag
        then (
          (* Recognise the boxed integers by their custom operations. *)
          let same_ops (example : Obj.t) = phys_equal (Obj.field o 0) (Obj.field example 0) in
          let words =
            if same_ops (Obj.repr 0L)
            then (
              let n : int64 = Obj.obj o in
              [ Layout.custom_int64
              ; Int64.to_int_trunc n
              ; Int64.to_int_trunc (Int64.shift_right_logical n 32)
              ])
            else if same_ops (Obj.repr 0l)
            then [ Layout.custom_int32; Int32.to_int_trunc (Obj.obj o : int32) ]
            else if same_ops (Obj.repr 0n)
            then [ Layout.custom_nativeint; Nativeint.to_int_trunc (Obj.obj o : nativeint) ]
            else failwith "image: unsupported custom block in global data"
          in
          let w = alloc ~tag ~size:(List.length words) in
          List.iteri words ~f:(fun i x -> store (w + i) x);
          remember o w)
        else if tag < Obj.no_scan_tag
        then (
          let size = Obj.size o in
          let w = alloc ~tag ~size in
          let v = remember o w in
          for i = 0 to size - 1 do
            store (w + i) (copy (Obj.field o i))
          done;
          v)
        else failwith (Printf.sprintf "image: unsupported block tag %d in global data" tag))
  and remember o w =
    let v = Layout.pointer ~word:w in
    seen := (o, v) :: !seen;
    v
  in
  let program_prims = Array.of_list (Bytecode_exe.primitives exe) in
  let globals, code, primitive_at, primitives, exe, start_pc, firmware_range =
    match firmware with
    | None ->
      let globals = copy (Bytecode_exe.data exe) in
      let code, primitive_at = renumber_primitives ~layout (Bytecode_exe.code exe) program_prims in
      globals, code, primitive_at, program_prims, exe, 0, None
    | Some (fw : Bytecode_exe.t) ->
      let symb = Bytecode_exe.section exe "SYMB" in
      let predefined = symb_predefined symb in
      let pdata : Obj.t = Bytecode_exe.data exe
      and fdata : Obj.t = Bytecode_exe.data fw in
      let fw_globals = Obj.size fdata - predefined in
      let slot = predefined + fw_globals in
      let shift = fw_globals + 1 in
      let merged =
        Array.init (Obj.size pdata + shift) ~f:(fun k ->
          if k < predefined
          then Obj.field pdata k
          else if k < slot
          then Obj.field fdata k
          else if k = slot
          then Obj.repr 0
          else Obj.field pdata (k - shift))
      in
      let globals = copy (Obj.repr merged) in
      let fw_prims = Array.of_list (Bytecode_exe.primitives fw) in
      let primitives = Array.append program_prims fw_prims in
      let pcode, pfound =
        relocate
          ~layout
          ~firmware:true
          ~global:(fun g -> if g >= predefined then g + shift else g)
          (Bytecode_exe.code exe)
          primitives
      in
      let fcode, ffound =
        relocate ~layout ~prim_offset:(Array.length program_prims) (Bytecode_exe.code fw) primitives
      in
      let start = Array.length pcode in
      (* After the firmware's code: SETGLOBAL of the slot, then a branch to
         the program's start. *)
      let tail = start + Array.length fcode in
      let fresh = ref 0 in
      let registered = ref false in
      let ffound =
        List.filter ffound ~f:(fun (pc, name) ->
          match name with
          | "zinc_firmware_register" ->
            (* The end of the firmware's initialisation: what follows (its
               Std_exit, flushing its channels) never runs. *)
            registered := true;
            fcode.(pc) <- Opcode.to_int BRANCH;
            fcode.(pc + 1) <- (tail - (start + pc + 1)) land 0xFFFF_FFFF;
            false
          | "caml_fresh_oo_id" ->
            Int.incr fresh;
            fcode.(pc) <- Opcode.to_int CONSTINT;
            fcode.(pc + 1) <- -(!fresh) land 0xFFFF_FFFF;
            false
          | _ -> true)
      in
      if not !registered then failwith "image: the firmware doesn't register its entries";
      let code =
        Array.concat
          [ pcode
          ; fcode
          ; [| Opcode.to_int SETGLOBAL; slot; Opcode.to_int BRANCH; -(tail + 3) land 0xFFFF_FFFF |]
          ]
      in
      let stride = 1 lsl Primitive.Firmware.stub_bits in
      let stubs = Int.round_up (Array.length code) ~to_multiple_of:stride in
      let code =
        Array.concat
          (code
           :: Array.create ~len:(stubs - Array.length code) (Opcode.to_int STOP)
           :: List.mapi Primitive.Firmware.entries ~f:(fun k (_, n) ->
             let s = Array.of_list (stub ~slot ~k ~n) in
             assert (Array.length s <= stride);
             Array.append s (Array.create ~len:(stride - Array.length s) (Opcode.to_int STOP))))
      in
      let exe =
        { exe with
          sections =
            List.map exe.sections ~f:(fun (n, d) ->
              if String.equal n "SYMB" then n, symb_shift symb ~predefined ~shift else n, d)
        }
      in
      ( globals
      , code
      , pfound @ List.map ffound ~f:(fun (pc, name) -> pc + start, name)
      , primitives
      , exe
      , start
      , Some { code_start = start; code_end = Array.length code; slot; stubs } )
  in
  if Array.length code > layout.code_words
  then
    failwith
      (Printf.sprintf
         "image: %d words of code don't fit in code memory (%d words)"
         (Array.length code)
         layout.code_words);
  { code
  ; primitive_at
  ; data = List.rev !data
  ; heap = !heap
  ; globals
  ; env = Layout.atom 0
  ; layout
  ; primitives
  ; exe
  ; start_pc
  ; firmware = firmware_range
  }
;;
