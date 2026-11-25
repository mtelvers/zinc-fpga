(* C primitives run on the host, for host calls (see [Zinc_fpga.Core]).

   The same code serves the simulated core (Lockstep) and the board (zinc),
   through [memory]. A primitive gets its arguments as 32-bit values and
   either returns a value, raises an OCaml exception, or asks to be run again
   with more heap reserved. It may allocate up to the reserved number of words
   at the heap pointer it is given.

   Representations, chosen to have the same shape as a 32-bit ocamlrun's:
   - a channel is a custom block [ custom_channel; fd ];
   - Int64 is a custom block [ custom_int64; low; high ], Int32 and Nativeint
     [ custom_int32 | custom_nativeint; n ];
   - a float is a 2-word double block, low word first; float arrays are flat.

   [caml_hash] and [caml_compare] are ports of runtime/hash.c and
   runtime/compare.c from OCaml 5.5.2: hash values decide Hashtbl's bucket
   order, so they must agree bit for bit. *)

open! Base
open Zinc_isa

type memory =
  { read_word : int -> int
  ; write_word : int -> int -> unit
  }

(* Where program output goes. *)
type output =
  { write : fd:int -> string -> unit
  ; flush : fd:int -> unit
  }

(* What the program sees of its environment. The checker passes what the
   reference ocamlrund saw, so that traces match; on the board it's ours. *)
type environment =
  { executable_name : string (* Sys.executable_name before /proc/self/exe *)
  ; proc_self_exe : string option
  ; getenv : (string * string) list
  }

let board_environment = { executable_name = "zinc"; proc_self_exe = None; getenv = [] }

exception Unsupported of string

type result =
  | Return of int
  | Raise of int (* an exception value *)
  | Retry of int (* run again with this many heap words reserved *)
  | Exit of int (* caml_sys_exit: the program is finished *)

exception Need of int

type call =
  { memory : memory
  ; start : int (* heap pointer when the call began *)
  ; mutable heap : int
  ; limit : int
  ; globals : int
  }

let alloc c ~tag fields =
  let size = List.length fields in
  if c.heap + 1 + size > c.limit then raise (Need (c.heap + 1 + size - c.start));
  let block = c.heap in
  c.memory.write_word block (Layout.header ~size ~tag);
  List.iteri fields ~f:(fun n v -> c.memory.write_word (block + 1 + n) (v land Layout.mask32));
  c.heap <- block + 1 + size;
  Layout.pointer ~word:(block + 1)
;;

let word_of = Layout.word_of_pointer
let field c v n = c.memory.read_word (word_of v + n)
let set_field c v n x = c.memory.write_word (word_of v + n) (x land Layout.mask32)
let header c v = c.memory.read_word (word_of v - 1)
let tag c v = Layout.header_tag (header c v)
let size c v = Layout.header_size (header c v)
let is_block v = not (Layout.is_int v || Layout.is_code_pointer v)
let int v = Layout.int_of_value v
let val_int = Layout.val_int
let unit = Layout.val_unit
let bool b = val_int (Bool.to_int b)
let double_array_tag = 254

(* Strings *)
let string_value c v = Heap.string_of_block ~read_word:c.memory.read_word (word_of v)
let string c s = alloc c ~tag:Layout.string_tag (Array.to_list (Image.string_body s))

let write_string c v s =
  Array.iteri (Image.string_body s) ~f:(fun n w -> c.memory.write_word (word_of v + n) w)
;;

(* Floats as boxed values. *)
let float c x =
  let bits = Int64.bits_of_float x in
  alloc
    c
    ~tag:Layout.double_tag
    [ Int64.to_int_trunc bits; Int64.to_int_trunc (Int64.shift_right_logical bits 32) ]
;;

(* Options and exceptions *)
let some c v = alloc c ~tag:0 [ v ]
let none = val_int 0

(* A predefined exception, from its global slot (ocamlc's predef numbering:
   6 is Not_found). *)
let predefined c slot = c.memory.read_word (word_of c.globals + slot)
let not_found c = predefined c 6
let division_by_zero c = predefined c 5

(* Failure msg: a block of the exception constructor (slot 2) and the
   message. *)
let failure c msg =
  let msg = string c msg in
  alloc c ~tag:0 [ predefined c 2; msg ]
;;

(* Invalid_argument msg: a block of the exception constructor (slot 3) and
   the message. *)
let invalid_argument c msg =
  let msg = string c msg in
  alloc c ~tag:0 [ predefined c 3; msg ]
;;

(* Boxed integers: Int64 [ id; low; high ], Int32 and Nativeint [ id; n ]. *)
let int64_value c v =
  let lo = Int64.of_int (field c v 1)
  and hi = Int64.of_int (field c v 2) in
  Int64.(lo lor shift_left hi 32)
;;

let int64 c n =
  alloc
    c
    ~tag:Layout.custom_tag
    [ Layout.custom_int64
    ; Int64.to_int_trunc n
    ; Int64.to_int_trunc (Int64.shift_right_logical n 32)
    ]
;;

(* A 32-bit boxed integer's word, sign-extended. *)
let int32_value c v =
  let n = field c v 1 in
  if n land 0x8000_0000 <> 0 then n - (1 lsl 32) else n
;;

let int32 c ~id n = alloc c ~tag:Layout.custom_tag [ id; n land Layout.mask32 ]

(* An intnat (32-bit) as an OCaml int on a 32-bit machine: Val_long keeps the
   low 31 bits. *)
let val_intnat n = val_int (Layout.int_of_value ((n lsl 1) lor 1))

(* Floats: double blocks, two words, low first. *)
let double_bits c ~word =
  let lo = Int64.of_int (c.memory.read_word word)
  and hi = Int64.of_int (c.memory.read_word (word + 1)) in
  Int64.(lo lor shift_left hi 32)
;;

let float_value c v = Int64.float_of_bits (double_bits c ~word:(word_of v))


(* caml_format_float: a C format such as "%g", "%.12g" or "%f". OCaml's
   Printf implements these conversions the same way. *)
let format_float fmt x = Printf.sprintf (Stdlib.Scanf.format_from_string fmt "%f") x

(* Channels *)
let channel c ~fd = alloc c ~tag:Layout.custom_tag [ Layout.custom_channel; val_int fd ]
let channel_fd c chan = int (field c chan 1)

(* caml_format_int: OCaml's format string (like "%d", "%5x", "%-3u") applied
   to an intnat, as a 32-bit C runtime would: unsigned conversions see the
   32-bit two's complement. *)
let format_int fmt n =
  let conversion = fmt.[String.length fmt - 1] in
  let n =
    match conversion with
    | 'u' | 'x' | 'X' | 'o' -> n land Layout.mask32
    | _ -> n
  in
  let fmt =
    (* OCaml's Printf has no %u; for a non-negative value it is %d. *)
    if Char.equal conversion 'u'
    then String.prefix fmt (String.length fmt - 1) ^ "d"
    else fmt
  in
  Printf.sprintf (Stdlib.Scanf.format_from_string fmt "%d") n
;;

(* runtime/hash.c *)
module Hash = struct
  let u32 x = x land 0xFFFF_FFFF
  let rotl x n = u32 ((x lsl n) lor (x lsr (32 - n)))

  (* 32-bit multiplication. Only the low 32 bits matter, and OCaml's ints
     keep those exactly even when the full product would overflow. *)
  let mul x y = u32 (((x land 0xFFFF) * y) + (((x lsr 16) * y) lsl 16))

  let mix h d =
    let d = mul d 0xcc9e2d51 in
    let d = rotl d 15 in
    let d = mul d 0x1b873593 in
    let h = h lxor d in
    let h = rotl h 13 in
    u32 (mul h 5 + 0xe6546b64)
  ;;

  let final h =
    let h = h lxor (h lsr 16) in
    let h = mul h 0x85ebca6b in
    let h = h lxor (h lsr 13) in
    let h = mul h 0xc2b2ae35 in
    h lxor (h lsr 16)
  ;;

  let mix_double h bits =
    let hi = Int64.to_int_trunc (Int64.shift_right_logical bits 32) land 0xFFFF_FFFF
    and lo = Int64.to_int_trunc bits land 0xFFFF_FFFF in
    let hi, lo =
      if hi land 0x7FF0_0000 = 0x7FF0_0000 && lo lor (hi land 0xFFFFF) <> 0
      then 0x7FF0_0000, 1 (* all NaNs alike *)
      else if hi = 0x8000_0000 && lo = 0
      then 0, lo (* -0 is +0 *)
      else hi, lo
    in
    mix (mix h lo) hi
  ;;

  let mix_string h s =
    let len = String.length s in
    let byte i = Char.to_int s.[i] in
    let h = ref h in
    let i = ref 0 in
    while !i + 4 <= len do
      h
      := mix
           !h
           (byte !i
            lor (byte (!i + 1) lsl 8)
            lor (byte (!i + 2) lsl 16)
            lor (byte (!i + 3) lsl 24));
      i := !i + 4
    done;
    let rest = len land 3 in
    if rest > 0
    then (
      let w = ref 0 in
      if rest >= 3 then w := byte (!i + 2) lsl 16;
      if rest >= 2 then w := !w lor (byte (!i + 1) lsl 8);
      w := !w lor byte !i;
      h := mix !h !w);
    !h lxor u32 len
  ;;

  (* The header without its colour bits. *)
  let clean_header h = h land lnot 0x300

  let custom_hash c v =
    let id = field c v 0 in
    if id = Layout.custom_int64
    then (
      let x = int64_value c v in
      Some
        (u32 (Int64.to_int_trunc x) lxor u32 (Int64.to_int_trunc (Int64.shift_right_logical x 32))))
    else if id = Layout.custom_int32 || id = Layout.custom_nativeint
    then Some (u32 (field c v 1))
    else None
  ;;

  let hash c ~count ~limit ~seed obj =
    let queue_size = 256 in
    let sz = if limit < 0 || limit > queue_size then queue_size else limit in
    let queue = Array.create ~len:queue_size 0 in
    queue.(0) <- obj;
    let rd = ref 0
    and wr = ref 1
    and num = ref count
    and h = ref (u32 seed) in
    (* Copy fields into the queue, not exceeding [sz]. *)
    let enqueue_fields v ~from =
      let i = ref from in
      while !i < size c v && !wr < sz do
        queue.(!wr) <- field c v !i;
        Int.incr wr;
        Int.incr i
      done
    in
    let rec visit v =
      if not (is_block v)
      then (
        h := mix !h (u32 v);
        Int.decr num)
      else (
        let t = tag c v in
        if t = Layout.string_tag
        then (
          h := mix_string !h (string_value c v);
          Int.decr num)
        else if t = Layout.double_tag
        then (
          h := mix_double !h (double_bits c ~word:(word_of v));
          Int.decr num)
        else if t = double_array_tag
        then (
          let n = size c v / 2 in
          let i = ref 0 in
          while !i < n && !num > 0 do
            h := mix_double !h (double_bits c ~word:(word_of v + (2 * !i)));
            Int.decr num;
            Int.incr i
          done)
        else if t = 251 (* Abstract *)
        then ()
        else if t = Layout.infix_tag
        then (
          let offset = size c v * 4 in
          h := mix !h offset;
          visit (v - offset))
        else if t = 250 (* Forward *)
        then visit (field c v 0)
        else if t = 248 (* Object: Oid_val is Long_val(Field(v, 1)) *)
        then (
          h := mix !h (u32 (int (field c v 1)));
          Int.decr num)
        else if t = Layout.custom_tag
        then (
          match custom_hash c v with
          | Some n ->
            h := mix !h n;
            Int.decr num
          | None -> ())
        else if t = Layout.closure_tag
        then (
          let startenv = (field c v 1 land 0x00FF_FFFF) lsr 1 in
          h := mix !h (clean_header (header c v));
          for i = 0 to startenv - 1 do
            h := mix !h (u32 (field c v i));
            Int.decr num
          done;
          enqueue_fields v ~from:startenv)
        else (
          h := mix !h (clean_header (header c v));
          enqueue_fields v ~from:0))
    in
    while !rd < !wr && !num > 0 do
      let v = queue.(!rd) in
      Int.incr rd;
      visit v
    done;
    val_int (final !h land 0x3FFF_FFFF)
  ;;
end

(* runtime/compare.c. Returns <0, 0, >0, or [unordered] (NaN, when not
   [total]). *)
module Compare = struct
  let unordered = Int.min_value

  exception Result of int

  (* compare raises Invalid_argument with this message. *)
  exception Invalid of string

  let compare c ~total v1 v2 =
    let stack = Stack.create () in
    let rec go v1 v2 =
      if v1 = v2 && total
      then next ()
      else if not (is_block v1)
      then
        if v1 = v2
        then next ()
        else if not (is_block v2)
        then raise (Result (int v1 - int v2))
        else raise (Result (-1))
      else if not (is_block v2)
      then raise (Result 1)
      else (
        let t1 = tag c v1
        and t2 = tag c v2 in
        let norm t = if t = Layout.infix_tag then Layout.closure_tag else t in
        if norm t1 <> norm t2
        then raise (Result (norm t1 - norm t2))
        else if t1 = Layout.string_tag
        then (
          let s1 = string_value c v1
          and s2 = string_value c v2 in
          let n = Int.min (String.length s1) (String.length s2) in
          let r = String.compare (String.prefix s1 n) (String.prefix s2 n) in
          if r <> 0
          then raise (Result (if r < 0 then -1 else 1))
          else if String.length s1 <> String.length s2
          then raise (Result (String.length s1 - String.length s2))
          else next ())
        else if t1 = Layout.double_tag
        then (
          compare_floats (float_value c v1) (float_value c v2);
          next ())
        else if t1 = double_array_tag
        then (
          let n1 = size c v1 / 2
          and n2 = size c v2 / 2 in
          if n1 <> n2 then raise (Result (n1 - n2));
          for i = 0 to n1 - 1 do
            let f v = Int64.float_of_bits (double_bits c ~word:(word_of v + (2 * i))) in
            compare_floats (f v1) (f v2)
          done;
          next ())
        else if t1 = Layout.closure_tag || t1 = Layout.infix_tag
        then raise (Invalid "compare: functional value")
        else if t1 = Layout.custom_tag
        then (
          let id1 = field c v1 0
          and id2 = field c v2 0 in
          if id1 <> id2 then raise (Result (if id1 < id2 then -1 else 1));
          let r =
            if id1 = Layout.custom_int64
            then Int64.compare (int64_value c v1) (int64_value c v2)
            else if id1 = Layout.custom_int32 || id1 = Layout.custom_nativeint
            then Int.compare (int32_value c v1) (int32_value c v2)
            else raise (Unsupported "caml_compare: custom block")
          in
          if r <> 0 then raise (Result r) else next ())
        else (
          let s1 = size c v1
          and s2 = size c v2 in
          if s1 <> s2
          then raise (Result (s1 - s2))
          else if s1 = 0
          then next ()
          else (
            (* Remember fields 1 .. s1-1, carry on with field 0. *)
            if s1 > 1 then Stack.push stack (v1, v2, 1, s1);
            go (field c v1 0) (field c v2 0))))
    and compare_floats d1 d2 =
      if Float.( < ) d1 d2
      then raise (Result (-1))
      else if Float.( > ) d1 d2
      then raise (Result 1)
      else if Float.( <> ) d1 d2
      then
        if not total
        then raise (Result unordered)
        else if Float.( = ) d1 d1
        then raise (Result 1)
        else if Float.( = ) d2 d2
        then raise (Result (-1))
    and next () =
      match Stack.pop stack with
      | None -> raise (Result 0)
      | Some (a, b, i, n) ->
        if i + 1 < n then Stack.push stack (a, b, i + 1, n);
        go (field c a i) (field c b i)
    in
    try go v1 v2 with
    | Result r -> r
  ;;
end

(* Float functions with C's semantics (OCaml's Float uses the same libm). *)
let float_unary = function
  | "caml_sqrt_float" -> Some Stdlib.Float.sqrt
  | "caml_exp_float" -> Some Stdlib.Float.exp
  | "caml_log_float" -> Some Stdlib.Float.log
  | "caml_log10_float" -> Some Stdlib.Float.log10
  | "caml_log2_float" -> Some Stdlib.Float.log2
  | "caml_exp2_float" -> Some Stdlib.Float.exp2
  | "caml_expm1_float" -> Some Stdlib.Float.expm1
  | "caml_log1p_float" -> Some Stdlib.Float.log1p
  | "caml_sin_float" -> Some Stdlib.Float.sin
  | "caml_cos_float" -> Some Stdlib.Float.cos
  | "caml_tan_float" -> Some Stdlib.Float.tan
  | "caml_asin_float" -> Some Stdlib.Float.asin
  | "caml_acos_float" -> Some Stdlib.Float.acos
  | "caml_atan_float" -> Some Stdlib.Float.atan
  | "caml_sinh_float" -> Some Stdlib.Float.sinh
  | "caml_cosh_float" -> Some Stdlib.Float.cosh
  | "caml_tanh_float" -> Some Stdlib.Float.tanh
  | "caml_ceil_float" -> Some Stdlib.Float.ceil
  | "caml_floor_float" -> Some Stdlib.Float.floor
  | "caml_trunc_float" -> Some Stdlib.Float.trunc
  | "caml_round_float" -> Some Stdlib.Float.round
  | "caml_cbrt_float" -> Some Stdlib.Float.cbrt
  | "caml_abs_float" -> Some Stdlib.Float.abs
  | _ -> None
;;

let float_binary = function
  | "caml_atan2_float" -> Some Stdlib.Float.atan2
  | "caml_power_float" -> Some Stdlib.Float.pow
  | "caml_fmod_float" -> Some Stdlib.Float.rem
  | "caml_hypot_float" -> Some Stdlib.Float.hypot
  | "caml_copysign_float" -> Some Stdlib.Float.copy_sign
  | "caml_nextafter_float" -> Some Stdlib.Float.next_after
  | _ -> None
;;

(* Boxed integers: [caml_int64_add], [caml_int32_div], ... Values are
   Int64.t, wrapped to 32 bits for Int32 and Nativeint. *)
type boxed_kind =
  | I32
  | I64
  | Native

let boxed_op name =
  let kinds = [ "caml_int32_", I32; "caml_int64_", I64; "caml_nativeint_", Native ] in
  List.find_map kinds ~f:(fun (prefix, kind) ->
    Option.map (String.chop_prefix name ~prefix) ~f:(fun op -> kind, op))
;;

let boxed c ~kind op args =
  let arg n = List.nth_exn args n in
  let wrap x =
    match kind with
    | I64 -> x
    | I32 | Native -> Int64.of_int32 (Int64.to_int32_trunc x)
  in
  let value v =
    match kind with
    | I64 -> int64_value c v
    | I32 | Native -> Int64.of_int (int32_value c v)
  in
  let box x =
    match kind with
    | I64 -> int64 c x
    | I32 -> int32 c ~id:Layout.custom_int32 (Int64.to_int_trunc x)
    | Native -> int32 c ~id:Layout.custom_nativeint (Int64.to_int_trunc x)
  in
  let bits = if (match kind with I64 -> true | _ -> false) then 64 else 32 in
  let a () = value (arg 0) in
  let b () = value (arg 1) in
  let shift f = Return (box (wrap (f (a ()) (int (arg 1) land (bits - 1))))) in
  let divide f =
    if Int64.equal (b ()) 0L
    then Raise (division_by_zero c)
    else Return (box (wrap (f (a ()) (b ()))))
  in
  match op with
  | "add" -> Return (box (wrap Int64.(a () + b ())))
  | "sub" -> Return (box (wrap Int64.(a () - b ())))
  | "mul" -> Return (box (wrap Int64.(a () * b ())))
  | "div" -> divide Int64.( / )
  | "mod" -> divide Int64.rem
  | "and" -> Return (box Int64.(a () land b ()))
  | "or" -> Return (box Int64.(a () lor b ()))
  | "xor" -> Return (box Int64.(a () lxor b ()))
  | "neg" -> Return (box (wrap (Int64.neg (a ()))))
  | "shift_left" -> shift Int64.shift_left
  | "shift_right" -> shift Int64.shift_right
  | "shift_right_unsigned" ->
    let mask = if bits = 64 then (-1L) else 0xFFFF_FFFFL in
    shift (fun x n -> Int64.shift_right_logical (Int64.( land ) x mask) n)
  | "of_int" -> Return (box (wrap (Int64.of_int (int (arg 0)))))
  | "to_int" -> Return (val_intnat (Int64.to_int_trunc (a ())))
  | "of_float" -> Return (box (wrap (Int64.of_float (float_value c (arg 0)))))
  | "to_float" -> Return (float c (Int64.to_float (a ())))
  | "compare" -> Return (val_int (Int64.compare (a ()) (b ())))
  | "of_int32" | "of_nativeint" -> Return (box (wrap (Int64.of_int (int32_value c (arg 0)))))
  | "to_int32" | "to_nativeint" ->
    Return (int32 c ~id:(if String.equal op "to_int32" then Layout.custom_int32 else Layout.custom_nativeint) (Int64.to_int_trunc (a ())))
  | "bits_of_float" ->
    (match kind with
     | I64 -> Return (box (Int64.bits_of_float (float_value c (arg 0))))
     | I32 | Native ->
       Return (box (Int64.of_int32 (Int32.bits_of_float (float_value c (arg 0))))))
  | "float_of_bits" ->
    (match kind with
     | I64 -> Return (float c (Int64.float_of_bits (a ())))
     | I32 | Native -> Return (float c (Int32.float_of_bits (Int64.to_int32_trunc (a ())))))
  | "format" ->
    let fmt = string_value c (arg 0) in
    let x = value (arg 1) in
    let conversion = fmt.[String.length fmt - 1] in
    let x =
      match conversion, kind with
      | ('u' | 'x' | 'X' | 'o'), (I32 | Native) -> Int64.(x land 0xFFFF_FFFFL)
      | _ -> x
    in
    let fmt =
      String.prefix fmt (String.length fmt - 1)
      ^ (if Char.equal conversion 'u' then "L" ^ "u" else "L" ^ String.of_char conversion)
    in
    let fmt = String.substr_replace_all fmt ~pattern:"Lu" ~with_:"Lu" in
    Return (string c (Printf.sprintf (Stdlib.Scanf.format_from_string fmt "%Ld") x))
  | "of_string" ->
    (match
       match kind with
       | I64 -> Stdlib.Int64.of_string_opt (string_value c (arg 0))
       | I32 -> Option.map (Stdlib.Int32.of_string_opt (string_value c (arg 0))) ~f:Int64.of_int32
       | Native ->
         Option.map (Stdlib.Int32.of_string_opt (string_value c (arg 0))) ~f:Int64.of_int32
     with
     | Some x -> Return (box x)
     | None ->
       let prefix = match kind with I64 -> "Int64" | I32 -> "Int32" | Native -> "Nativeint" in
       Raise (failure c (prefix ^ ".of_string")))
  | _ -> raise (Unsupported ("caml_" ^ op))
;;

let run ~(output : output) ~environment c name (args : int list) =
  let arg n = List.nth_exn args n in
  let iarg n = int (arg n) in
  let return v = Return v in
  let compare_with ~total f =
    match Compare.compare c ~total (arg 0) (arg 1) with
    | r -> return (f r)
    | exception Compare.Invalid msg -> Raise (invalid_argument c msg)
  in
  match name with
  | "caml_register_named_value" -> return unit
  (* Channels and output *)
  | "caml_ml_open_descriptor_in" | "caml_ml_open_descriptor_out" ->
    return (channel c ~fd:(iarg 0))
  | "caml_ml_out_channels_list" ->
    (* stdout and stderr, so flush_all makes as many calls as ocamlrun's. *)
    let cons hd tl = alloc c ~tag:0 [ hd; tl ] in
    let stderr = channel c ~fd:2 in
    let stdout = channel c ~fd:1 in
    return (cons stdout (cons stderr (val_int 0)))
  | "caml_ml_flush" ->
    output.flush ~fd:(channel_fd c (arg 0));
    return unit
  | "caml_ml_output" | "caml_ml_output_bytes" ->
    let s = string_value c (arg 1) in
    output.write ~fd:(channel_fd c (arg 0)) (String.sub s ~pos:(iarg 2) ~len:(iarg 3));
    return unit
  | "caml_ml_output_char" ->
    output.write
      ~fd:(channel_fd c (arg 0))
      (String.of_char (Char.of_int_exn (iarg 1 land 0xFF)));
    return unit
  (* Strings and bytes *)
  | "caml_ml_string_length" | "caml_ml_bytes_length" ->
    return (val_int (String.length (string_value c (arg 0))))
  | "caml_create_bytes" -> return (string c (String.make (iarg 0) '\000'))
  | "caml_string_of_bytes" | "caml_bytes_of_string" ->
    return (string c (string_value c (arg 0)))
  | "caml_blit_string" | "caml_blit_bytes" ->
    (* (src, src_pos, dst, dst_pos, len) *)
    let src = string_value c (arg 0) in
    let dst = Bytes.of_string (string_value c (arg 2)) in
    Bytes.From_string.blit ~src ~src_pos:(iarg 1) ~dst ~dst_pos:(iarg 3) ~len:(iarg 4);
    write_string c (arg 2) (Bytes.to_string dst);
    return unit
  | "caml_string_get" | "caml_bytes_get" ->
    let str = string_value c (arg 0)
    and i = iarg 1 in
    if i < 0 || i >= String.length str
    then Raise (invalid_argument c "index out of bounds")
    else return (val_int (Char.to_int str.[i]))
  | "caml_bytes_set" ->
    let b = Bytes.of_string (string_value c (arg 0))
    and i = iarg 1 in
    if i < 0 || i >= Bytes.length b
    then Raise (invalid_argument c "index out of bounds")
    else (
      Bytes.set b i (Char.of_int_exn (iarg 2 land 0xFF));
      write_string c (arg 0) (Bytes.to_string b);
      return unit)
  | "caml_fill_bytes" ->
    (* (bytes, ofs, len, char) *)
    let b = Bytes.of_string (string_value c (arg 0)) in
    Bytes.fill b ~pos:(iarg 1) ~len:(iarg 2) (Char.of_int_exn (iarg 3 land 0xFF));
    write_string c (arg 0) (Bytes.to_string b);
    return unit
  | "caml_format_int" -> return (string c (format_int (string_value c (arg 0)) (iarg 1)))
  (* Arrays (generic: float arrays are flat) and blocks *)
  | "caml_array_make" | "caml_make_vect" ->
    let n = iarg 0
    and init = arg 1 in
    if n = 0
    then return (Layout.atom 0)
    else if is_block init && tag c init = Layout.double_tag
    then (
      let lo = field c init 0
      and hi = field c init 1 in
      return
        (alloc c ~tag:double_array_tag (List.concat (List.init n ~f:(fun _ -> [ lo; hi ])))))
    else return (alloc c ~tag:0 (List.init n ~f:(fun _ -> init)))
  | "caml_array_get" | "caml_array_unsafe_get" | "caml_array_get_addr" ->
    let a = arg 0
    and i = iarg 1 in
    let length = if tag c a = double_array_tag then size c a / 2 else size c a in
    if (i < 0 || i >= length) && not (String.equal name "caml_array_unsafe_get")
    then Raise (invalid_argument c "index out of bounds")
    else if tag c a = double_array_tag
    then
      return (alloc c ~tag:Layout.double_tag [ field c a (2 * i); field c a ((2 * i) + 1) ])
    else return (field c a i)
  | "caml_array_set" | "caml_array_unsafe_set" | "caml_array_set_addr" ->
    let a = arg 0
    and i = iarg 1
    and v = arg 2 in
    let length = if tag c a = double_array_tag then size c a / 2 else size c a in
    if (i < 0 || i >= length) && not (String.equal name "caml_array_unsafe_set")
    then Raise (invalid_argument c "index out of bounds")
    else (
      if tag c a = double_array_tag
      then (
        set_field c a (2 * i) (field c v 0);
        set_field c a ((2 * i) + 1) (field c v 1))
      else set_field c a i v;
      return unit)
  (* Floats *)
  | "caml_floatarray_get" | "caml_floatarray_unsafe_get" ->
    let a = arg 0
    and i = iarg 1 in
    if (i < 0 || i >= size c a / 2) && String.equal name "caml_floatarray_get"
    then Raise (invalid_argument c "index out of bounds")
    else return (alloc c ~tag:Layout.double_tag [ field c a (2 * i); field c a ((2 * i) + 1) ])
  | "caml_floatarray_set" | "caml_floatarray_unsafe_set" ->
    let a = arg 0
    and i = iarg 1
    and v = arg 2 in
    if (i < 0 || i >= size c a / 2) && String.equal name "caml_floatarray_set"
    then Raise (invalid_argument c "index out of bounds")
    else (
      set_field c a (2 * i) (field c v 0);
      set_field c a ((2 * i) + 1) (field c v 1);
      return unit)
  | "caml_add_float" -> return (float c (Float.( + ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_sub_float" -> return (float c (Float.( - ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_mul_float" -> return (float c (Float.( * ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_div_float" -> return (float c (Float.( / ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_neg_float" -> return (float c (Float.neg (float_value c (arg 0))))
  | "caml_float_of_int" -> return (float c (Float.of_int (iarg 0)))
  | "caml_int_of_float" ->
    (* C's (intnat) cast, then Val_long: keep the low 31 bits. *)
    return (val_intnat (Float.to_int (float_value c (arg 0)) land Layout.mask32))
  | "caml_eq_float" -> return (bool (Float.( = ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_neq_float" -> return (bool (Float.( <> ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_lt_float" -> return (bool (Float.( < ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_le_float" -> return (bool (Float.( <= ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_gt_float" -> return (bool (Float.( > ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_ge_float" -> return (bool (Float.( >= ) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_format_float" -> return (string c (format_float (string_value c (arg 0)) (float_value c (arg 1))))
  | "caml_obj_dup" ->
    let v = arg 0 in
    let n = size c v in
    if n = 0 then return v else return (alloc c ~tag:(tag c v) (List.init n ~f:(field c v)))
  (* Single-domain atomics and domain-local storage *)
  | "caml_atomic_load_field" -> return (field c (arg 0) (iarg 1))
  | "caml_atomic_fetch_add_field" ->
    let old = field c (arg 0) (iarg 1) in
    set_field c (arg 0) (iarg 1) (val_int (int old + iarg 2));
    return old
  | "caml_atomic_cas_field" ->
    if field c (arg 0) (iarg 1) = arg 2
    then (
      set_field c (arg 0) (iarg 1) (arg 3);
      return (bool true))
    else return (bool false)
  | "caml_atomic_exchange_field" ->
    let old = field c (arg 0) (iarg 1) in
    set_field c (arg 0) (iarg 1) (arg 2);
    return old
  | "caml_domain_dls_get" -> return (c.memory.read_word Layout.dls_word)
  | "caml_domain_dls_set" ->
    c.memory.write_word Layout.dls_word (arg 0);
    return unit
  (* Comparison and hashing *)
  | "caml_compare" | "caml_string_compare" ->
    compare_with ~total:true (fun r -> val_int (if r < 0 then -1 else if r > 0 then 1 else 0))
  | "caml_equal" | "caml_string_equal" -> compare_with ~total:false (fun r -> bool (r = 0))
  | "caml_notequal" | "caml_string_notequal" ->
    compare_with ~total:false (fun r -> bool (r <> 0))
  | "caml_lessthan" | "caml_string_lessthan" ->
    compare_with ~total:false (fun r -> bool (r < 0 && r <> Compare.unordered))
  | "caml_lessequal" | "caml_string_lessequal" ->
    compare_with ~total:false (fun r -> bool (r <= 0 && r <> Compare.unordered))
  | "caml_greaterthan" | "caml_string_greaterthan" ->
    compare_with ~total:false (fun r -> bool (r > 0))
  | "caml_greaterequal" | "caml_string_greaterequal" ->
    compare_with ~total:false (fun r -> bool (r >= 0))
  | "caml_int_compare" -> return (val_int (Int.compare (iarg 0) (iarg 1)))
  | "caml_hash" -> return (Hash.hash c ~count:(iarg 0) ~limit:(iarg 1) ~seed:(iarg 2) (arg 3))
  (* Boxed integers *)
  | "caml_int64_float_of_bits" ->
    return (alloc c ~tag:Layout.double_tag [ field c (arg 0) 1; field c (arg 0) 2 ])
  | "caml_sys_exit" -> Exit (iarg 0)
  (* Boxed integers. Int32 and Nativeint are both 32-bit here. *)
  | _ when Option.is_some (boxed_op name) ->
    let kind, op = Option.value_exn (boxed_op name) in
    boxed c ~kind op args
  (* Floats *)
  | "caml_float_compare" ->
    return (val_int (Float.compare (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_classify_float" ->
    (* FP_normal, FP_subnormal, FP_zero, FP_infinite, FP_nan *)
    return
      (val_int
         (match Float.classify (float_value c (arg 0)) with
          | Normal -> 0
          | Subnormal -> 1
          | Zero -> 2
          | Infinite -> 3
          | Nan -> 4))
  | "caml_frexp_float" ->
    let m, e = Stdlib.frexp (float_value c (arg 0)) in
    let m = float c m in
    return (alloc c ~tag:0 [ m; val_int e ])
  | "caml_modf_float" ->
    let f, i = Stdlib.modf (float_value c (arg 0)) in
    let f = float c f in
    let i = float c i in
    return (alloc c ~tag:0 [ f; i ])
  | "caml_ldexp_float" -> return (float c (Stdlib.ldexp (float_value c (arg 0)) (iarg 1)))
  | _ when Option.is_some (float_unary name) ->
    return (float c (Option.value_exn (float_unary name) (float_value c (arg 0))))
  | _ when Option.is_some (float_binary name) ->
    return
      (float
         c
         (Option.value_exn (float_binary name) (float_value c (arg 0)) (float_value c (arg 1))))
  | "caml_float_of_string" ->
    (match Stdlib.float_of_string_opt (string_value c (arg 0)) with
     | Some x -> return (float c x)
     | None -> Raise (failure c "float_of_string"))
  | "caml_int_of_string" ->
    (* OCaml syntax (0x, 0o, 0b, _, sign), into 31 bits as on 32-bit;
       unsigned hex/octal/binary literals below 2^31 wrap, as in C. *)
    let str = string_value c (arg 0) in
    (match Stdlib.int_of_string_opt str with
     | Some n when n >= Layout.min_int31 && n <= Layout.max_int31 -> return (val_int n)
     | Some n
       when String.is_prefix (String.lstrip str) ~prefix:"0" && n > 0 && n < 1 lsl 31 ->
       return (val_int (Layout.int_of_value ((n lsl 1) lor 1)))
     | _ -> Raise (failure c "int_of_string"))
  (* Sys: we are 32-bit, little-endian, Unix, bytecode. *)
  | "caml_sys_executable_name" -> return (string c environment.executable_name)
  | "caml_sys_proc_self_exe" ->
    return
      (Option.value_map environment.proc_self_exe ~default:none ~f:(fun p ->
         some c (string c p)))
  | "caml_sys_getenv" ->
    (match
       List.Assoc.find environment.getenv (string_value c (arg 0)) ~equal:String.equal
     with
     | Some v -> return (string c v)
     | None -> Raise (not_found c))
  | "caml_sys_get_config" ->
    (* (os_type, word_size, big_endian) *)
    let os_type = string c "Unix" in
    return (alloc c ~tag:0 [ os_type; val_int 32; bool false ])
  | "caml_sys_const_backend_type" -> return (val_int 1) (* Bytecode *)
  | "caml_sys_const_big_endian" -> return (bool false)
  | "caml_sys_const_word_size" -> return (val_int 32)
  | "caml_sys_const_int_size" -> return (val_int 31)
  | "caml_sys_const_max_wosize" -> return (val_int ((1 lsl 22) - 1))
  | "caml_sys_const_ostype_unix" -> return (bool true)
  | "caml_sys_const_ostype_win32" | "caml_sys_const_ostype_cygwin" -> return (bool false)
  | "caml_sys_io_buffer_size" -> return (val_int 65536)
  | _ -> raise (Unsupported name)
;;

(* The arguments of the C call at [pc]: accu, then the stack from [sp]. *)
let arguments ~(image : Image.t) ~memory ~pc ~accu ~sp =
  let nargs =
    match Opcode.of_int image.code.(pc) with
    | Some C_CALL1 -> 1
    | Some C_CALL2 -> 2
    | Some C_CALL3 -> 3
    | Some C_CALL4 -> 4
    | Some C_CALL5 -> 5
    | Some C_CALLN -> image.code.(pc + 1)
    | _ -> failwith (Printf.sprintf "host call at pc %d: not a C_CALL" pc)
  in
  accu :: List.init (nargs - 1) ~f:(fun n -> memory.read_word (sp + n))
;;

(* Run the host call the core is waiting on. [reserved] is the number of heap
   words the core has reserved for it. Returns the result and the new heap
   pointer. *)
let handle
  ?(environment = board_environment)
  ~image
  ~memory
  ~output
  ~globals
  ~pc
  ~accu
  ~sp
  ~heap
  ~reserved
  ()
  =
  let name =
    match List.Assoc.find image.Image.primitive_at pc ~equal:Int.equal with
    | Some name -> name
    | None -> failwith (Printf.sprintf "host call at pc %d: no primitive recorded" pc)
  in
  let c = { memory; start = heap; heap; limit = heap + reserved; globals } in
  match run ~output ~environment c name (arguments ~image ~memory ~pc ~accu ~sp) with
  | result -> result, c.heap
  | exception Need words -> Retry words, heap
;;

(* The message for an uncaught exception, as runtime/printexc.c's
   caml_format_exception: the constructor's name and its int or string
   arguments ("_" for anything else). Match_failure, Assert_failure and
   Undefined_recursive_module (global slots 7, 10, 11) show their tuple. *)
let format_exception ~(memory : memory) ~globals exn =
  let c = { memory; start = 0; heap = 0; limit = 0; globals } in
  let name constructor = string_value c (field c constructor 0) in
  if tag c exn <> 0
  then name exn
  else (
    let constructor = field c exn 0 in
    let special = List.exists [ 7; 10; 11 ] ~f:(fun slot -> predefined c slot = constructor) in
    let bucket, start =
      let arg = field c exn 1 in
      if size c exn = 2 && special && is_block arg && tag c arg = 0 then arg, 0 else exn, 1
    in
    let args =
      List.init (size c bucket - start) ~f:(fun i ->
        let v = field c bucket (start + i) in
        if not (is_block v)
        then Int.to_string (int v)
        else if tag c v = Layout.string_tag
        then "\"" ^ string_value c v ^ "\""
        else "_")
    in
    name constructor ^ "(" ^ String.concat ~sep:", " args ^ ")")
;;
