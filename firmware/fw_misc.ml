(* Fallbacks without a host (Zinc_isa.Primitive.fallbacks) for primitives a
   program meets often: floats' exact functions (floor, ceil, trunc, round,
   fmod, modf, frexp, ldexp, copysign, nextafter, signbit), boxed integers
   to and from floats, bytes' and strings' 16-, 32- and 64-bit access and
   byte swaps, arrays of floats (the core leaves those to the host) and
   arrays' append and concat, and the Gc's statistics. As the C runtime's.

   A float's bits come from its bytes; a float from bits by the core's
   caml_int64_float_of_bits. A float array's elements are its bytes too. *)

(* {1 Floats' bits} *)

let byte (x : Obj.t) i = Char.code (String.unsafe_get (Obj.obj x : string) i)

let bits_at (block : Obj.t) at =
  let r = ref 0L in
  for i = 7 downto 0 do
    r := Int64.logor (Int64.shift_left !r 8) (Int64.of_int (byte block (at + i)))
  done;
  !r
;;

let bits (x : float) = bits_at (Obj.repr x) 0
let of_bits = Int64.float_of_bits
let exponent b = Int64.to_int (Int64.logand (Int64.shift_right_logical b 52) 0x7FFL)
let fraction b = Int64.logand b 0xF_FFFF_FFFF_FFFFL
let negative b = Int64.compare b 0L < 0
let is_nan x = x <> x
let signbit (x : float) : bool = negative (bits x)

(* {1 Exact functions} *)

let trunc (x : float) : float =
  let b = bits x in
  let e = exponent b in
  if e = 0x7FF || e >= 1075
  then x
  else if e < 1023
  then of_bits (Int64.logand b Int64.min_int)
  else of_bits (Int64.logand b (Int64.lognot (Int64.pred (Int64.shift_left 1L (1075 - e)))))
;;

let floor (x : float) : float =
  let t = trunc x in
  if t > x then t -. 1.0 else t
;;

let ceil (x : float) : float =
  let t = trunc x in
  if t < x then t +. 1.0 else t
;;

let copysign (x : float) (y : float) : float =
  if signbit y then -.abs_float x else abs_float x
;;

(* Half away from zero. *)
let round (x : float) : float =
  let t = trunc x in
  if abs_float (x -. t) >= 0.5 then t +. copysign 1.0 x else t
;;

let nextafter (x : float) (y : float) : float =
  if is_nan x || is_nan y
  then x +. y
  else if x = y
  then y
  else if x = 0.0
  then of_bits (if y > 0.0 then 1L else Int64.logor 1L Int64.min_int)
  else (
    let b = bits x in
    of_bits (if x < y = (x > 0.0) then Int64.succ b else Int64.pred b))
;;

let two54 = 18014398509481984.0

let rec frexp (x : float) : float * int =
  let b = bits x in
  let e = exponent b in
  if x = 0.0 || e = 0x7FF
  then x, 0
  else if e = 0
  then (
    let m, k = frexp (x *. two54) in
    m, k - 54)
  else
    ( of_bits (Int64.logor (Int64.logand b (Int64.lognot 0x7FF0_0000_0000_0000L)) 0x3FE0_0000_0000_0000L)
    , e - 1022 )
;;

(* |x| as m * 2^e, m an integer below 2^53 (a big number, Fw_float's). *)
let mantissa (x : float) =
  let b = bits x in
  let e = exponent b in
  let m = if e = 0 then fraction b else Int64.logor (fraction b) 0x10_0000_0000_0000L in
  let hi = Int64.to_int (Int64.shift_right_logical m 26)
  and lo = Int64.to_int (Int64.logand m 0x3FF_FFFFL) in
  let big = Fw_float.shift_left (Fw_float.of_int hi) 13 in
  let big = Fw_float.mul_add big 1 (lo lsr 13) in
  let big = Fw_float.mul_add (Fw_float.shift_left big 13) 1 (lo land 0x1FFF) in
  big, (if e = 0 then -1074 else e - 1075)
;;

let ldexp (x : float) (n : int) : float =
  if x = 0.0 || is_nan x || x = infinity || x = neg_infinity || n = 0
  then x
  else (
    let n = max (-5000) (min 5000 n) in
    let m, e = mantissa x in
    let r = Fw_float.round_to_float m ~t:(-(e + n)) ~sticky:false in
    if signbit x then -.r else r)
;;

(* {1 Boxed integers and floats} *)

(* Exactly, for |v| < 2^53; else rounded once. *)
let int64_to_float (v : int64) : float =
  if Int64.equal v Int64.min_int
  then -9223372036854775808.0
  else (
    let a = Int64.abs v in
    let r =
      if Int64.compare a 0x20_0000_0000_0000L < 0
      then
        (float_of_int (Int64.to_int (Int64.shift_right a 26)) *. 67108864.0)
        +. float_of_int (Int64.to_int (Int64.logand a 0x3FF_FFFFL))
      else (
        (* nine 7-bit chunks, most significant first *)
        let big = ref [||] in
        for k = 8 downto 0 do
          big
          := Fw_float.mul_add
               !big
               128
               (Int64.to_int (Int64.logand (Int64.shift_right_logical a (7 * k)) 0x7FL))
        done;
        Fw_float.round_to_float !big ~t:0 ~sticky:false)
    in
    if Int64.compare v 0L < 0 then -.r else r)
;;

(* Truncated, as x86's conversion: out of range or NaN, the least value. *)
let int64_of_float (x : float) : int64 =
  if is_nan x || x >= 9223372036854775808.0 || x < -9223372036854775808.0
  then Int64.min_int
  else (
    let b = bits x in
    let e = exponent b in
    if e < 1023
    then 0L
    else (
      let m = Int64.logor (fraction b) 0x10_0000_0000_0000L in
      let sh = e - 1075 in
      let v = if sh >= 0 then Int64.shift_left m sh else Int64.shift_right_logical m (-sh) in
      if negative b then Int64.neg v else v))
;;

let int32_of_float (x : float) : int32 =
  if is_nan x || x >= 2147483648.0 || x <= -2147483649.0
  then Int32.min_int
  else Int64.to_int32 (int64_of_float x)
;;

let int32_to_float (v : int32) : float = int64_to_float (Int64.of_int32 v)
let nativeint_of_float (x : float) : nativeint =
  if Sys.word_size = 32 then Nativeint.of_int32 (int32_of_float x) else Int64.to_nativeint (int64_of_float x)
;;
let nativeint_to_float (v : nativeint) : float = int64_to_float (Int64.of_nativeint v)

(* {2 fmod, modf} *)

(* x - n * y, n = trunc (x / y), exactly: |x| and |y| as integers times a
   power of two, the remainder of the larger by the smaller, bit by bit. *)
let fmod (x : float) (y : float) : float =
  if is_nan x || is_nan y || y = 0.0 || x = infinity || x = neg_infinity
  then nan
  else if y = infinity || y = neg_infinity || x = 0.0 || abs_float x < abs_float y
  then x
  else (
    let mx, ex = mantissa x
    and my, ey = mantissa y in
    let e0 = min ex ey in
    let a = Fw_float.shift_left mx (ex - e0)
    and b = Fw_float.shift_left my (ey - e0) in
    let rem = ref [||] in
    for i = Fw_float.bit_length a - 1 downto 0 do
      rem := Fw_float.shift_left !rem 1;
      if Fw_float.bit a i then rem := Fw_float.mul_add !rem 1 1;
      if Fw_float.compare_big !rem b >= 0 then rem := Fw_float.sub !rem b
    done;
    let r = Fw_float.round_to_float !rem ~t:(-e0) ~sticky:false in
    if signbit x then -.r else r)
;;

let modf (x : float) : float * float =
  if is_nan x
  then x, x
  else if x = infinity || x = neg_infinity
  then copysign 0.0 x, x
  else (
    let i = trunc x in
    copysign (x -. i) x, i)
;;

(* {1 Bytes and strings: 16-, 32- and 64-bit, little-endian} *)

let check len i n = if i < 0 || i > len - n then invalid_arg "index out of bounds"
let get (s : string) i = Char.code (String.unsafe_get s i)

let s16 (s : string) i =
  check (String.length s) i 2;
  get s i lor (get s (i + 1) lsl 8)
;;

let s32 (s : string) i : int32 =
  check (String.length s) i 4;
  Int32.logor
    (Int32.of_int (get s i lor (get s (i + 1) lsl 8) lor (get s (i + 2) lsl 16)))
    (Int32.shift_left (Int32.of_int (get s (i + 3))) 24)
;;

let s64 (s : string) i : int64 =
  check (String.length s) i 8;
  bits_at (Obj.repr s) i
;;

let b16 (b : Bytes.t) i = s16 (Bytes.unsafe_to_string b) i
let b32 (b : Bytes.t) i = s32 (Bytes.unsafe_to_string b) i
let b64 (b : Bytes.t) i = s64 (Bytes.unsafe_to_string b) i
let put (b : Bytes.t) i v = Bytes.unsafe_set b i (Char.unsafe_chr (v land 0xFF))

let set16 (b : Bytes.t) i (v : int) : unit =
  check (Bytes.length b) i 2;
  put b i v;
  put b (i + 1) (v lsr 8)
;;

let set32 (b : Bytes.t) i (v : int32) : unit =
  check (Bytes.length b) i 4;
  for k = 0 to 3 do
    put b (i + k) (Int32.to_int (Int32.shift_right_logical v (8 * k)))
  done
;;

let set64 (b : Bytes.t) i (v : int64) : unit =
  check (Bytes.length b) i 8;
  for k = 0 to 7 do
    put b (i + k) (Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * k)) 0xFFL))
  done
;;

let bswap16 (x : int) : int = ((x land 0xFF) lsl 8) lor ((x lsr 8) land 0xFF)

let int64_bswap (v : int64) : int64 =
  let r = ref 0L in
  for k = 0 to 7 do
    r
    := Int64.logor
         (Int64.shift_left !r 8)
         (Int64.logand (Int64.shift_right_logical v (8 * k)) 0xFFL)
  done;
  !r
;;

let int32_bswap (v : int32) : int32 =
  Int64.to_int32 (Int64.shift_right_logical (int64_bswap (Int64.of_int32 v)) 32)
;;

let nativeint_bswap (v : nativeint) : nativeint =
  if Sys.word_size = 32
  then Nativeint.of_int32 (int32_bswap (Nativeint.to_int32 v))
  else Int64.to_nativeint (int64_bswap (Int64.of_nativeint v))
;;

(* {1 Arrays} *)

let double_array_tag = 254
let double_tag = 253
let is_floats (a : Obj.t) = Obj.is_block a && Obj.tag a = double_array_tag
(* Obj.size is an array's length (VECTLENGTH): for floats, their number. *)
let length (a : Obj.t) = Obj.size a
let fget (a : Obj.t) i : float = of_bits (bits_at a (8 * i))

let fset (a : Obj.t) i (v : float) =
  let b = bits v in
  let raw : Bytes.t = Obj.obj a in
  for k = 0 to 7 do
    put raw ((8 * i) + k) (Int64.to_int (Int64.logand (Int64.shift_right_logical b (8 * k)) 0xFFL))
  done
;;

(* The core's (Array.create_float is caml_array_create_float, which isn't) *)
external floatarray_create : int -> float array = "caml_floatarray_create"

let floats n : Obj.t = Obj.repr (floatarray_create n)
let create_float (n : int) : Obj.t = floats n

(* An array of [n] of [init]'s kind. *)
let make_like (a : Obj.t) n : Obj.t =
  if is_floats a then floats n else Obj.repr (Array.make n (Obj.repr 0))
;;

let unsafe_get (a : Obj.t) i : Obj.t =
  if is_floats a then Obj.repr (fget a i) else Obj.field a i
;;

let unsafe_set (a : Obj.t) i (v : Obj.t) : unit =
  if is_floats a then fset a i (Obj.obj v) else Obj.set_field a i v
;;

let get a i =
  if i < 0 || i >= length a then invalid_arg "index out of bounds";
  unsafe_get a i
;;

let set a i v =
  if i < 0 || i >= length a then invalid_arg "index out of bounds";
  unsafe_set a i v
;;

let make (n : int) (init : Obj.t) : Obj.t =
  if n < 0 then invalid_arg "Array.make";
  if Obj.is_block init && Obj.tag init = double_tag
  then (
    let a = floats n in
    for i = 0 to n - 1 do
      fset a i (Obj.obj init)
    done;
    a)
  else Obj.repr (Array.make n init)
;;

let floatarray_make (n : int) (v : float) : Obj.t = make n (Obj.repr v)

let blit (src : Obj.t) (so : int) (dst : Obj.t) (d : int) (len : int) : unit =
  if so < d
  then
    for k = len - 1 downto 0 do
      unsafe_set dst (d + k) (unsafe_get src (so + k))
    done
  else
    for k = 0 to len - 1 do
      unsafe_set dst (d + k) (unsafe_get src (so + k))
    done
;;

let sub (a : Obj.t) (ofs : int) (len : int) : Obj.t =
  let r = make_like a len in
  blit a ofs r 0 len;
  r
;;

let fill (a : Obj.t) (ofs : int) (len : int) (v : Obj.t) : unit =
  for k = ofs to ofs + len - 1 do
    unsafe_set a k v
  done
;;

let append (a : Obj.t) (b : Obj.t) : Obj.t =
  let la = length a
  and lb = length b in
  let r = make_like (if la > 0 then a else b) (la + lb) in
  blit a 0 r 0 la;
  blit b 0 r la lb;
  r
;;

let concat (l : Obj.t list) : Obj.t =
  let total = List.fold_left (fun n a -> n + length a) 0 l in
  match List.find_opt (fun a -> length a > 0) l with
  | None -> Obj.repr [||]
  | Some first ->
    let r = make_like first total in
    let _ =
      List.fold_left
        (fun at a ->
          blit a 0 r at (length a);
          at + length a)
        0
        l
    in
    r
;;

(* An array literal of unknown kind: flat if its elements are floats. *)
let of_uniform_array (a : Obj.t) : Obj.t =
  let n = Obj.size a in
  if n > 0 && Obj.is_block (Obj.field a 0) && Obj.tag (Obj.field a 0) = double_tag
  then (
    let r = floats n in
    for i = 0 to n - 1 do
      fset r i (Obj.obj (Obj.field a i))
    done;
    r)
  else a
;;

(* {1 The Gc} *)

let gc_stat () : Gc.stat =
  { Gc.minor_words = 0.
  ; promoted_words = 0.
  ; major_words = 0.
  ; minor_collections = 0
  ; major_collections = 0
  ; heap_words = 0
  ; heap_chunks = 0
  ; live_words = 0
  ; live_blocks = 0
  ; free_words = 0
  ; free_blocks = 0
  ; largest_free = 0
  ; fragments = 0
  ; compactions = 0
  ; top_heap_words = 0
  ; stack_size = 0
  ; forced_major_collections = 0
  ; live_stacks_words = 0
  }
;;

let gc_counters () : float * float * float = 0., 0., 0.
let gc_unit () : unit = ()
let gc_minor_words () : float = 0.
let final_register (_ : Obj.t) (_ : Obj.t) : unit = ()
