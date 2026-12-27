(* input_value without a host (runtime/intern.c's format): for channels the
   core doesn't read itself (files on the SD card: Fw_files), as the
   toplevel's #load reads a library's table of contents and units. The
   header, then the data read whole into a string and decoded: ints,
   strings, blocks, doubles and float arrays, sharing, and the boxed
   integers (custom blocks _j, _i, _n). Code pointers and other custom
   blocks fail. *)

external ml_input : Obj.t -> Bytes.t -> int -> int -> int = "caml_ml_input"

let fail m = failwith ("input_value: " ^ m)

(* [n] bytes from the channel, all of them. *)
let really_read chan n =
  let b = Bytes.create n in
  let rec go at =
    if at < n
    then (
      match ml_input chan b at (n - at) with
      | 0 -> raise End_of_file
      | k -> go (at + k))
  in
  go 0;
  b
;;

let u8 (s : Bytes.t) i = Char.code (Bytes.unsafe_get s i)
let be16 s i = (u8 s i lsl 8) lor u8 s (i + 1)
let be32 s i = (be16 s i lsl 16) lor be16 s (i + 2) (* ZINC: 31 bits kept *)

let be64 s i =
  Int64.logor
    (Int64.shift_left (Int64.of_int ((be16 s i lsl 16) lor be16 s (i + 2))) 32)
    (Int64.logand (Int64.of_int ((be16 s (i + 4) lsl 16) lor be16 s (i + 6))) 0xFFFF_FFFFL)
;;

let le64 s i =
  let r = ref 0L in
  for k = 7 downto 0 do
    r := Int64.logor (Int64.shift_left !r 8) (Int64.of_int (u8 s (i + k)))
  done;
  !r
;;

let sign bits v = if v land (1 lsl (bits - 1)) <> 0 then v - (1 lsl bits) else v

(* A signed 32-bit number, as an Int32 and as an int. *)
let int32 s i = Int32.logor (Int32.shift_left (Int32.of_int (be16 s i)) 16) (Int32.of_int (be16 s (i + 2)))
let int32_value s i = Int32.to_int (int32 s i)

let small_magic s i = be16 s i = 0x8495 && be16 s (i + 2) = 0xA6BE
let big_magic s i = be16 s i = 0x8495 && be16 s (i + 2) = 0xA6BF

(* The value in [s] from [pos] (after the header). *)
let decode (s : Bytes.t) pos ~objects =
  let p = ref pos in
  let table = Array.make (max 1 objects) (Obj.repr 0) in
  let count = ref 0 in
  let remember v =
    if !count < Array.length table then table.(!count) <- v;
    incr count;
    v
  in
  let take n =
    let at = !p in
    p := !p + n;
    at
  in
  let byte () = u8 s (take 1) in
  let string n = remember (Obj.repr (Bytes.sub_string s (take n) n)) in
  let double big =
    let at = take 8 in
    Obj.repr (Int64.float_of_bits (if big then be64 s at else le64 s at))
  in
  let double_array n big =
    (* Array.create_float: a float array as the runtime lays it out (on
       ZINC, Obj.new_block's size would be words, not floats). *)
    let fa = Array.create_float n in
    let a = Obj.repr fa in
    ignore (remember a);
    for k = 0 to n - 1 do
      let at = take 8 in
      Array.unsafe_set fa k (Int64.float_of_bits (if big then be64 s at else le64 s at))
    done;
    a
  in
  let shared offset = table.(!count - offset) in
  let rec value () =
    let code = byte () in
    if code >= 0x80
    then block (code land 0xF) ((code lsr 4) land 0x7)
    else if code >= 0x40
    then Obj.repr (code land 0x3F)
    else if code >= 0x20
    then string (code land 0x1F)
    else (
      match code with
      | 0x00 -> Obj.repr (sign 8 (byte ()))
      | 0x01 -> Obj.repr (sign 16 (be16 s (take 2)))
      | 0x02 -> Obj.repr (int32_value s (take 4))
      | 0x03 ->
        let v = be64 s (take 8) in
        if Int64.compare v (Int64.of_int max_int) > 0 || Int64.compare v (Int64.of_int min_int) < 0
        then fail "integer too large"
        else Obj.repr (Int64.to_int v)
      | 0x04 -> shared (byte ())
      | 0x05 -> shared (be16 s (take 2))
      | 0x06 -> shared (be32 s (take 4))
      | 0x14 -> shared (Int64.to_int (be64 s (take 8)))
      | 0x08 ->
        let h = be32 s (take 4) in
        block (h land 0xFF) (h lsr 10)
      | 0x13 ->
        let h = be64 s (take 8) in
        block (Int64.to_int (Int64.logand h 0xFFL)) (Int64.to_int (Int64.shift_right_logical h 10))
      | 0x09 -> string (byte ())
      | 0x0A -> string (be32 s (take 4))
      | 0x15 -> string (Int64.to_int (be64 s (take 8)))
      | 0x0B -> remember (double true)
      | 0x0C -> remember (double false)
      | 0x0D -> double_array (byte ()) true
      | 0x0E -> double_array (byte ()) false
      | 0x0F -> double_array (be32 s (take 4)) true
      | 0x07 -> double_array (be32 s (take 4)) false
      | 0x16 -> double_array (Int64.to_int (be64 s (take 8))) true
      | 0x17 -> double_array (Int64.to_int (be64 s (take 8))) false
      | 0x12 | 0x18 | 0x19 -> custom ~with_len:(code = 0x18)
      | 0x10 | 0x11 -> fail "code pointers"
      | c -> fail ("unknown code " ^ Fw_ints.format_int "%d" c))
  and block tag size =
    if size = 0
    then Obj.new_block tag 0
    else (
      let b = Obj.new_block tag size in
      ignore (remember b);
      for k = 0 to size - 1 do
        Obj.set_field b k (value ())
      done;
      b)
  and custom ~with_len =
    let start = !p in
    while u8 s !p <> 0 do
      incr p
    done;
    let name = Bytes.sub_string s start (!p - start) in
    incr p;
    if with_len then p := !p + 12;
    match name with
    | "_j" -> remember (Obj.repr (be64 s (take 8)))
    | "_i" -> remember (Obj.repr (int32 s (take 4)))
    | "_n" ->
      (match byte () with
       | 1 -> remember (Obj.repr (Nativeint.of_int32 (int32 s (take 4))))
       | _ -> fail "nativeint too large")
    | name -> fail ("custom block " ^ name)
  in
  value ()
;;

(* The header (small or big), then the value. *)
let input_value (chan : Obj.t) : Obj.t =
  let h = really_read chan 20 in
  if small_magic h 0
  then (
    let data_len = be32 h 4
    and objects = be32 h 8 in
    decode (really_read chan data_len) 0 ~objects)
  else if big_magic h 0
  then (
    let rest = really_read chan 12 in
    let full = Bytes.cat h rest in
    let data_len = Int64.to_int (be64 full 8)
    and objects = Int64.to_int (be64 full 16) in
    decode (really_read chan data_len) 0 ~objects)
  else fail "bad object"
;;

let input_value_from_bytes (s : Bytes.t) (ofs : int) : Obj.t =
  if small_magic s ofs
  then decode s (ofs + 20) ~objects:(be32 s (ofs + 8))
  else if big_magic s ofs
  then decode s (ofs + 32) ~objects:(Int64.to_int (be64 s (ofs + 16)))
  else fail "bad object"
;;

(* input_binary_int / output_binary_int (caml_ml_input_int,
   caml_ml_output_int): four bytes, big-endian, signed as a 32-bit
   runtime's. #load reads a library's table of contents' position so. *)
external ml_output : Obj.t -> Bytes.t -> int -> int -> unit = "caml_ml_output_bytes"

let input_int (chan : Obj.t) : int = int32_value (really_read chan 4) 0

let output_int (chan : Obj.t) (v : int) : unit =
  let b = Bytes.create 4 in
  for k = 0 to 3 do
    Bytes.unsafe_set b k (Char.unsafe_chr ((v asr (8 * (3 - k))) land 0xFF))
  done;
  ml_output chan b 0 4
;;

(* Marshal.data_size (caml_marshal_data_size): the data's length from the
   header at [ofs]. *)
let marshal_data_size (s : Bytes.t) (ofs : int) : int =
  if small_magic s ofs
  then be32 s (ofs + 4)
  else if big_magic s ofs
  then Int64.to_int (be64 s (ofs + 8))
  else fail "bad object"
;;
