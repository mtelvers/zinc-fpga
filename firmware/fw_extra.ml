(* Fallbacks without a host (Zinc_isa.Primitive.fallbacks), continued:
   1-D bigarrays' elements, Random's generator (caml_lxm_next) and seed,
   Digest's MD5, and Printf's %h (caml_hexstring_of_float).

   Bigarrays are ZINC's ([custom_bigarray; kind; layout; length; data...],
   Zinc_isa.Layout; a view [custom_bigarray_view; kind; layout; length;
   parent; byte offset]): only on the core, so tested there (lockstep). *)

(* {1 Bigarrays} *)

let view = Char.code 'v'
let data_field = 4

let rec resolve (ba : Obj.t) ofs =
  if (Obj.obj (Obj.field ba 0) : int) = view
  then resolve (Obj.field ba 4) (ofs + (Obj.obj (Obj.field ba 5) : int))
  else ba, ofs
;;

let kind (ba : Obj.t) : int = Obj.obj (Obj.field ba 1)
let layout (ba : Obj.t) : int = Obj.obj (Obj.field ba 2)
let length (ba : Obj.t) : int = Obj.obj (Obj.field ba 3)
let data_byte = data_field * (Sys.word_size / 8)

(* [n] bytes at byte [ofs] of the data, little-endian *)
let read ba ofs n =
  let ba, ofs = resolve ba ofs in
  let r = ref 0L in
  for k = n - 1 downto 0 do
    r := Int64.logor (Int64.shift_left !r 8) (Int64.of_int (Fw_misc.byte ba (data_byte + ofs + k)))
  done;
  !r
;;

let write ba ofs n v =
  let ba, ofs = resolve ba ofs in
  let raw : Bytes.t = Obj.obj ba in
  for k = 0 to n - 1 do
    Fw_misc.put raw (data_byte + ofs + k) (Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * k)) 0xFFL))
  done
;;

let element_bytes = function
  | 0 | 6 -> 4
  | 8 | 9 -> Sys.word_size / 8
  | 1 | 7 -> 8
  | 2 | 3 | 12 -> 1
  | 4 | 5 -> 2
  | _ -> failwith "Bigarray: kind not available without a host"
;;

let sign_extend v bits = Int64.shift_right (Int64.shift_left v (64 - bits)) (64 - bits)

(* A float32's bits as a double, exactly (bits in an Int64: they need 32). *)
let float32 (bits : int64) =
  let negative = not (Int64.equal (Int64.logand bits 0x8000_0000L) 0L) in
  let e = Int64.to_int (Int64.logand (Int64.shift_right_logical bits 23) 0xFFL)
  and m = Int64.to_int (Int64.logand bits 0x7F_FFFFL) in
  let v =
    if e = 0xFF
    then if m = 0 then infinity else nan
    else if e = 0
    then Fw_float.scale (float_of_int m) (-149)
    else Fw_float.scale (float_of_int (m lor 0x80_0000)) (e - 150)
  in
  if negative then -.v else v
;;
let index ba i =
  let i = if layout ba = 1 then i - 1 else i in
  if i < 0 || i >= length ba then invalid_arg "index out of bounds";
  i
;;

let ba_get (ba : Obj.t) (i : int) : Obj.t =
  let i = index ba i in
  let k = kind ba in
  let n = element_bytes k in
  let x = read ba (i * n) n in
  match k with
  | 0 -> Obj.repr (float32 x)
  | 1 -> Obj.repr (Int64.float_of_bits x)
  | 2 -> Obj.repr (Int64.to_int (sign_extend x 8))
  | 4 -> Obj.repr (Int64.to_int (sign_extend x 16))
  | 3 | 5 | 12 -> Obj.repr (Int64.to_int x)
  | 6 -> Obj.repr (Int64.to_int32 x)
  | 7 -> Obj.repr x
  | 8 -> Obj.repr (Int64.to_int x)
  | _ -> Obj.repr (Int64.to_nativeint x)
;;

let ba_set (ba : Obj.t) (i : int) (v : Obj.t) : unit =
  let i = index ba i in
  let k = kind ba in
  let n = element_bytes k in
  let x =
    match k with
    | 0 -> failwith "Bigarray: float32 not available without a host"
    | 1 -> Fw_misc.bits (Obj.obj v)
    | 6 -> Int64.of_int32 (Obj.obj v)
    | 7 -> Obj.obj v
    | 9 -> Int64.of_nativeint (Obj.obj v)
    | _ -> Int64.of_int (Obj.obj v)
  in
  write ba (i * n) n x
;;

(* {1 Random} *)

(* runtime/prng.c: the state, an Int64 bigarray [a; s; x0; x1] *)
let lxm_next (ba : Obj.t) : int64 =
  let get i = read ba (8 * i) 8
  and set i v = write ba (8 * i) 8 v in
  let a = get 0
  and s = get 1
  and x0 = get 2
  and x1 = get 3 in
  let mix z = Int64.mul (Int64.logxor z (Int64.shift_right_logical z 32)) 0xdaba0b6eb09322e3L in
  let z = mix (mix (Int64.add s x0)) in
  let z = Int64.logxor z (Int64.shift_right_logical z 32) in
  set 1 (Int64.add (Int64.mul s 0xd1342543de82ef95L) a);
  let rotl x k = Int64.logor (Int64.shift_left x k) (Int64.shift_right_logical x (64 - k)) in
  let q1 = Int64.logxor x1 x0 in
  let q0 = rotl x0 24 in
  let q0 = Int64.logxor (Int64.logxor q0 q1) (Int64.shift_left q1 16) in
  let q1 = rotl q1 37 in
  set 2 q0;
  set 3 q1;
  z
;;

(* {1 MD5 (RFC 1321)} *)

let md5_s =
  [| 7; 12; 17; 22; 7; 12; 17; 22; 7; 12; 17; 22; 7; 12; 17; 22; 5; 9; 14; 20; 5; 9; 14; 20; 5; 9; 14; 20
   ; 5; 9; 14; 20; 4; 11; 16; 23; 4; 11; 16; 23; 4; 11; 16; 23; 4; 11; 16; 23; 6; 10; 15; 21; 6; 10; 15; 21
   ; 6; 10; 15; 21; 6; 10; 15; 21
  |]
;;

(* floor (abs (sin (i + 1)) * 2^32) *)
let md5_k =
  [| 0xd76aa478L; 0xe8c7b756L; 0x242070dbL; 0xc1bdceeeL; 0xf57c0fafL; 0x4787c62aL; 0xa8304613L; 0xfd469501L
   ; 0x698098d8L; 0x8b44f7afL; 0xffff5bb1L; 0x895cd7beL; 0x6b901122L; 0xfd987193L; 0xa679438eL; 0x49b40821L
   ; 0xf61e2562L; 0xc040b340L; 0x265e5a51L; 0xe9b6c7aaL; 0xd62f105dL; 0x02441453L; 0xd8a1e681L; 0xe7d3fbc8L
   ; 0x21e1cde6L; 0xc33707d6L; 0xf4d50d87L; 0x455a14edL; 0xa9e3e905L; 0xfcefa3f8L; 0x676f02d9L; 0x8d2a4c8aL
   ; 0xfffa3942L; 0x8771f681L; 0x6d9d6122L; 0xfde5380cL; 0xa4beea44L; 0x4bdecfa9L; 0xf6bb4b60L; 0xbebfbc70L
   ; 0x289b7ec6L; 0xeaa127faL; 0xd4ef3085L; 0x04881d05L; 0xd9d4d039L; 0xe6db99e5L; 0x1fa27cf8L; 0xc4ac5665L
   ; 0xf4292244L; 0x432aff97L; 0xab9423a7L; 0xfc93a039L; 0x655b59c3L; 0x8f0ccc92L; 0xffeff47dL; 0x85845dd1L
   ; 0x6fa87e4fL; 0xfe2ce6e0L; 0xa3014314L; 0x4e0811a1L; 0xf7537e82L; 0xbd3af235L; 0x2ad7d2bbL; 0xeb86d391L
  |]
;;

(* 32-bit words in Int64s *)
let w32 x = Int64.logand x 0xFFFF_FFFFL
let rotl32 x c = w32 (Int64.logor (Int64.shift_left x c) (Int64.shift_right_logical x (32 - c)))

let md5 (s : string) (ofs : int) (len : int) : string =
  let msg_bits = Int64.mul (Int64.of_int len) 8L in
  let padded = ((len + 8) / 64 + 1) * 64 in
  let b = Bytes.make padded '\000' in
  Bytes.blit_string s ofs b 0 len;
  Bytes.set b len '\x80';
  for k = 0 to 7 do
    Bytes.set b (padded - 8 + k) (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical msg_bits (8 * k)) 0xFFL)))
  done;
  let word chunk i =
    let o = chunk + (4 * i) in
    let g k = Int64.of_int (Char.code (Bytes.get b (o + k))) in
    Int64.logor (Int64.logor (g 0) (Int64.shift_left (g 1) 8)) (Int64.logor (Int64.shift_left (g 2) 16) (Int64.shift_left (g 3) 24))
  in
  let a0 = ref 0x67452301L
  and b0 = ref 0xefcdab89L
  and c0 = ref 0x98badcfeL
  and d0 = ref 0x10325476L in
  let chunk = ref 0 in
  while !chunk < padded do
    let a = ref !a0
    and bb = ref !b0
    and c = ref !c0
    and d = ref !d0 in
    for i = 0 to 63 do
      let f, g =
        if i < 16
        then Int64.logor (Int64.logand !bb !c) (Int64.logand (w32 (Int64.lognot !bb)) !d), i
        else if i < 32
        then Int64.logor (Int64.logand !d !bb) (Int64.logand (w32 (Int64.lognot !d)) !c), ((5 * i) + 1) mod 16
        else if i < 48
        then Int64.logxor (Int64.logxor !bb !c) !d, ((3 * i) + 5) mod 16
        else Int64.logxor !c (Int64.logor !bb (w32 (Int64.lognot !d))), 7 * i mod 16
      in
      let f = w32 (Int64.add (Int64.add f !a) (Int64.add md5_k.(i) (word !chunk g))) in
      a := !d;
      d := !c;
      c := !bb;
      bb := w32 (Int64.add !bb (rotl32 f md5_s.(i)))
    done;
    a0 := w32 (Int64.add !a0 !a);
    b0 := w32 (Int64.add !b0 !bb);
    c0 := w32 (Int64.add !c0 !c);
    d0 := w32 (Int64.add !d0 !d);
    chunk := !chunk + 64
  done;
  let out = Bytes.create 16 in
  List.iteri
    (fun j v ->
      for k = 0 to 3 do
        Bytes.set out ((4 * j) + k) (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * k)) 0xFFL)))
      done)
    [ !a0; !b0; !c0; !d0 ];
  Bytes.to_string out
;;

let md5_string (s : string) (ofs : int) (len : int) : string = md5 s ofs len
let md5_bytes (b : Bytes.t) (ofs : int) (len : int) : string = md5 (Bytes.unsafe_to_string b) ofs len

(* {1 %h} *)

let hex = "0123456789abcdef"

(* runtime/floats.c's caml_hexstring_of_float *)
let hexstring_of_float (x : float) (prec : int) (style : int) : string =
  let b = Fw_misc.bits x in
  let buf = Buffer.create 32 in
  if Fw_misc.negative b
  then Buffer.add_char buf '-'
  else if style = Char.code '+'
  then Buffer.add_char buf '+'
  else if style = Char.code ' '
  then Buffer.add_char buf ' ';
  let e = Fw_misc.exponent b in
  let m = Fw_misc.fraction b in
  if e = 0x7FF
  then (
    Buffer.add_string buf (if Int64.equal m 0L then "infinity" else "nan");
    Buffer.contents buf)
  else (
    Buffer.add_string buf "0x";
    let exp, m =
      if e = 0
      then (if Int64.equal m 0L then 0 else -1022), m
      else e - 1023, Int64.logor m 0x10_0000_0000_0000L
    in
    let m =
      if prec >= 0 && prec < 13
      then (
        let i = 52 - (prec * 4) in
        let unit = Int64.shift_left 1L i in
        let half = Int64.shift_right_logical unit 1 in
        let mask = Int64.pred unit in
        let frac = Int64.logand m mask in
        let m = Int64.logand m (Int64.lognot mask) in
        let c = Int64.compare frac half in
        if c > 0 || (c = 0 && not (Int64.equal (Int64.logand m unit) 0L)) then Int64.add m unit else m)
      else m
    in
    let digit m = hex.[Int64.to_int (Int64.shift_right_logical m 52)] in
    let next m = Int64.logand (Int64.shift_left m 4) 0xFF_FFFF_FFFF_FFFFL in
    Buffer.add_char buf (digit m);
    let m = ref (next m)
    and prec = ref prec in
    let more () = if !prec >= 0 then !prec > 0 else not (Int64.equal !m 0L) in
    if more ()
    then (
      Buffer.add_char buf '.';
      while more () do
        Buffer.add_char buf (digit !m);
        m := next !m;
        if !prec > 0 then decr prec
      done);
    Buffer.add_char buf 'p';
    Buffer.add_char buf (if exp < 0 then '-' else '+');
    Buffer.add_string buf (Fw_fat.decimal (abs exp));
    Buffer.contents buf)
;;
