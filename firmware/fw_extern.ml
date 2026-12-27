(* output_value without a host (runtime/extern.c's format), for Marshal on a
   board alone: the toplevel's, files', and to_bytes/to_string/to_buffer.

   The collector moves blocks, but only when something allocates; so the
   value is walked without allocating: into an output buffer and a sharing
   table (addresses to object numbers) allocated beforehand, a too small
   one abandoning the walk to start again with both bigger. Floats, float
   arrays and boxed integers are copied byte for byte out of memory, never
   boxed. The last field of a block is followed in a loop, so long lists
   don't take the stack.

   Memory access is [R]'s: ZINC's intrinsics in the firmware (Fw_bigstring),
   Obj's natively (the tests). *)

module type RAW = sig
  (* A block's address, as a key that stays put while nothing allocates. *)
  val address : Obj.t -> int

  (* [n] bytes of a block's data from byte [ofs] into [dst] at [at]. *)
  val blit : Obj.t -> int -> Bytes.t -> int -> int -> unit

  (* A custom block's kind, and the byte offset of its data (after the
     operations). *)
  val custom_kind : Obj.t -> [ `Int64 | `Int32 | `Nativeint | `Other ]
  val custom_data : int
end

exception Too_small

let fail_functional () = invalid_arg "output_value: functional value"
let fail_abstract () = invalid_arg "output_value: abstract value"

module Make (R : RAW) = struct
  type state =
    { mutable out : Bytes.t
    ; mutable pos : int
    ; mutable keys : int array (* addresses, -1 for none *)
    ; mutable vals : int array (* their object numbers *)
    ; mutable used : int
    ; mutable objects : int
    ; mutable size_32 : int
    ; mutable size_64 : int
    ; sharing : bool
    }

  let byte st b =
    if st.pos >= Bytes.length st.out then raise Too_small;
    Bytes.unsafe_set st.out st.pos (Char.unsafe_chr (b land 0xFF));
    st.pos <- st.pos + 1
  ;;

  let be16 st v =
    byte st (v lsr 8);
    byte st v
  ;;

  let be32 st v =
    be16 st (v asr 16);
    be16 st v
  ;;

  let room st n = if st.pos + n > Bytes.length st.out then raise Too_small

  (* Copy [n] bytes of [v]'s data from [ofs], reversed if [big] (the format
     is big-endian for boxed integers; memory is little-endian). *)
  let raw st v ofs n ~big =
    room st n;
    R.blit v ofs st.out st.pos n;
    if big
    then
      for k = 0 to (n / 2) - 1 do
        let a = Bytes.unsafe_get st.out (st.pos + k)
        and b = Bytes.unsafe_get st.out (st.pos + n - 1 - k) in
        Bytes.unsafe_set st.out (st.pos + k) b;
        Bytes.unsafe_set st.out (st.pos + n - 1 - k) a
      done;
    st.pos <- st.pos + n
  ;;

  (* The sharing table: open addressing on the address. *)
  let slot st a =
    let mask = Array.length st.keys - 1 in
    let rec go i =
      let k = Array.unsafe_get st.keys i in
      if k = a || k = -1 then i else go ((i + 1) land mask)
    in
    go ((a * 31) land mask)
  ;;

  (* A block seen before: emit the back reference, true. Else remember it. *)
  let shared st v =
    if not st.sharing
    then false (* nor counted, as extern.c *)
    else (
      let a = R.address v in
      let i = slot st a in
      if Array.unsafe_get st.keys i = a
      then (
        let d = st.objects - Array.unsafe_get st.vals i in
        if d < 0x100
        then (
          byte st 0x04;
          byte st d)
        else if d < 0x10000
        then (
          byte st 0x05;
          be16 st d)
        else (
          byte st 0x06;
          be32 st d);
        true)
      else (
        if (st.used + 1) * 2 > Array.length st.keys then raise Too_small;
        Array.unsafe_set st.keys i a;
        Array.unsafe_set st.vals i st.objects;
        st.used <- st.used + 1;
        st.objects <- st.objects + 1;
        false))
  ;;

  let size st w32 w64 =
    st.size_32 <- st.size_32 + w32;
    st.size_64 <- st.size_64 + w64
  ;;

  let int st n =
    if n >= 0 && n < 0x40
    then byte st (0x40 + n)
    else if n >= -0x80 && n < 0x80
    then (
      byte st 0x00;
      byte st n)
    else if n >= -0x8000 && n < 0x8000
    then (
      byte st 0x01;
      be16 st n)
    else if n asr 31 = 0 || n asr 31 = -1
    then (
      byte st 0x02;
      be32 st n)
    else (
      (* only where ints have more than 32 bits (natively) *)
      byte st 0x03;
      be32 st (n asr 32);
      be32 st n)
  ;;

  let header st tag sz =
    if tag < 16 && sz < 8
    then byte st (0x80 + tag + (sz lsl 4))
    else (
      byte st 0x08;
      (* size lsl 10, colour 3 (as OCaml 5's extern.c), tag; 32 bits *)
      be16 st (sz lsr 6);
      be16 st (((sz land 0x3F) lsl 10) lor 0x300 lor tag))
  ;;

  let rec value st (v : Obj.t) =
    if Obj.is_int v
    then int st (Obj.obj v)
    else (
      let tag = Obj.tag v in
      if tag = Obj.string_tag
      then (
        if not (shared st v)
        then (
          let s : string = Obj.obj v in
          let n = String.length s in
          if n < 0x20
          then byte st (0x20 + n)
          else if n < 0x100
          then (
            byte st 0x09;
            byte st n)
          else (
            byte st 0x0A;
            be32 st n);
          room st n;
          Bytes.blit_string s 0 st.out st.pos n;
          st.pos <- st.pos + n;
          size st (1 + ((n + 4) / 4)) (1 + ((n + 8) / 8))))
      else if tag = Obj.double_tag
      then (
        if not (shared st v)
        then (
          byte st 0x0C;
          raw st v 0 8 ~big:false;
          size st 3 2))
      else if tag = Obj.double_array_tag
      then (
        if not (shared st v)
        then (
          let n = Array.length (Obj.obj v : float array) in
          if n < 0x100
          then (
            byte st 0x0E;
            byte st n)
          else (
            byte st 0x07;
            be32 st n);
          raw st v 0 (8 * n) ~big:false;
          size st (1 + (2 * n)) (1 + n)))
      else if tag = Obj.custom_tag
      then (
        if not (shared st v)
        then (
          (* Constant tuples: static, nothing allocated. *)
          let name, n, w32, w64 =
            match R.custom_kind v with
            | `Int64 -> "_j", 8, 4, 3
            | `Int32 -> "_i", 4, 3, 3
            | `Nativeint -> if Sys.word_size = 64 then "_n", 8, 3, 3 else "_n", 4, 3, 3
            | `Other -> fail_abstract ()
          in
          byte st 0x19;
          for k = 0 to String.length name - 1 do
            byte st (Char.code (String.unsafe_get name k))
          done;
          byte st 0;
          if name = "_n" && n = 8
          then (
            (* 64 bits (natively): 4 bytes if they're enough, as extern.c *)
            room st 9;
            R.blit v R.custom_data st.out (st.pos + 1) 8;
            let b k = Char.code (Bytes.unsafe_get st.out (st.pos + 1 + k)) in
            let fill = if b 3 land 0x80 <> 0 then 0xFF else 0 in
            if b 4 = fill && b 5 = fill && b 6 = fill && b 7 = fill
            then (
              byte st 1;
              raw st v R.custom_data 4 ~big:true)
            else (
              byte st 2;
              raw st v R.custom_data 8 ~big:true))
          else (
            if name = "_n" then byte st 1;
            raw st v R.custom_data n ~big:true);
          size st w32 w64))
      else if tag = Obj.closure_tag || tag = Obj.infix_tag
      then fail_functional ()
      else if tag = Obj.abstract_tag || tag = Obj.out_of_heap_tag || tag = Obj.unaligned_tag
      then fail_abstract ()
      else (
        let sz = Obj.size v in
        if sz = 0
        then header st tag 0
        else if not (shared st v)
        then (
          header st tag sz;
          size st (1 + sz) (1 + sz);
          fields st v 0 sz)))

  (* Fields [i] .. [sz - 1]: all but the last by recursion, the last in a
     loop (a list's tail, say). *)
  and fields st v i sz =
    if i = sz - 1
    then last st (Obj.field v i)
    else (
      value st (Obj.field v i);
      fields st v (i + 1) sz)

  and last st v =
    if Obj.is_int v
    then int st (Obj.obj v)
    else (
      let tag = Obj.tag v in
      if tag < Obj.no_scan_tag
         && tag <> Obj.closure_tag
         && tag <> Obj.infix_tag
         && tag <> Obj.forward_tag
         && tag <> Obj.lazy_tag
         && Obj.size v > 0
      then
        if not (shared st v)
        then (
          let sz = Obj.size v in
          header st tag sz;
          size st (1 + sz) (1 + sz);
          fields st v 0 sz)
        else ()
      else value st v)
  ;;

  (* The value marshalled: the header (20 bytes) then the data. *)
  let marshal ?(sharing = true) (v : Obj.t) : Bytes.t =
    let rec attempt capacity table =
      let st =
        { out = Bytes.create capacity
        ; pos = 0
        ; keys = Array.make table (-1)
        ; vals = Array.make table 0
        ; used = 0
        ; objects = 0
        ; size_32 = 0
        ; size_64 = 0
        ; sharing
        }
      in
      match value st v with
      | () -> st
      | exception Too_small ->
        (* Whichever filled up, both bigger. *)
        attempt (capacity * 2) (table * 2)
    in
    let st = attempt 4096 1024 in
    let r = Bytes.create (20 + st.pos) in
    let put o x =
      Bytes.unsafe_set r o (Char.unsafe_chr ((x lsr 24) land 0xFF));
      Bytes.unsafe_set r (o + 1) (Char.unsafe_chr ((x lsr 16) land 0xFF));
      Bytes.unsafe_set r (o + 2) (Char.unsafe_chr ((x lsr 8) land 0xFF));
      Bytes.unsafe_set r (o + 3) (Char.unsafe_chr (x land 0xFF))
    in
    (* The magic number 0x8495A6BE, in halves (ZINC's ints have 31 bits). *)
    Bytes.unsafe_set r 0 '\x84';
    Bytes.unsafe_set r 1 '\x95';
    Bytes.unsafe_set r 2 '\xA6';
    Bytes.unsafe_set r 3 '\xBE';
    put 4 st.pos;
    put 8 st.objects;
    put 12 st.size_32;
    put 16 st.size_64;
    Bytes.blit st.out 0 r 20 st.pos;
    r
  ;;

  (* The flags: No_sharing (0), Closures (1: not here), Compat_32 (2). *)
  let sharing_of (flags : Obj.t) =
    let rec go (l : int list) = match l with [] -> true | 0 :: _ -> false | _ :: r -> go r in
    go (Obj.obj flags)
  ;;
end
