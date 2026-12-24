(* Bigstrings (char bigarrays, ZINC's: Fw_extra) for Eio and cohttp: the C
   stubs of bigstringaf and cstruct, the compiler's 16-, 32- and 64-bit
   bigstring accesses (the caml_ba_uint8 ones), mtime's clock; and, for a core
   without a host, a single core's mutexes, conditions and atomics. As their
   C versions. *)

(* A bigstring's data: its block (a view resolved) and the byte where index
   0 is. *)
let data (ba : Obj.t) =
  let block, ofs = Fw_extra.resolve ba 0 in
  block, Fw_extra.data_byte + ofs
;;

let get block at = Fw_misc.byte block at
let raw (block : Obj.t) : Bytes.t = Obj.obj block

(* memmove from [n] bytes of [get_src] to [set_dst], indices from 0. *)
let move ~src ~dst n ~overlapping =
  if overlapping
  then
    for k = n - 1 downto 0 do
      dst k (src k)
    done
  else
    for k = 0 to n - 1 do
      dst k (src k)
    done
;;

let same_block a b = a == b

(* {1 bigstringaf} *)

let bigstringaf_blit_to_bytes (ba : Obj.t) (src_off : int) (dst : Bytes.t) (dst_off : int) (len : int)
  : unit
  =
  let b, at = data ba in
  for k = 0 to len - 1 do
    Bytes.unsafe_set dst (dst_off + k) (Char.unsafe_chr (get b (at + src_off + k)))
  done
;;

let bigstringaf_blit_from_bytes (src : Bytes.t) (src_off : int) (ba : Obj.t) (dst_off : int) (len : int)
  : unit
  =
  let b, at = data ba in
  let r = raw b in
  for k = 0 to len - 1 do
    Bytes.unsafe_set r (at + dst_off + k) (Bytes.unsafe_get src (src_off + k))
  done
;;

let bigstringaf_blit_to_bigstring (src : Obj.t) (src_off : int) (dst : Obj.t) (dst_off : int) (len : int)
  : unit
  =
  let sb, sat = data src
  and db, dat = data dst in
  let r = raw db in
  move
    ~src:(fun k -> get sb (sat + src_off + k))
    ~dst:(fun k v -> Fw_misc.put r (dat + dst_off + k) v)
    len
    ~overlapping:(same_block sb db && sat + src_off < dat + dst_off)
;;

let memcmp n f =
  let rec go k =
    if k = n
    then 0
    else (
      let c = f k in
      if c <> 0 then c else go (k + 1))
  in
  go 0
;;

let bigstringaf_memcmp_bigstring (a : Obj.t) (a_off : int) (b : Obj.t) (b_off : int) (len : int) : int =
  let ab, aat = data a
  and bb, bat = data b in
  memcmp len (fun k -> get ab (aat + a_off + k) - get bb (bat + b_off + k))
;;

let bigstringaf_memcmp_string (a : Obj.t) (a_off : int) (s : string) (s_off : int) (len : int) : int =
  let ab, aat = data a in
  memcmp len (fun k -> get ab (aat + a_off + k) - Char.code (String.unsafe_get s (s_off + k)))
;;

let bigstringaf_memchr (a : Obj.t) (off : int) (c : char) (len : int) : int =
  let ab, aat = data a in
  let c = Char.code c in
  let rec go k = if k = len then -1 else if get ab (aat + off + k) = c then off + k else go (k + 1) in
  go 0
;;

(* {1 cstruct} *)

let caml_blit_bigstring_to_string (ba : Obj.t) (src_off : int) (dst : Bytes.t) (dst_off : int) (len : int)
  : unit
  =
  bigstringaf_blit_to_bytes ba src_off dst dst_off len
;;

let caml_blit_string_to_bigstring (src : Bytes.t) (src_off : int) (ba : Obj.t) (dst_off : int) (len : int)
  : unit
  =
  bigstringaf_blit_from_bytes src src_off ba dst_off len
;;

let caml_blit_bigstring_to_bigstring (src : Obj.t) (src_off : int) (dst : Obj.t) (dst_off : int) (len : int)
  : unit
  =
  bigstringaf_blit_to_bigstring src src_off dst dst_off len
;;

let caml_compare_bigstring (a : Obj.t) (a_off : int) (b : Obj.t) (b_off : int) (len : int) : int =
  bigstringaf_memcmp_bigstring a a_off b b_off len
;;

let caml_fill_bigstring (ba : Obj.t) (off : int) (len : int) (v : int) : unit =
  let b, at = data ba in
  let r = raw b in
  for k = 0 to len - 1 do
    Fw_misc.put r (at + off + k) v
  done
;;

(* The data's byte address: the block's word address (an int) times 4,
   plus the data's offset. *)
external address : Obj.t -> int = "zinc_address"

let caml_check_alignment_bigstring (ba : Obj.t) (off : int) (alignment : int) : bool =
  let b, at = data ba in
  ((4 * address b) + at + off) mod alignment = 0
;;

(* {1 16-, 32- and 64-bit access (little-endian), bounds checked} *)

let check ba i n =
  if i < 0 || i > Fw_extra.length ba - n then invalid_arg "index out of bounds"
;;

let bytes_at ba i n =
  check ba i n;
  let b, at = data ba in
  let r = ref 0L in
  for k = n - 1 downto 0 do
    r := Int64.logor (Int64.shift_left !r 8) (Int64.of_int (get b (at + i + k)))
  done;
  !r
;;

let set_bytes ba i n v =
  check ba i n;
  let b, at = data ba in
  let r = raw b in
  for k = 0 to n - 1 do
    Fw_misc.put r (at + i + k) (Int64.to_int (Int64.logand (Int64.shift_right_logical v (8 * k)) 0xFFL))
  done
;;

let caml_ba_uint8_get16 (ba : Obj.t) (i : int) : int = Int64.to_int (bytes_at ba i 2)
let caml_ba_uint8_get32 (ba : Obj.t) (i : int) : int32 = Int64.to_int32 (bytes_at ba i 4)
let caml_ba_uint8_get64 (ba : Obj.t) (i : int) : int64 = bytes_at ba i 8
let caml_ba_uint8_set16 (ba : Obj.t) (i : int) (v : int) : unit = set_bytes ba i 2 (Int64.of_int v)
let caml_ba_uint8_set32 (ba : Obj.t) (i : int) (v : int32) : unit = set_bytes ba i 4 (Int64.of_int32 v)
let caml_ba_uint8_set64 (ba : Obj.t) (i : int) (v : int64) : unit = set_bytes ba i 8 v

(* {1 mtime's clock: the core's cycles (Sys.time), in nanoseconds} *)

let now_ns () : int64 = Int64.of_float (Sys.time () *. 1e9)
let elapsed_ns () : int64 = now_ns ()
let period_ns () : int64 option = Some 20L

(* {1 Without a host: one core, no other domains or threads} *)

(* A mutex: a block holding whether it's locked. Locking a locked one could
   only wait for ever: as C's error-checking mutex, an error. *)
let mutex_new () : Obj.t = Obj.repr (ref false)

let mutex_lock (m : Obj.t) : unit =
  let r : bool ref = Obj.obj m in
  if !r then raise (Sys_error "Mutex.lock: Resource deadlock avoided");
  r := true
;;

let mutex_unlock (m : Obj.t) : unit =
  let r : bool ref = Obj.obj m in
  if not !r then raise (Sys_error "Mutex.unlock: Operation not permitted");
  r := false
;;

let mutex_try_lock (m : Obj.t) : bool =
  let r : bool ref = Obj.obj m in
  if !r
  then false
  else (
    r := true;
    true)
;;

let condition_new () : Obj.t = Obj.repr (ref ())
let condition_wait (_ : Obj.t) (_ : Obj.t) : unit = ()
let condition_signal (_ : Obj.t) : unit = ()

let atomic_exchange_field (o : Obj.t) (i : int) (v : Obj.t) : Obj.t =
  let old = Obj.field o i in
  Obj.set_field o i v;
  old
;;

let atomic_make_contended (v : Obj.t) : Obj.t = Obj.repr (ref v)

(* {1 Bigarrays' shape (ZINC's are one-dimensional)} *)

let ba_dim (ba : Obj.t) (i : int) : int = if i = 0 then Fw_extra.length ba else invalid_arg "Bigarray.dim"
let ba_kind (ba : Obj.t) : int = Fw_extra.kind ba
let ba_num_dims (_ : Obj.t) : int = 1

(* {1 Runtime events (Eio's tracing): never active here} *)

let user_events = ref 0

(* As runtime_events.c: the event, a block [id; name; type; tag]. *)
let runtime_events_user_register (name : Obj.t) (tag : Obj.t) (typ : Obj.t) : Obj.t =
  let event = Obj.new_block 0 4 in
  Obj.set_field event 0 (Obj.repr !user_events);
  Obj.set_field event 1 name;
  Obj.set_field event 2 typ;
  Obj.set_field event 3 tag;
  incr user_events;
  event
;;

let runtime_events_user_write (_ : Obj.t) (_ : Obj.t) (_ : Obj.t) : unit = ()
let runtime_events_are_active () : bool = false
