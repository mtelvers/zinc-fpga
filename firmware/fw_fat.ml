(* FAT32 on a block device (Microsoft's FAT32 File System Specification),
   reading and writing: files, directories, long names (VFAT). Used by
   Fw_files on the SD card; tested on an image (test_firmware).

   For the firmware: ZINC's ints have 31 bits, so 32-bit fields keep their
   low 30 (cluster numbers have 28; files must be under 1 GiB), and nothing
   here calls a primitive the firmware itself provides (no Printf). Names
   compare without regard to case, as FAT's do. *)

type device =
  { read : int -> Bytes.t -> unit (* block number, 512 bytes *)
  ; write : int -> Bytes.t -> unit
  }

type t =
  { dev : device
  ; blocks_per_cluster : int
  ; fats : int
  ; fat_size : int (* blocks, each FAT *)
  ; fat_start : int (* blocks, from the start of the device *)
  ; data_start : int
  ; root_cluster : int
  ; clusters : int (* data clusters: numbers 2 .. clusters + 1 *)
  ; mutable free_hint : int
  ; fat_buf : Bytes.t
  ; mutable fat_block : int (* in fat_buf, or -1 *)
  ; fsinfo : int (* FSInfo's block *)
  ; mutable fsinfo_unknown : bool (* its free count set to unknown *)
  }

(* A directory entry and where it is: its short entry's block and offset,
   and its long name's entries before it. *)
type entry =
  { name : string
  ; directory : bool
  ; mutable cluster : int
  ; mutable size : int
  ; block : int
  ; offset : int
  ; long_slots : (int * int) list
  }

let block_size = 512
let fail message = raise (Sys_error message)
let byte b o = Char.code (Bytes.get b o)
let le16 b o = byte b o lor (byte b (o + 1) lsl 8)
let le32 b o = le16 b o lor ((le16 b (o + 2) land 0x3FFF) lsl 16)
let set8 b o v = Bytes.set b o (Char.unsafe_chr (v land 0xFF))

let set16 b o v =
  set8 b o v;
  set8 b (o + 1) (v lsr 8)
;;

let set32 b o v =
  set16 b o v;
  set16 b (o + 2) (v lsr 16)
;;

(* {1 Mounting} *)

(* The FAT32 file system starting at block [first]. *)
let mount_at dev first =
  let b = Bytes.create block_size in
  dev.read first b;
  if byte b 510 <> 0x55 || byte b 511 <> 0xAA then fail "FAT32: no boot sector";
  if le16 b 11 <> block_size then fail "FAT32: blocks aren't 512 bytes";
  let blocks_per_cluster = byte b 13
  and reserved = le16 b 14
  and fats = byte b 16
  and total = le32 b 32
  and fat_size = le32 b 36 in
  if fat_size = 0 || blocks_per_cluster = 0 then fail "FAT32: not FAT32";
  let fat_start = first + reserved in
  let data_start = fat_start + (fats * fat_size) in
  { dev
  ; blocks_per_cluster
  ; fats
  ; fat_size
  ; fat_start
  ; data_start
  ; root_cluster = le32 b 44
  ; clusters = (total - (data_start - first)) / blocks_per_cluster
  ; free_hint = 2
  ; fat_buf = Bytes.create block_size
  ; fat_block = -1
  ; fsinfo = first + le16 b 48
  ; fsinfo_unknown = false
  }
;;

(* The FAT32 file system in partition [partition] (1 to 4) of the device's
   MBR partition table. *)
let mount ?(partition = 1) dev =
  let b = Bytes.create block_size in
  dev.read 0 b;
  if byte b 510 <> 0x55 || byte b 511 <> 0xAA then fail "FAT32: no partition table";
  let e = 446 + (16 * (partition - 1)) in
  let kind = byte b (e + 4) in
  if kind <> 0x0B && kind <> 0x0C then fail "FAT32: the partition isn't FAT32";
  mount_at dev (le32 b (e + 8))
;;

(* {1 The table} *)

let eoc = 0x0FFF_FFFF

let load_fat t c =
  let blk = t.fat_start + (c / 128) in
  if t.fat_block <> blk
  then (
    t.dev.read blk t.fat_buf;
    t.fat_block <- blk);
  c mod 128 * 4
;;

let fat_get t c =
  let o = load_fat t c in
  le32 t.fat_buf o land 0x0FFF_FFFF
;;

(* Set cluster [c]'s entry, in every FAT (keeping the entry's top 4 bits). *)
let fat_set t c v =
  (* FSInfo's count of free clusters: unknown from now on (it's a hint). *)
  if not t.fsinfo_unknown
  then (
    let b = Bytes.create block_size in
    t.dev.read t.fsinfo b;
    if le16 b 0 = 0x5252 then Bytes.fill b 488 4 '\xFF';
    t.dev.write t.fsinfo b;
    t.fsinfo_unknown <- true);
  let o = load_fat t c in
  let top = byte t.fat_buf (o + 3) land 0xF0 in
  set32 t.fat_buf o v;
  set8 t.fat_buf (o + 3) (((v lsr 24) land 0x0F) lor top);
  for k = 0 to t.fats - 1 do
    t.dev.write (t.fat_block + (k * t.fat_size)) t.fat_buf
  done
;;

(* The cluster after [c], or None at the end of the chain. *)
let next t c =
  let n = fat_get t c in
  if n >= 0x0FFF_FFF8 || n < 2 then None else Some n
;;

let cluster_block t c = t.data_start + ((c - 2) * t.blocks_per_cluster)
let cluster_bytes t = t.blocks_per_cluster * block_size

(* A free cluster, marked the end of a chain and joined after [after] (if
   not 0); zeroed if [zero]. *)
let allocate ?(zero = false) t ~after =
  let rec find c tried =
    if tried > t.clusters
    then fail "No space left on device"
    else (
      let c = if c > t.clusters + 1 then 2 else c in
      if fat_get t c = 0 then c else find (c + 1) (tried + 1))
  in
  let c = find t.free_hint 0 in
  t.free_hint <- c + 1;
  fat_set t c eoc;
  if after <> 0 then fat_set t after c;
  if zero
  then (
    let b = Bytes.make block_size '\000' in
    for i = 0 to t.blocks_per_cluster - 1 do
      t.dev.write (cluster_block t c + i) b
    done);
  c
;;

let free_chain t c =
  let rec go c =
    if c >= 2
    then (
      let n = fat_get t c in
      fat_set t c 0;
      if c < t.free_hint then t.free_hint <- c;
      if n < 0x0FFF_FFF8 then go n)
  in
  go c
;;

(* The chain from [c], as a list. *)
let chain t c =
  let rec go c acc =
    match next t c with
    | Some n -> go n (c :: acc)
    | None -> List.rev (c :: acc)
  in
  if c < 2 then [] else go c []
;;

(* {1 Directories} *)

let long_offsets = [ 1; 3; 5; 7; 9; 14; 16; 18; 20; 22; 24; 28; 30 ]

let long_part b o =
  let buf = Buffer.create 13 in
  List.iter
    (fun at ->
      let u = le16 b (o + at) in
      if u <> 0 && u <> 0xFFFF then Buffer.add_char buf (if u < 256 then Char.chr u else '?'))
    long_offsets;
  Buffer.contents buf
;;

let short_name_of b o =
  let part from len = String.trim (Bytes.sub_string b (o + from) len) in
  let base = part 0 8
  and ext = part 8 3 in
  let case = byte b (o + 12) in
  let base = if case land 0x08 <> 0 then String.lowercase_ascii base else base
  and ext = if case land 0x10 <> 0 then String.lowercase_ascii ext else ext in
  if ext = "" then base else base ^ "." ^ ext
;;

(* Each 32-byte slot of the directory at [cluster]: [f block offset bytes]
   until it returns false. *)
let iter_slots t cluster ~f =
  let b = Bytes.create block_size in
  let rec clusters = function
    | [] -> ()
    | c :: rest ->
      let first = cluster_block t c in
      let rec blocks i =
        if i = t.blocks_per_cluster
        then true
        else (
          t.dev.read (first + i) b;
          let rec slots k = k = block_size / 32 || (f (first + i) (k * 32) b && slots (k + 1)) in
          slots 0 && blocks (i + 1))
      in
      if blocks 0 then clusters rest
  in
  clusters (chain t cluster)
;;

(* The directory's entries, without "." and "..", deleted ones and the
   volume label. *)
let list t cluster =
  let entries = ref [] in
  let long = ref [] in
  iter_slots t cluster ~f:(fun blk o b ->
    let first = byte b o in
    let attributes = byte b (o + 11) in
    if first = 0
    then false
    else (
      if first = 0xE5
      then long := []
      else if attributes land 0x3F = 0x0F
      then long := (long_part b o, (blk, o)) :: !long
      else (
        let name =
          if !long = [] then short_name_of b o else String.concat "" (List.map fst !long)
        in
        let long_slots = List.map snd !long in
        long := [];
        if attributes land 0x08 = 0 && name <> "." && name <> ".."
        then
          entries
          := { name
             ; directory = attributes land 0x10 <> 0
             ; cluster = (le16 b (o + 20) lsl 16) lor le16 b (o + 26)
             ; size = le32 b (o + 28)
             ; block = blk
             ; offset = o
             ; long_slots
             }
             :: !entries);
      true))
  ;
  List.rev !entries
;;

let lookup t cluster name =
  let lower = String.lowercase_ascii name in
  List.find_opt (fun e -> String.lowercase_ascii e.name = lower) (list t cluster)
;;

(* {2 Making entries} *)

let checksum short =
  let sum = ref 0 in
  for i = 0 to 10 do
    sum := ((((!sum land 1) lsl 7) lor (!sum lsr 1)) + Char.code (Bytes.get short i)) land 0xFF
  done;
  !sum
;;

let valid_short_char c =
  (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || String.contains "$%'-_@~`!(){}^#&" c
;;

(* The name as 8.3 if it is one exactly (upper case), and its 11 bytes. *)
let exact_short name =
  let base, ext =
    match String.rindex_opt name '.' with
    | Some i when i > 0 -> String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1)
    | _ -> name, ""
  in
  if base <> ""
     && String.length base <= 8
     && String.length ext <= 3
     && String.for_all valid_short_char base
     && String.for_all valid_short_char ext
  then (
    let b = Bytes.make 11 ' ' in
    Bytes.blit_string base 0 b 0 (String.length base);
    Bytes.blit_string ext 0 b 8 (String.length ext);
    Some b)
  else None
;;

let decimal n =
  let rec go n acc = if n = 0 then acc else go (n / 10) (String.make 1 (Char.chr (48 + (n mod 10))) ^ acc) in
  if n = 0 then "0" else go n ""
;;

(* A short name for a long one, unused in the directory: BASE~N.EXT. *)
let generated_short t cluster name =
  let upper s =
    String.concat
      ""
      (List.map
         (fun c ->
           let c = Char.uppercase_ascii c in
           if valid_short_char c && c <> '~' then String.make 1 c else "")
         (List.init (String.length s) (String.get s)))
  in
  let base, ext =
    match String.rindex_opt name '.' with
    | Some i when i > 0 -> String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1)
    | _ -> name, ""
  in
  let base = upper base
  and ext = upper ext in
  let base = if base = "" then "FILE" else base in
  let ext = if String.length ext > 3 then String.sub ext 0 3 else ext in
  let used = ref [] in
  iter_slots t cluster ~f:(fun _ o b ->
    if byte b o = 0
    then false
    else (
      if byte b o <> 0xE5 && byte b (o + 11) land 0x3F <> 0x0F
      then used := Bytes.sub_string b o 11 :: !used;
      true));
  let rec try_n n =
    let tail = "~" ^ decimal n in
    let keep = min (String.length base) (8 - String.length tail) in
    let b = Bytes.make 11 ' ' in
    Bytes.blit_string (String.sub base 0 keep ^ tail) 0 b 0 (keep + String.length tail);
    Bytes.blit_string ext 0 b 8 (String.length ext);
    if List.mem (Bytes.to_string b) !used then try_n (n + 1) else b
  in
  try_n 1
;;

(* [n] free slots in a row in the directory (extending it if need be):
   their (block, offset)s. *)
let free_slots t cluster n =
  let found = ref []
  and result = ref None in
  iter_slots t cluster ~f:(fun blk o b ->
    let first = byte b o in
    if first = 0 || first = 0xE5
    then (
      found := (blk, o) :: !found;
      if List.length !found = n
      then (
        result := Some (List.rev !found);
        false)
      else true)
    else (
      found := [];
      true));
  match !result with
  | Some slots -> slots
  | None ->
    (* Another cluster: the slots found at the end, then its. *)
    let last = List.nth (chain t cluster) (List.length (chain t cluster) - 1) in
    let c = allocate ~zero:true t ~after:last in
    let more =
      List.init (n - List.length !found) (fun k ->
        cluster_block t c + (k * 32 / block_size), k * 32 mod block_size)
    in
    List.rev !found @ more
;;

let write_slot t (blk, o) f =
  let b = Bytes.create block_size in
  t.dev.read blk b;
  f b o;
  t.dev.write blk b
;;

(* A date (2025-01-01) and time (00:00) for new entries, until the
   board's clock is set: zinc_set_clock (the board library's Ntp) gives the
   offset from Sys.time to seconds since 1970, UTC. *)
let fixed_date = ((2025 - 1980) lsl 9) lor (1 lsl 5) lor 1
let clock_offset : float option ref = ref None
let set_clock (offset : float) : unit = clock_offset := Some offset

(* FAT's date and time for now: days to a date as civil_from_days. *)
let stamp () =
  match !clock_offset with
  | None -> fixed_date, 0
  | Some offset ->
    let t = Sys.time () +. offset in
    let days = int_of_float (t /. 86400.0) in
    let secs = int_of_float (t -. (float_of_int days *. 86400.0)) in
    let z = days + 719468 in
    let era = z / 146097 in
    let doe = z - (era * 146097) in
    let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
    let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
    let mp = ((5 * doy) + 2) / 153 in
    let d = doy - (((153 * mp) + 2) / 5) + 1 in
    let m = if mp < 10 then mp + 3 else mp - 9 in
    let y = yoe + (era * 400) + if m <= 2 then 1 else 0 in
    ( ((y - 1980) lsl 9) lor (m lsl 5) lor d
    , ((secs / 3600) lsl 11) lor ((secs / 60 mod 60) lsl 5) lor (secs mod 60 / 2) )
;;

(* An entry's times (at [o] in [b]): created, accessed and written now. *)
let set_times b o =
  let date, time = stamp () in
  set16 b (o + 14) time;
  set16 b (o + 16) date;
  set16 b (o + 18) date;
  set16 b (o + 22) time;
  set16 b (o + 24) date
;;

(* A new entry called [name] in the directory at [cluster]. *)
let create t cluster name ~directory ~first_cluster ~size =
  if name = "" || String.contains name '/' then fail (name ^ ": Invalid argument");
  let short, long =
    match exact_short name with
    | Some s -> s, []
    | None ->
      let s = generated_short t cluster name in
      let parts = (String.length name + 12) / 13 in
      s, List.init parts (fun k -> k)
  in
  let slots = free_slots t cluster (List.length long + 1) in
  let sum = checksum short in
  let nparts = List.length long in
  (* The long name's entries, last part first. *)
  List.iteri
    (fun i slot ->
      if i < nparts
      then (
        let part = nparts - 1 - i in
        write_slot t slot (fun b o ->
          Bytes.fill b o 32 '\000';
          set8 b o ((part + 1) lor if part = nparts - 1 then 0x40 else 0);
          set8 b (o + 11) 0x0F;
          set8 b (o + 13) sum;
          List.iteri
            (fun k at ->
              let i = (part * 13) + k in
              let u =
                if i < String.length name
                then Char.code name.[i]
                else if i = String.length name
                then 0
                else 0xFFFF
              in
              set16 b (o + at) u)
            long_offsets)))
    slots;
  let blk, o = List.nth slots nparts in
  write_slot t (blk, o) (fun b o ->
    Bytes.fill b o 32 '\000';
    Bytes.blit short 0 b o 11;
    set8 b (o + 11) (if directory then 0x10 else 0x20);
    set_times b o;
    set16 b (o + 20) (first_cluster lsr 16);
    set16 b (o + 26) first_cluster;
    set32 b (o + 28) size);
  { name
  ; directory
  ; cluster = first_cluster
  ; size
  ; block = blk
  ; offset = o
  ; long_slots = List.filteri (fun i _ -> i < nparts) slots
  }
;;

(* Write [e]'s cluster and size back to its entry. *)
let update t e =
  write_slot t (e.block, e.offset) (fun b o ->
    set16 b (o + 20) (e.cluster lsr 16);
    set16 b (o + 26) e.cluster;
    set32 b (o + 28) (if e.directory then 0 else e.size);
    (* written now *)
    let date, time = stamp () in
    set16 b (o + 22) time;
    set16 b (o + 24) date)
;;

(* Remove [e]'s entries (not its clusters). *)
let unlink t e =
  List.iter (fun slot -> write_slot t slot (fun b o -> set8 b o 0xE5)) ((e.block, e.offset) :: e.long_slots)
;;

(* {1 Paths} *)

(* [path] (absolute, or from [cwd]) as its names from the root, "." and
   ".." resolved. *)
let split ~cwd path =
  let path = if String.length path > 0 && path.[0] = '/' then path else cwd ^ "/" ^ path in
  List.fold_left
    (fun acc name ->
      match name with
      | "" | "." -> acc
      | ".." ->
        (match acc with
         | [] -> []
         | _ :: rest -> rest)
      | name -> name :: acc)
    []
    (String.split_on_char '/' path)
  |> List.rev
;;

type found =
  | Root
  | Entry of { entry : entry; parent : int }

(* What [names] is, or None. *)
let resolve t names =
  let rec go cluster parent = function
    | [] -> Some parent
    | name :: rest ->
      (match lookup t cluster name with
       | None -> None
       | Some e when rest = [] -> Some (Entry { entry = e; parent = cluster })
       | Some e when e.directory -> go e.cluster (Entry { entry = e; parent = cluster }) rest
       | Some _ -> None)
  in
  go t.root_cluster Root names
;;

(* The directory a new [names] would go in, and its last name. *)
let parent_of t names ~path =
  match List.rev names with
  | [] -> fail (path ^ ": Is a directory")
  | name :: rev_dir ->
    (match resolve t (List.rev rev_dir) with
     | Some Root -> t.root_cluster, name
     | Some (Entry { entry; _ }) when entry.directory -> entry.cluster, name
     | _ -> fail (path ^ ": No such file or directory"))
;;

let dir_cluster t = function
  | Root -> t.root_cluster
  | Entry { entry; _ } -> entry.cluster
;;

let make_directory t names ~path =
  if resolve t names <> None then fail (path ^ ": File exists");
  let parent, name = parent_of t names ~path in
  let c = allocate ~zero:true t ~after:0 in
  let dot b o name cluster =
    Bytes.fill b o 32 '\000';
    Bytes.blit_string (name ^ String.make (11 - String.length name) ' ') 0 b o 11;
    set8 b (o + 11) 0x10;
    set_times b o;
    set16 b (o + 20) (cluster lsr 16);
    set16 b (o + 26) cluster
  in
  write_slot t (cluster_block t c, 0) (fun b o -> dot b o "." c);
  write_slot t (cluster_block t c, 32) (fun b o ->
    dot b o ".." (if parent = t.root_cluster then 0 else parent));
  ignore (create t parent name ~directory:true ~first_cluster:c ~size:0)
;;

let remove t names ~path =
  match resolve t names with
  | Some (Entry { entry; _ }) when not entry.directory ->
    unlink t entry;
    free_chain t entry.cluster
  | Some _ -> fail (path ^ ": Is a directory")
  | None -> fail (path ^ ": No such file or directory")
;;

let remove_directory t names ~path =
  match resolve t names with
  | Some (Entry { entry; _ }) when entry.directory ->
    if list t entry.cluster <> [] then fail (path ^ ": Directory not empty");
    unlink t entry;
    free_chain t entry.cluster
  | Some Root -> fail (path ^ ": Device or resource busy")
  | Some _ -> fail (path ^ ": Not a directory")
  | None -> fail (path ^ ": No such file or directory")
;;

let rename t src dst ~path =
  match resolve t src with
  | None | Some Root -> fail (path ^ ": No such file or directory")
  | Some (Entry { entry; parent = old_parent }) ->
    (match resolve t dst with
     | Some (Entry { entry = existing; _ })
       when existing.block = entry.block && existing.offset = entry.offset -> ()
     | Some (Entry { entry = existing; _ }) ->
       if existing.directory then fail (path ^ ": Is a directory");
       unlink t existing;
       free_chain t existing.cluster
     | Some Root -> fail (path ^ ": Is a directory")
     | None -> ());
    let parent, name = parent_of t dst ~path in
    if
      match resolve t dst with
      | Some (Entry { entry = same; _ }) -> same.block = entry.block && same.offset = entry.offset
      | _ -> false
    then ()
    else (
    unlink t entry;
    ignore
      (create t parent name ~directory:entry.directory ~first_cluster:entry.cluster ~size:entry.size);
    (* A directory moved: its "..". *)
    if entry.directory && parent <> old_parent
    then
      write_slot t (cluster_block t entry.cluster, 32) (fun b o ->
        let p = if parent = t.root_cluster then 0 else parent in
        set16 b (o + 20) (p lsr 16);
        set16 b (o + 26) p))
;;

(* {1 Reading and writing a file's bytes} *)

(* The [k]th cluster of [e]'s chain, extending it if [extend]. *)
let nth_cluster t e k ~extend =
  if e.cluster < 2
  then
    if extend
    then (
      e.cluster <- allocate t ~after:0;
      update t e)
    else fail "past the end";
  let rec go c k =
    if k = 0
    then c
    else (
      match next t c with
      | Some n -> go n (k - 1)
      | None -> if extend then go (allocate t ~after:c) (k - 1) else fail "past the end")
  in
  go e.cluster k
;;

(* The block holding byte [pos] of [e]. *)
let block_of t e pos ~extend =
  let per = cluster_bytes t in
  cluster_block t (nth_cluster t e (pos / per) ~extend) + (pos mod per / block_size)
;;

(* Truncate [e] to nothing. *)
let truncate t e =
  free_chain t e.cluster;
  e.cluster <- 0;
  e.size <- 0;
  update t e
;;
