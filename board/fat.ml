(* Reading FAT32 file systems on the SD card (Microsoft's FAT32 File System
   Specification): directories, with long file names, and files. Read only.

   ZINC's ints have 31 bits: 32-bit fields are read with their top bits
   masked where they can't matter (cluster numbers have 28 bits), and files
   of 1 GB or more aren't handled. *)

type t =
  { first_block : int (* the partition's *)
  ; blocks_per_cluster : int
  ; fat_start : int (* blocks, from the start of the card *)
  ; data_start : int
  ; root_cluster : int
  }

type entry =
  { name : string
  ; directory : bool
  ; cluster : int
  ; size : int
  ; written : int * int (* FAT's date and time *)
  }

(* FAT's date and time as "YYYY-MM-DD HH:MM:SS". *)
let string_of_written (date, time) =
  Printf.sprintf
    "%04d-%02d-%02d %02d:%02d:%02d"
    ((date lsr 9) + 1980)
    ((date lsr 5) land 15)
    (date land 31)
    (time lsr 11)
    ((time lsr 5) land 63)
    ((time land 31) * 2)
;;

let block = Bytes.create Sd.block_size
let byte b o = Char.code (Bytes.get b o)
let le16 b o = byte b o lor (byte b (o + 1) lsl 8)
let le32 b o = le16 b o lor ((le16 b (o + 2) land 0x3FFF) lsl 16)

(* The FAT32 file system in partition [n] (1 to 4) of the card. *)
let mount ?(partition = 1) () =
  Sd.read_block 0 block;
  if byte block 510 <> 0x55 || byte block 511 <> 0xAA then failwith "no partition table";
  let e = 446 + (16 * (partition - 1)) in
  let kind = byte block (e + 4) in
  if kind <> 0x0B && kind <> 0x0C
  then failwith (Printf.sprintf "partition %d isn't FAT32 (type %#x)" partition kind);
  let first_block = le32 block (e + 8) in
  Sd.read_block first_block block;
  if le16 block 11 <> Sd.block_size then failwith "FAT32: blocks aren't 512 bytes";
  let reserved = le16 block 14
  and fats = byte block 16
  and fat_size = le32 block 36 in
  { first_block
  ; blocks_per_cluster = byte block 13
  ; fat_start = first_block + reserved
  ; data_start = first_block + reserved + (fats * fat_size)
  ; root_cluster = le32 block 44
  }
;;

let fat_block = Bytes.create Sd.block_size
let fat_cached = ref (-1)

(* The cluster after [c] in its chain, or None at the end. *)
let next t c =
  let b = t.fat_start + (c / 128) in
  if !fat_cached <> b
  then (
    Sd.read_block b fat_block;
    fat_cached := b);
  let n = le32 fat_block (c mod 128 * 4) land 0x0FFF_FFFF in
  if n >= 0x0FFF_FFF8 || n < 2 then None else Some n
;;

let cluster_block t c = t.data_start + ((c - 2) * t.blocks_per_cluster)

(* Call [f] with each block of the chain from [cluster], in order, until
   it returns false. *)
let iter_blocks t cluster ~f =
  let rec go c =
    let first = cluster_block t c in
    let rec blocks i =
      if i = t.blocks_per_cluster
      then true
      else (
        Sd.read_block (first + i) block;
        f block && blocks (i + 1))
    in
    if blocks 0
    then (
      match next t c with
      | Some c -> go c
      | None -> ())
  in
  go cluster
;;

(* A long name's 13 characters from one entry: UCS-2, kept if Latin-1. *)
let long_name_part b o =
  let buf = Buffer.create 13 in
  List.iter
    (fun at ->
      let u = le16 b (o + at) in
      if u <> 0 && u <> 0xFFFF then Buffer.add_char buf (if u < 256 then Char.chr u else '?'))
    [ 1; 3; 5; 7; 9; 14; 16; 18; 20; 22; 24; 28; 30 ];
  Buffer.contents buf
;;

let short_name b o =
  let part from len = String.trim (Bytes.sub_string b (o + from) len) in
  let base = part 0 8
  and ext = part 8 3 in
  let lower s = if byte b (o + 12) land 0x18 <> 0 then String.lowercase_ascii s else s in
  if ext = "" then lower base else lower base ^ "." ^ lower ext
;;

(* The entries of the directory at [cluster] (the root if not given),
   without "." and "..", deleted entries or the volume label. *)
let list ?cluster t =
  let cluster = Option.value cluster ~default:t.root_cluster in
  let entries = ref [] in
  let long = ref [] in
  iter_blocks t cluster ~f:(fun b ->
    let rec go i =
      if i = Sd.block_size / 32
      then true
      else (
        let o = i * 32 in
        let first = byte b o in
        let attributes = byte b (o + 11) in
        if first = 0
        then false
        else if first = 0xE5
        then (
          long := [];
          go (i + 1))
        else if attributes land 0x3F = 0x0F
        then (
          long := long_name_part b o :: !long;
          go (i + 1))
        else (
          let name = if !long = [] then short_name b o else String.concat "" !long in
          long := [];
          if attributes land 0x08 = 0 && name <> "." && name <> ".."
          then
            entries
            := { name
               ; directory = attributes land 0x10 <> 0
               ; cluster = (le16 b (o + 20) lsl 16) lor le16 b (o + 26)
               ; size = le32 b (o + 28)
               ; written = le16 b (o + 24), le16 b (o + 22)
               }
               :: !entries;
          go (i + 1)))
    in
    go 0);
  List.rev !entries
;;

(* The entry at [path] ("dir/file", from the root; names compared without
   regard to case, as FAT does). *)
let find t path =
  let parts = String.split_on_char '/' path |> List.filter (fun s -> s <> "") in
  let rec go cluster = function
    | [] -> None
    | name :: rest ->
      let lower = String.lowercase_ascii name in
      (match
         List.find_opt (fun e -> String.lowercase_ascii e.name = lower) (list ~cluster t)
       with
       | None -> None
       | Some e when rest = [] -> Some e
       | Some e when e.directory -> go e.cluster rest
       | Some _ -> None)
  in
  go t.root_cluster parts
;;

(* A file's contents. *)
let read t (e : entry) =
  let buf = Bytes.create e.size in
  let filled = ref 0 in
  if e.size > 0
  then
    iter_blocks t e.cluster ~f:(fun b ->
      let n = min Sd.block_size (e.size - !filled) in
      Bytes.blit b 0 buf !filled n;
      filled := !filled + n;
      !filled < e.size);
  Bytes.unsafe_to_string buf
;;

let read_file t path =
  match find t path with
  | Some e when not e.directory -> Some (read t e)
  | _ -> None
;;
