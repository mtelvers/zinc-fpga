(* Files on the SD card's FAT32 partition (Fw_fat over Fw_sd), for a core
   without a host: the primitives' fallbacks (Zinc_isa.Primitive.Firmware:
   the core calls them, standalone, for what it can't do itself, the
   console's and the image's files being its own). Their semantics are the
   C runtime's: errors are Sys_error "<path>: <strerror>".

   A file opened here has a descriptor from [first_fd]; its channel is the
   core's ([custom_channel; fd; buffered], made by the core's
   caml_ml_open_descriptor_in/out). Writes go through a block cache per
   file, written back on flush, close or seek (and as the file moves on to
   another block); the entry's size is written then too. *)

let first_fd = 64
let max_files = 32

(* {1 The file system} *)

let none _ _ = raise (Sys_error "no file system")
let device = ref { Fw_fat.read = none; write = none }
let mounted : Fw_fat.t option ref = ref None

(* The device: the SD card (firmware.ml), or an image in tests. *)
let use_device dev =
  device := dev;
  mounted := None
;;

let fs () =
  match !mounted with
  | Some t -> t
  | None ->
    let t = Fw_fat.mount !device in
    mounted := Some t;
    t
;;

let cwd = ref []
let names path = Fw_fat.split ~cwd:("/" ^ String.concat "/" !cwd) path
let no_such path = raise (Sys_error (path ^ ": No such file or directory"))
let bad_fd () = raise (Sys_error "Bad file descriptor")

(* {1 Open files} *)

type file =
  { entry : Fw_fat.entry
  ; mutable pos : int
  ; readable : bool
  ; writable : bool
  ; append : bool
  ; buf : Bytes.t
  ; mutable buf_block : int (* -1: none *)
  ; mutable dirty : bool
  ; mutable entry_dirty : bool
  }

let files : file option array = Array.make max_files None

let file fd =
  if fd < first_fd || fd >= first_fd + max_files
  then bad_fd ()
  else (
    match files.(fd - first_fd) with
    | Some f -> f
    | None -> bad_fd ())
;;

let flush_block t f =
  if f.dirty
  then (
    t.Fw_fat.dev.write f.buf_block f.buf;
    f.dirty <- false)
;;

let sync f =
  let t = fs () in
  flush_block t f;
  if f.entry_dirty
  then (
    Fw_fat.update t f.entry;
    f.entry_dirty <- false)
;;

let load t f blk =
  if f.buf_block <> blk
  then (
    flush_block t f;
    t.Fw_fat.dev.read blk f.buf;
    f.buf_block <- blk)
;;

let read_bytes f dst ofs len =
  let t = fs () in
  let n = max 0 (min len (f.entry.size - f.pos)) in
  let done_ = ref 0 in
  while !done_ < n do
    let blk = Fw_fat.block_of t f.entry f.pos ~extend:false in
    load t f blk;
    let at = f.pos mod Fw_fat.block_size in
    let k = min (n - !done_) (Fw_fat.block_size - at) in
    Bytes.blit f.buf at dst (ofs + !done_) k;
    f.pos <- f.pos + k;
    done_ := !done_ + k
  done;
  n
;;

let write_bytes f src ofs len =
  if not f.writable then bad_fd ();
  let t = fs () in
  if f.append then f.pos <- f.entry.size;
  let done_ = ref 0 in
  while !done_ < len do
    let blk = Fw_fat.block_of t f.entry f.pos ~extend:true in
    load t f blk;
    let at = f.pos mod Fw_fat.block_size in
    let k = min (len - !done_) (Fw_fat.block_size - at) in
    Bytes.blit src (ofs + !done_) f.buf at k;
    f.dirty <- true;
    f.pos <- f.pos + k;
    done_ := !done_ + k;
    if f.pos > f.entry.size
    then (
      f.entry.size <- f.pos;
      f.entry_dirty <- true)
  done
;;

(* {1 Opening and closing} *)

(* Open_rdonly 0, Open_wronly 1, Open_append 2, Open_creat 3, Open_trunc 4,
   Open_excl 5, ... (Stdlib.open_flag). *)
let sys_open (path : string) (flags : int list) (_perm : int) : int =
  let has f = List.mem f flags in
  let t = fs () in
  let names = names path in
  let entry =
    match Fw_fat.resolve t names with
    | Some Fw_fat.Root -> raise (Sys_error (path ^ ": Is a directory"))
    | Some (Fw_fat.Entry { entry; _ }) ->
      if entry.directory then raise (Sys_error (path ^ ": Is a directory"));
      if has 3 && has 5 then raise (Sys_error (path ^ ": File exists"));
      if has 4 && (has 1 || has 2) then Fw_fat.truncate t entry;
      entry
    | None ->
      if not (has 3) then no_such path;
      let parent, name = Fw_fat.parent_of t names ~path in
      Fw_fat.create t parent name ~directory:false ~first_cluster:0 ~size:0
  in
  let rec slot k =
    if k = max_files
    then raise (Sys_error (path ^ ": Too many open files"))
    else (
      match files.(k) with
      | None -> k
      | Some _ -> slot (k + 1))
  in
  let k = slot 0 in
  files.(k)
  <- Some
       { entry
       ; pos = 0
       ; readable = not (has 1)
       ; writable = has 1 || has 2
       ; append = has 2
       ; buf = Bytes.create Fw_fat.block_size
       ; buf_block = -1
       ; dirty = false
       ; entry_dirty = false
       };
  first_fd + k
;;

let close fd =
  let f = file fd in
  sync f;
  files.(fd - first_fd) <- None
;;

let sys_close (fd : int) : unit = close fd

(* {1 Channels} *)

let fd_of (chan : Obj.t) : int = Obj.obj (Obj.field chan 1)
let channel chan = file (fd_of chan)

let input (chan : Obj.t) (buf : Bytes.t) (ofs : int) (len : int) : int =
  read_bytes (channel chan) buf ofs len
;;

let one = Bytes.create 1

let input_char (chan : Obj.t) : int =
  if read_bytes (channel chan) one 0 1 = 0 then raise End_of_file else Char.code (Bytes.get one 0)
;;

(* As caml_ml_input_scan_line: n > 0, a line of n bytes (its newline
   included) is ready; n < 0, -n bytes are but no newline among them; 0,
   the end of the file. Looks at most 65536 bytes ahead. *)
(* The console (fd 0, standalone: stdio is the console): how many
   characters of the line editor's line, once Enter ends it, are still to be
   read (Io_map.tty_line), which the core's own caml_ml_input then reads; 0
   until then. Set by firmware.ml (it reads the board). *)
let console_line : (unit -> int) ref = ref (fun () -> bad_fd ())

let console_scan_line () =
  (* polls: Ctrl-C still breaks in *)
  let rec wait () =
    let n = !console_line () in
    if n = 0 then wait () else n
  in
  wait ()
;;

let input_scan_line (chan : Obj.t) : int =
  if fd_of chan = 0
  then console_scan_line ()
  else
  let f = channel chan in
  let start = f.pos in
  let limit = min f.entry.size (start + 65536) in
  let rec scan n =
    if start + n >= limit
    then n
    else if read_bytes f one 0 1 = 1 && Bytes.get one 0 = '\n'
    then n + 1
    else scan (n + 1)
  in
  let n = scan 0 in
  f.pos <- start;
  if n = 0
  then 0
  else (
    (* found a newline at its end? *)
    f.pos <- start + n - 1;
    let newline = read_bytes f one 0 1 = 1 && Bytes.get one 0 = '\n' in
    f.pos <- start;
    if newline then n else -n)
;;

(* stdout and stderr here (the core writes them itself while the console
   is stdio): the console's keyboard is raw (Graphics's events, stdio 0),
   but the screen is still the place for output. Fw_entries sets it. *)
let console_output : (Bytes.t -> int -> int -> unit) ref = ref (fun _ _ _ -> bad_fd ())
let is_console chan = let fd = fd_of chan in fd = 1 || fd = 2

let output (chan : Obj.t) (buf : Bytes.t) (ofs : int) (len : int) : unit =
  if is_console chan then !console_output buf ofs len else write_bytes (channel chan) buf ofs len
;;

let output_char (chan : Obj.t) (c : int) : unit =
  Bytes.set one 0 (Char.unsafe_chr c);
  if is_console chan then !console_output one 0 1 else write_bytes (channel chan) one 0 1
;;

let flush (chan : Obj.t) : unit = if not (is_console chan) then sync (channel chan)

let close_channel (chan : Obj.t) : unit =
  let fd = fd_of chan in
  if fd >= 0
  then (
    close fd;
    Obj.set_field chan 1 (Obj.repr (-1)))
;;

let seek (chan : Obj.t) (pos : int) : unit =
  let f = channel chan in
  if pos < 0 then raise (Sys_error "Invalid argument");
  sync f;
  f.pos <- pos
;;

let pos (chan : Obj.t) : int = (channel chan).pos
let size (chan : Obj.t) : int = (channel chan).entry.size
let seek_64 chan (pos : int64) = seek chan (Int64.to_int pos)
let pos_64 chan : int64 = Int64.of_int (pos chan)
let size_64 chan : int64 = Int64.of_int (size chan)

(* {1 The file system's primitives} *)

let file_exists (path : string) : bool =
  match Fw_fat.resolve (fs ()) (names path) with
  | Some _ -> true
  | None -> false
  | exception Sys_error _ -> false
;;

let is_directory (path : string) : bool =
  match Fw_fat.resolve (fs ()) (names path) with
  | Some Fw_fat.Root -> true
  | Some (Fw_fat.Entry { entry; _ }) -> entry.directory
  | None -> no_such path
;;

let is_regular_file (path : string) : bool =
  match Fw_fat.resolve (fs ()) (names path) with
  | Some Fw_fat.Root -> false
  | Some (Fw_fat.Entry { entry; _ }) -> not entry.directory
  | None -> no_such path
;;

let remove (path : string) : unit = Fw_fat.remove (fs ()) (names path) ~path

let rename (src : string) (dst : string) : unit =
  Fw_fat.rename (fs ()) (names src) (names dst) ~path:src
;;

let mkdir (path : string) (_perm : int) : unit = Fw_fat.make_directory (fs ()) (names path) ~path
let rmdir (path : string) : unit = Fw_fat.remove_directory (fs ()) (names path) ~path

let read_directory (path : string) : string array =
  let t = fs () in
  match Fw_fat.resolve t (names path) with
  | Some found when (match found with Fw_fat.Root -> true | Fw_fat.Entry { entry; _ } -> entry.directory) ->
    Array.of_list (List.map (fun (e : Fw_fat.entry) -> e.name) (Fw_fat.list t (Fw_fat.dir_cluster t found)))
  | Some _ -> raise (Sys_error (path ^ ": Not a directory"))
  | None -> no_such path
;;

let getcwd () : string = "/" ^ String.concat "/" !cwd

let chdir (path : string) : unit =
  let n = names path in
  if not (is_directory path) then raise (Sys_error (path ^ ": Not a directory"));
  cwd := n
;;
