(* The answers to Primitive.Static's primitives, worked out when the image
   is built: each is run as the host would run it (Host_calls), allocating
   into the layout's static area, and its answer goes in the area's table
   for the core to return (src/core.ml). The collector never moves the
   static area's blocks; they point at nothing outside it. *)

open! Base
open Zinc_isa

let add ?(environment = Host_calls.board_environment) ?(files = []) (image : Image.t) =
  let layout = image.layout in
  if layout.static_words = 0
  then image
  else (
    let base = Layout.static_base layout in
    let limit = base + layout.static_words in
    let static = Hashtbl.create (module Int) in
    let data = Hashtbl.create (module Int) in
    List.iter image.data ~f:(fun (a, v) -> Hashtbl.set data ~key:a ~data:v);
    let read_word a =
      if a >= base && a < limit
      then Option.value (Hashtbl.find static a) ~default:0
      else Option.value (Hashtbl.find data a) ~default:(Layout.val_int 0)
    in
    let write_word a v =
      if a >= base && a < limit
      then Hashtbl.set static ~key:a ~data:v
      else if a = Layout.host_root_word
      then () (* where the host caches the bytecode sections: no need here *)
      else failwith (Printf.sprintf "static answers: a write outside the static area (%d)" a)
    in
    let memory =
      { Host_calls.read_word
      ; write_word
      ; write_code = (fun _ _ -> failwith "static answers: a code write")
      }
    in
    let output = { Host_calls.write = (fun ~fd:_ _ -> ()); flush = (fun ~fd:_ -> ()) } in
    if Array.length image.primitives > Primitive.Static.max_primitives
    then failwith "static answers: too many primitives";
    let heap = ref (base + Primitive.Static.first_free) in
    let alloc ~tag fields =
      let block = !heap in
      write_word block (Layout.header ~size:(List.length fields) ~tag);
      List.iteri fields ~f:(fun n v -> write_word (block + 1 + n) v);
      heap := block + 1 + List.length fields;
      Layout.pointer_of_word (block + 1)
    in
    let string s = alloc ~tag:Layout.string_tag (Array.to_list (Image.string_body s)) in
    write_word
      (base + Primitive.Static.environment_slot)
      (alloc
         ~tag:0
         (List.concat_map environment.getenv ~f:(fun (name, value) -> [ string name; string value ])));
    (* Files, their directories, and their read positions. *)
    write_word
      (base + Primitive.Static.files_slot)
      (alloc ~tag:0 (List.concat_map files ~f:(fun (path, contents) -> [ string path; string contents ])));
    let directories =
      List.map files ~f:(fun (path, _) -> Stdlib.Filename.dirname path)
      |> List.dedup_and_sort ~compare:String.compare
    in
    write_word
      (base + Primitive.Static.directories_slot)
      (alloc
         ~tag:0
         (List.concat_map directories ~f:(fun dir ->
            let names =
              List.filter_map files ~f:(fun (path, _) ->
                if String.equal (Stdlib.Filename.dirname path) dir
                then Some (Stdlib.Filename.basename path)
                else None)
            in
            [ string dir
            ; (if List.is_empty names then Layout.atom 0 else alloc ~tag:0 (List.map names ~f:string))
            ])));
    write_word (base + Primitive.Static.code_top) (Layout.val_int (Array.length image.code));
    Option.iter image.firmware ~f:(fun f ->
      List.iteri Primitive.Firmware.entries ~f:(fun k _ ->
        write_word
          (base + Primitive.Static.firmware_stubs + k)
          (Layout.code_pointer (f.stubs + (k lsl Primitive.Firmware.stub_bits)))));
    write_word (base + Primitive.Static.primitive_count) (Array.length image.primitives);
    let firmware = Option.is_some image.firmware in
    Array.iteri image.primitives ~f:(fun k _ ->
      write_word
        (base + Primitive.Static.primitive_ids + k)
        (Image.primitive_id ~layout ~firmware image.primitives k));
    for k = 0 to Primitive.Static.fd_slots - 1 do
      write_word (base + Primitive.Static.fd_table + (2 * k)) (Layout.val_int (-1) land Layout.mask32);
      write_word (base + Primitive.Static.fd_table + (2 * k) + 1) (Layout.val_int 0)
    done;
    List.iteri Primitive.Static.names ~f:(fun k name ->
      let result, next =
        Host_calls.handle
          ~environment
          ~image:
            { image with
              primitive_at = [ 0, name ]
            ; (* A C_CALL to read the arguments by: they're all unit. *)
              code = [| Opcode.to_int C_CALL1; 0 |]
            }
          ~memory
          ~output
          ~globals:image.globals
          ~pc:0
          ~accu:(Layout.val_int 0)
          ~sp:(Layout.stack_top layout)
          ~heap:!heap
          ~reserved:(limit - !heap)
          ()
      in
      match result with
      | Return v ->
        write_word (base + k) v;
        heap := next
      | _ -> failwith (Printf.sprintf "static answers: %s didn't just return" name));
    (* The predefined exceptions' constructors (and their names) moved here,
       their globals pointing at the copies: then the exceptions made below
       for a standalone core point at nothing the collector moves. *)
    let symb = Bytecode_exe.section image.exe "SYMB" in
    let globals_word = Layout.word_of_pointer image.globals in
    let moved =
      List.init (Image.symb_predefined symb) ~f:(fun k ->
        let ctor = Layout.word_of_pointer (read_word (globals_word + k)) in
        let header = read_word (ctor - 1) in
        let name = Layout.word_of_pointer (read_word ctor) in
        let name_words =
          List.init (Layout.header_size (read_word (name - 1))) ~f:(fun n -> read_word (name + n))
        in
        let name = alloc ~tag:Layout.string_tag name_words in
        let fields =
          List.init (Layout.header_size header - 1) ~f:(fun n -> read_word (ctor + 1 + n))
        in
        globals_word + k, alloc ~tag:(Layout.header_tag header) (name :: fields))
    in
    let failure_ctor =
      List.Assoc.find_exn
        moved
        (globals_word + Option.value_exn (Image.symb_predefined_index symb "Failure"))
        ~equal:Int.equal
    in
    let failure message = alloc ~tag:0 [ failure_ctor; string message ] in
    write_word
      (base + Primitive.Static.failure_generic)
      (failure "a primitive not available without a host");
    Array.iteri image.primitives ~f:(fun k name ->
      if Image.primitive_id ~layout ~firmware image.primitives k >= Primitive.host_base
      then
        write_word
          (base + Primitive.Static.failures + k)
          (failure (name ^ ": not available without a host")));
    (* Every slot of the firmware's tables written, 0 for none: memory isn't
       cleared between images, and a stale slot is a wild jump. *)
    for k = 0 to Primitive.Static.fallback_slots - 1 do
      write_word (base + Primitive.Static.fallbacks + k) 0
    done;
    for k = 0 to Primitive.Static.firmware_slots - 1 do
      if k >= Primitive.Firmware.count || Option.is_none image.firmware
      then write_word (base + Primitive.Static.firmware_stubs + k) 0
    done;
    for k = 0 to Primitive.Static.max_primitives - 1 do
      if k >= Array.length image.primitives
         || Image.primitive_id ~layout ~firmware image.primitives k < Primitive.host_base
      then write_word (base + Primitive.Static.failures + k) 0
    done;
    Option.iter image.firmware ~f:(fun f ->
      List.iter Primitive.fallbacks ~f:(fun (name, _) ->
        let k = Option.value_exn (Primitive.Firmware.fallback_index name) in
        let stub = Layout.code_pointer (f.stubs + (k lsl Primitive.Firmware.stub_bits)) in
        let set id = write_word (base + Primitive.Static.fallbacks + id) stub in
        Option.iter (Primitive.id_of_name name) ~f:(fun id ->
          if id < Primitive.host_base then set id);
        Array.iteri image.primitives ~f:(fun i n ->
          if String.equal n name
             && Image.primitive_id ~layout ~firmware image.primitives i >= Primitive.host_base
          then set (Primitive.host_base + i))));
    let moved_words = Hash_set.of_list (module Int) (List.map moved ~f:fst) in
    { image with
      data =
        List.filter image.data ~f:(fun (a, _) -> not (Hash_set.mem moved_words a))
        @ moved
        @ Hashtbl.to_alist static
    })
;;
