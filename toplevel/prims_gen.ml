(* Every primitive ZINC provides (the core's, its devices', the static
   answers, the firmware's direct entries and fallbacks), for the board
   toplevel's PRIM table: code it #loads finds its primitives there by
   name (Symtable), and the image builder's table renumbers them for the
   core, as for the toplevel's own code. *)
open Zinc_isa

let () =
  List.iter print_endline
    (List.map Primitive.name Primitive.all
     @ List.map Primitive.Device.name Primitive.Device.all
     @ Primitive.Static.names
     @ List.map fst Primitive.fallbacks
     @ Primitive.Firmware.names
     (* Linked but not provided (the host's if any): runtime events'
        cursors, which the standard library's Runtime_events declares (and
        Eio's tracing links). *)
     @ [ "caml_ml_runtime_current_timestamp"
       ; "caml_ml_runtime_events_create_cursor"
       ; "caml_ml_runtime_events_free_cursor"
       ; "caml_ml_runtime_events_read_poll"
       ])
;;
