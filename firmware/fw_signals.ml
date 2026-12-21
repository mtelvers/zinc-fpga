(* Signals: caml_install_signal_handler keeps each signal's behaviour (a
   Sys.signal_behavior: Signal_default 0, Signal_ignore 1, or
   Signal_handle f) here, in the firmware's globals, which the collector
   scans; zinc_break is what the core calls when Ctrl-C is pressed (at its
   next polling point, between instructions): SIGINT's handler, if one, then
   the interrupted code resumes with [saved], its accumulator. *)

let sigint = -6
let handlers : (int * Obj.t) list ref = ref []

let rec find signo = function
  | [] -> Obj.repr 0
  | (s, b) :: rest -> if s = signo then b else find signo rest
;;

let install (signo : int) (behaviour : Obj.t) : Obj.t =
  let old = find signo !handlers in
  handlers := (signo, behaviour) :: List.filter (fun (s, _) -> s <> signo) !handlers;
  old
;;

let break (saved : Obj.t) : Obj.t =
  let b = find sigint !handlers in
  if Obj.is_block b then (Obj.obj (Obj.field b 0) : int -> unit) sigint;
  saved
;;
