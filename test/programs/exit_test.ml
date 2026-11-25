(* Calls exit, which leaves the core waiting on the caml_sys_exit host call. *)
external sys_exit : int -> 'a = "caml_sys_exit"

let () = sys_exit 3
