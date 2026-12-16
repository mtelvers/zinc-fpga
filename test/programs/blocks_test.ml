(* Block, array, atomic, bytes and byte-bigarray primitives in hardware,
   and the cases they leave to the host (float arrays, other bigarray
   kinds, a bad index). Without the standard library. *)
external array_make : int -> 'a -> 'a array = "caml_array_make"
external make_vect : int -> 'a -> 'a array = "caml_make_vect"
external array_sub : 'a array -> int -> int -> 'a array = "caml_array_sub"
external array_fill : 'a array -> int -> int -> 'a -> unit = "caml_array_fill"
external obj_dup : 'a -> 'a = "caml_obj_dup"
external load_field : 'a -> int -> 'b = "caml_atomic_load_field"
external fetch_add_field : 'a -> int -> int -> int = "caml_atomic_fetch_add_field"
external cas_field : 'a -> int -> 'b -> 'b -> bool = "caml_atomic_cas_field"
external create_bytes : int -> bytes = "caml_create_bytes"
external fill_bytes : bytes -> int -> int -> char -> unit = "caml_fill_bytes"
external to_string : bytes -> string = "%bytes_to_string"
external ba_create : int -> int -> int array -> 'a = "caml_ba_create"
external ba_dim_1 : 'a -> int = "caml_ba_dim_1"
external ba_set_1 : 'a -> int -> int -> unit = "caml_ba_set_1"
external ba_get_1 : 'a -> int -> int = "caml_ba_get_1"
external ba_set_int32 : 'a -> int -> int32 -> unit = "caml_ba_set_1"
external ba_get_int32 : 'a -> int -> int32 = "caml_ba_get_1"
external ( + ) : int -> int -> int = "%addint"

type r = { mutable count : int; mutable other : int }

let a = array_make 5 7
let empty = make_vect 0 'x'
let boxed = array_make 3 (Some 1)
let floats = array_make 2 1.5 (* the host's *)
let sub = array_sub a 1 3
let () = array_fill a 2 2 9
let filled = a
let sub_empty = array_sub a 2 0
let tuple = obj_dup (1, "x", 3)
let r = { count = 10; other = 0 }
let old = fetch_add_field r 0 5
let swapped = cas_field r 0 15 20
let not_swapped = cas_field r 0 99 1
let now = load_field r 0
let s = create_bytes 10
let () = fill_bytes s 0 10 'a'
let () = fill_bytes s 3 4 'z'
let filled_bytes = to_string s
let chars = ba_create 12 0 [| 6 |]
let () = ba_set_1 chars 0 65
let () = ba_set_1 chars 5 70
let () = ba_set_1 chars 2 67
let dim = ba_dim_1 chars
let got = ba_get_1 chars 0 + ba_get_1 chars 2 + ba_get_1 chars 5
let bad = try ba_set_1 chars 6 0; 0 with _ -> 1
let ints = ba_create 6 0 [| 3 |] (* int32: the host's *)
let () = ba_set_int32 ints 1 1000l
let got_int = ba_get_int32 ints 1
