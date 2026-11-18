(* Integer operations and a conditional, without the standard library. *)
external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( ~- ) : int -> int = "%negint"
external ( < ) : int -> int -> bool = "%lessthan"
external ( = ) : int -> int -> bool = "%equal"
external not : bool -> bool = "%boolnot"
external ( land ) : int -> int -> int = "%andint"
external ( lor ) : int -> int -> int = "%orint"
external ( lxor ) : int -> int -> int = "%xorint"
external ( lsl ) : int -> int -> int = "%lslint"
external ( lsr ) : int -> int -> int = "%lsrint"
external ( asr ) : int -> int -> int = "%asrint"

let a = 100 - 58
let b = if a < 50 then a lsl 2 else a asr 1
let c = (a land 0xF0) lor (b lxor 5)
let d = -(c lsr 1)
let e = not (a = 42)
let f = d asr 2
