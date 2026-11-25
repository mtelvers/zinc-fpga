(* Recursion far deeper than the stack: Stack_overflow, which is caught. *)
external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( = ) : int -> int -> bool = "%equal"

let rec deep n = if n = 0 then 0 else 1 + deep (n - 1)
let r = try deep 1_000_000 with Stack_overflow -> -1
let after = deep 100 (* the stack works again afterwards *)
