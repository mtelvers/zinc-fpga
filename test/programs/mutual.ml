(* Mutually recursive functions: one closure block with infix closures. *)
external ( - ) : int -> int -> int = "%subint"
external ( = ) : int -> int -> bool = "%equal"

let rec even n = if n = 0 then true else odd (n - 1)
and odd n = if n = 0 then false else even (n - 1)

let r1 = even 10
let r2 = odd 7
let r3 = even 7
