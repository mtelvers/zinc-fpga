(* Recursive functions: closures, application and return. *)
external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( < ) : int -> int -> bool = "%lessthan"

let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)
let result = fib 10
