(* Exceptions: raise, handlers, nesting, unwinding through calls, and
   Division_by_zero from the division instructions. *)
external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( / ) : int -> int -> int = "%divint"
external ( mod ) : int -> int -> int = "%modint"
external ( > ) : int -> int -> bool = "%greaterthan"
external raise : exn -> 'a = "%raise"

exception E of int
exception F

let check x = if x > 5 then raise (E x) else x
let r1 = try check 10 with E n -> n + 1
let r2 = try check 1 with E _ -> 0
let rec deep n = if n > 0 then deep (n - 1) + 1 else raise F
let r3 = try deep 20 with F -> 100
let r4 = try (try raise F with E n -> n) with F -> 7
let r5 = try 1 / 0 with Division_by_zero -> 99
let r6 = 100 / 7
let r7 = -100 / 7
let r8 = 100 mod 7
let r9 = -100 mod 7
let r10 = 100 mod -7
