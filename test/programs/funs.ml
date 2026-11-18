(* Function application in its various forms. *)
external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( = ) : int -> int -> bool = "%equal"

let add3 a b c = a + b + c
let r1 = add3 1 2 3 (* APPLY3 *)
let add4 a b c d = a + b + c + d
let r2 = add4 1 2 3 4 (* PUSH_RETADDR, APPLY 4 *)
let inc = add3 1 0 (* too few arguments: GRAB builds a closure *)
let r3 = inc 41 (* ... which RESTARTs when applied *)
let make_adder n = fun x -> x + n (* CLOSURE over n *)
let add10 = make_adder 10
let r4 = add10 5 (* ENVACC *)
let rec sum_to acc n = if n = 0 then acc else sum_to (acc + n) (n - 1) (* tail call *)
let r5 = sum_to 0 100
let twice f x = f (f x)
let r6 = twice add10 1
let compose f g x = f (g x)
let r7 = compose (add3 1 1) (make_adder 100) 0
