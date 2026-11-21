(* Allocate far more than the heap holds, while keeping a variety of values
   alive across collections: a list, mutually recursive closures (infix
   pointers), a closure over a free variable, a partial application, a string
   and a mutable record. Run with a small semispace so that the collector runs
   many times. *)
external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( = ) : int -> int -> bool = "%equal"
external raise : exn -> 'a = "%raise"

let rec build n acc = if n = 0 then acc else build (n - 1) (n :: acc)

let rec sum l acc =
  match l with
  | [] -> acc
  | x :: t -> sum t (acc + x)
;;

let keep = build 30 []

let rec even n = if n = 0 then true else odd (n - 1)
and odd n = if n = 0 then false else even (n - 1)

let make_adder n = fun x -> x + n
let add7 = make_adder 7
let add3 a b c = a + b + c
let partial = add3 100 200
let s = "this string must survive"

type r = { mutable hits : int; mutable last : int list }

let record = { hits = 0; last = [] }

(* Each round allocates a 40-element list (120 words) and keeps the latest
   one in [record]. *)
let rec rounds i total =
  if i = 0
  then total
  else (
    let l = build 40 [] in
    record.hits <- record.hits + 1;
    record.last <- l;
    rounds (i - 1) (total + sum l 0 + add7 0 + partial 0))
;;

let r1 = rounds 30 0

(* Collect while an exception handler is on the stack, then raise to it. *)
let r2 = try rounds 10 0 + raise Not_found with Not_found -> 1

let check_keep = sum keep 0
let check_even = even 12
let check_odd = odd 9
let check_last = sum record.last 0
let check_add7 = add7 1
let check_partial = partial 3
