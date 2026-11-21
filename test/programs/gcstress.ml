(* For the board: allocate about 600,000 words, 20 times a semispace, while
   keeping values alive. Too long for an instruction trace, so the results
   are checked by value: see the expected numbers below. *)
external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( = ) : int -> int -> bool = "%equal"

let rec build n acc = if n = 0 then acc else build (n - 1) (n :: acc)

let rec sum l acc =
  match l with
  | [] -> acc
  | x :: t -> sum t (acc + x)
;;

let keep = build 100 [] (* sum 5050 *)

let rec rounds i total =
  if i = 0 then total else rounds (i - 1) (total + sum (build 200 []) 0)
;;

let total = rounds 1000 0 (* 1000 * 20100 = 20100000 *)
let check_keep = sum keep 0 (* 5050 *)
