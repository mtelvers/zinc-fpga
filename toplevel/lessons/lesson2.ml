(* Lesson 2: lists, recursion, pattern matching. #use "lesson2.ml";; *)

let () = Zinc.say {|
Lesson 2: lists and recursion

A list is empty, [], or an element in front of a list: x :: rest.
[match] takes it apart, case by case. [rec] lets a function call itself.

  let rec sum l =
    match l with
    | [] -> 0
    | x :: rest -> x + sum rest;;
  sum [1; 2; 3; 4; 5];;
|};;
let rec sum l =
  match l with
  | [] -> 0
  | x :: rest -> x + sum rest;;
sum [ 1; 2; 3; 4; 5 ];;
let () = Zinc.pause ();;

let () = Zinc.say {|
A classic: the Fibonacci numbers, slowly (each calls itself twice).

  let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2);;
  fib 20;;
|};;
let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2);;
fib 20;;
let () = Zinc.say {|
Try fib 25;; and time it on ZINC. Too slow? Press Ctrl-C to stop it.

The standard library has much of this already:

  List.fold_left (+) 0 [1; 2; 3; 4; 5];;
  List.filter (fun x -> x mod 2 = 0) (List.init 10 Fun.id);;
|};;
List.fold_left ( + ) 0 [ 1; 2; 3; 4; 5 ];;
List.filter (fun x -> x mod 2 = 0) (List.init 10 Fun.id);;
let () = Zinc.say {|
Your turn: [length], [reverse] and [max_of] for lists, with [match].
Then #use "lesson3.ml";; for effects, OCaml 5's newest idea.
|};;
