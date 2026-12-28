(* Lesson 1: values and functions. #use "lesson1.ml";; *)

let () = Zinc.say {|
Lesson 1: values and functions

OCaml works out every value's type for itself. Each line below is a
phrase, as you'd type it; the toplevel answers with the name, type and
value.

  let answer = 6 * 7;;
|};;
let answer = 6 * 7;;
let () = Zinc.say {|
Strings, floats (their operators have a dot) and booleans:

  let greeting = "Hello, " ^ "ZINC";;
  let area = 3.14159 *. 2.0 *. 2.0;;
  let big = answer > 40;;
|};;
let greeting = "Hello, " ^ "ZINC";;
let area = 3.14159 *. 2.0 *. 2.0;;
let big = answer > 40;;
let () = Zinc.pause ();;

let () = Zinc.say {|
A function: [let] with arguments. No brackets round the arguments.

  let square x = x * x;;
  square 12;;
|};;
let square x = x * x;;
square 12;;
let () = Zinc.say {|
Its type, int -> int, says it takes an int and gives an int. Try
  square 1.5;;
and read the error: ints and floats don't mix.

Functions are values too: [List.map] applies one to every element.

  List.map square [1; 2; 3; 4];;
|};;
List.map square [ 1; 2; 3; 4 ];;
let () = Zinc.say {|
Your turn: write [cube], and a function [hypot a b] for floats.
Then #use "lesson2.ml";; for lists and recursion.
|};;
