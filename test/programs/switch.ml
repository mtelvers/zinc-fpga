(* Pattern matching: SWITCH on constructors and on integers. *)
external ( + ) : int -> int -> int = "%addint"
external ( * ) : int -> int -> int = "%mulint"

type shape =
  | Empty
  | Circle of int
  | Rect of int * int
  | Unit_square
  | Square of int

let area = function
  | Empty -> 0
  | Circle r -> 3 * r * r
  | Rect (w, h) -> w * h
  | Unit_square -> 1
  | Square s -> s * s

let total =
  area Empty + area (Circle 2) + area (Rect (3, 4)) + area Unit_square + area (Square 5)

let name = function
  | 0 -> 10
  | 1 -> 11
  | 2 -> 12
  | 3 -> 13
  | 4 -> 14
  | _ -> 99

let names = name 0 + name 2 + name 4 + name 7
