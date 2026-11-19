(* Mutable records, arrays and strings. *)
external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( < ) : int -> int -> bool = "%lessthan"
external array_length : int array -> int = "%array_length"
external array_get : int array -> int -> int = "%array_unsafe_get"
external array_set : int array -> int -> int -> unit = "%array_unsafe_set"
external string_get : string -> int -> char = "%string_unsafe_get"
external bytes_set : bytes -> int -> char -> unit = "%bytes_unsafe_set"
external bytes_get : bytes -> int -> char = "%bytes_unsafe_get"
external bytes_of_string : string -> bytes = "%bytes_of_string"
external code : char -> int = "%identity"
external unsafe_chr : int -> char = "%identity"

type 'a ref = { mutable contents : 'a }

external ref : 'a -> 'a ref = "%makemutable"
external ( ! ) : 'a ref -> 'a = "%field0"
external ( := ) : 'a ref -> 'a -> unit = "%setfield0"

type counter = { mutable count : int; mutable total : int }

let c = { count = 0; total = 0 }

let () =
  let i = ref 1 in
  while !i < 11 do
    c.count <- c.count + 1;
    c.total <- c.total + !i;
    i := !i + 1
  done

let a = [| 5; 6; 7; 8 |]
let len = array_length a

let () =
  for i = 0 to len - 1 do
    array_set a i (array_get a i + i)
  done

let s = "Hello, ZINC!"
let h = code (string_get s 0)
let z = code (string_get s 7)
let b = bytes_of_string "abcdef"

let () =
  bytes_set b 0 (unsafe_chr (code (bytes_get b 0) - 32));
  bytes_set b 5 'X'

let b0 = code (bytes_get b 0)
let b5 = code (bytes_get b 5)
let b1 = code (bytes_get b 1)
