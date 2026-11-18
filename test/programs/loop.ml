(* A while loop over a reference: sum of 1..10. *)
type 'a ref = { mutable contents : 'a }

external ref : 'a -> 'a ref = "%makemutable"
external ( ! ) : 'a ref -> 'a = "%field0"
external ( := ) : 'a ref -> 'a -> unit = "%setfield0"
external incr : int ref -> unit = "%incr"
external ( + ) : int -> int -> int = "%addint"
external ( <= ) : int -> int -> bool = "%lessequal"

let sum =
  let total = ref 0 in
  let i = ref 1 in
  while !i <= 10 do
    total := !total + !i;
    incr i
  done;
  !total
