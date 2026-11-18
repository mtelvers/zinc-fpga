(* Uses another compilation unit's values. *)
external ( + ) : int -> int -> int = "%addint"
let r = ModA.f 1 + ModA.x
