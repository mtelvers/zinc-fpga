(* Small primitives in the core: let rec's dummies, domain-local storage,
   Obj, int64_float_of_bits, float arrays made, Array.blit both ways,
   named values. *)
let rec ones = 1 :: twos
and twos = 2 :: ones

let rec take n l = if n = 0 then [] else match l with x :: r -> x :: take (n - 1) r | [] -> []
let key = Domain.DLS.new_key (fun () -> 5)
let before = Domain.DLS.get key
let () = Domain.DLS.set key 7
let after = Domain.DLS.get key
let tags = Obj.tag (Obj.repr "x"), Obj.tag (Obj.repr 1), Obj.tag (Obj.repr (fun x -> x + 1))
let one = Int64.float_of_bits 0x3FF0000000000000L
let floats = Float.Array.length (Float.Array.create 3)
let a = Array.init 8 (fun i -> i)
let () = Array.blit a 0 a 2 5
let up = Array.to_list a
let b = Array.init 8 (fun i -> i)
let () = Array.blit b 3 b 1 4
let down = Array.to_list b
let () = Callback.register "zinc" 42

let () =
  let t1, t2, t3 = tags in
  let show l = String.concat "," (List.map string_of_int l) in
  Printf.printf
    "%s | %d %d | %d %d %d | %b | %d | %s | %s\n"
    (show (take 5 ones))
    before
    after
    t1
    t2
    t3
    (one = 1.0)
    floats
    (show up)
    (show down)
;;
