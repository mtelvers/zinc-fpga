(* Lesson 3: effects (OCaml 5). #use "lesson3.ml";; *)

let () = Zinc.say {|
Lesson 3: effects

An effect is like an exception that can come back: [perform] asks a
question, and a handler up the stack answers it, then the computation
carries on. ZINC runs this in its hardware: each handler a fibre.

  type _ Effect.t += Ask : string -> int Effect.t;;
  let sum_of_two () =
    let a = Effect.perform (Ask "first") in
    let b = Effect.perform (Ask "second") in
    a + b;;
|};;
type _ Effect.t += Ask : string -> int Effect.t;;
let sum_of_two () =
  let a = Effect.perform (Ask "first") in
  let b = Effect.perform (Ask "second") in
  a + b;;
let () = Zinc.pause ();;

let () = Zinc.say {|
The handler: for each Ask, answer with the question's length.

  let answer f =
    Effect.Deep.match_with f ()
      { retc = (fun v -> v); exnc = raise;
        effc = (fun (type a) (e : a Effect.t) -> match e with
          | Ask q -> Some (fun (k : (a, _) Effect.Deep.continuation) ->
              Effect.Deep.continue k (String.length q))
          | _ -> None) };;
  answer sum_of_two;;
|};;
let answer f =
  Effect.Deep.match_with f ()
    { retc = (fun v -> v)
    ; exnc = raise
    ; effc =
        (fun (type a) (e : a Effect.t) ->
          match e with
          | Ask q ->
            Some (fun (k : (a, _) Effect.Deep.continuation) -> Effect.Deep.continue k (String.length q))
          | _ -> None)
    };;
answer sum_of_two;;
let () = Zinc.say {|
"first" has 5 letters and "second" 6: 11. Change the handler to answer
differently, without touching sum_of_two. Eio builds its fibres, network
and files on just this. Then #use "lesson4.ml";; for files.
|};;
