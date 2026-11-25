(* OCaml 5 effect handlers: PERFORM, RESUME, RESUMETERM and REPERFORMTERM,
   with fibers switching stacks, and the collector running while some are
   suspended. *)

open Effect
open Effect.Deep

type _ Effect.t += Get : int t | Put : int -> unit t | Ask : string t

let say s = print_string s; print_newline ()
let say_int s n = print_string s; print_int n; print_newline ()

(* State: a counter threaded through Get and Put. *)
let state (init : int) f =
  let r = ref init in
  try_with f ()
    { effc =
        (fun (type a) (e : a t) ->
          match e with
          | Get -> Some (fun (k : (a, _) continuation) -> continue k !r)
          | Put n -> Some (fun (k : (a, _) continuation) -> r := n; continue k ())
          | _ -> None)
    }

let counter () =
  for _ = 1 to 10 do
    perform (Put (perform Get + 1))
  done;
  perform Get

(* match_with: the value, exception and effect cases. *)
let handle f =
  match_with f ()
    { retc = (fun v -> "returned " ^ string_of_int v)
    ; exnc = (fun e -> "raised " ^ Printexc.to_string e)
    ; effc =
        (fun (type a) (e : a t) ->
          match e with
          | Ask -> Some (fun (k : (a, _) continuation) -> continue k "forty-two")
          | _ -> None)
    }

exception Boom of int

(* Generators: suspended fibers holding heap data across collections. *)
type _ Effect.t += Yield : int list -> unit t

let generate n =
  let rec go i =
    if i < n then (perform (Yield (List.init 20 (fun j -> i + j))); go (i + 1))
  in
  go 0

let sum_generated n =
  let total = ref 0 in
  try_with generate n
    { effc =
        (fun (type a) (e : a t) ->
          match e with
          | Yield l ->
            Some
              (fun (k : (a, _) continuation) ->
                (* Garbage, so that collections happen while the generator
                   is suspended. *)
                let junk = Array.make 700 l in
                total := !total + List.fold_left ( + ) 0 l + Array.length junk;
                continue k ())
          | _ -> None)
    }
  |> ignore;
  !total

let () =
  say_int "counter: " (state 5 counter);
  say (handle (fun () -> String.length (perform Ask)));
  say (handle (fun () -> raise (Boom 7)));
  say (handle (fun () -> 99));
  (* Nested: Get and Put pass through the inner handler (REPERFORMTERM). *)
  say_int "nested: " (state 100 (fun () -> String.length (handle (fun () -> perform Get))));
  (* discontinue: raise inside the fiber, caught there. *)
  let r =
    try_with
      (fun () -> try perform Get with Boom n -> n * 2)
      ()
      { effc =
          (fun (type a) (e : a t) ->
            match e with
            | Get -> Some (fun (k : (a, _) continuation) -> discontinue k (Boom 21))
            | _ -> None)
      }
  in
  say_int "discontinue: " r;
  (* Unhandled at top level. *)
  (match perform Get with
   | _ -> say "no!"
   | exception Unhandled _ -> say "unhandled Get");
  (* Unhandled in a fiber whose handler doesn't know it: raised in the
     fiber, where it can be caught. *)
  say (handle (fun () -> try perform Get with Unhandled _ -> 5));
  (* Resuming twice. *)
  (match
     try_with
       (fun () -> perform Get)
       ()
       { effc =
           (fun (type a) (e : a t) ->
             match e with
             | Get ->
               Some
                 (fun (k : (a, _) continuation) ->
                   let v = continue k 1 in
                   v + continue k 2)
             | _ -> None)
       }
   with
   | _ -> say "resumed twice!"
   | exception Continuation_already_resumed -> say "already resumed");
  (* Shallow handlers: a fiber stepped one effect at a time. *)
  let rec step : (int, int) Shallow.continuation -> int -> int -> int = fun k v n ->
    Shallow.continue_with k v
      { retc = (fun r -> r + n)
      ; exnc = raise
      ; effc =
          (fun (type a) (e : a t) ->
            match e with
            | Get -> Some (fun (k : (a, _) Shallow.continuation) -> step k n (n + 1))
            | _ -> None)
      }
  in
  say_int "shallow: " (step (Shallow.fiber (fun x -> x + perform Get + perform Get)) 10 1);
  say_int "generated: " (sum_generated 40);
  (* Many fibers in turn: each slot is freed when its fiber finishes. *)
  let n = ref 0 in
  for i = 1 to 50 do
    n := !n + state i (fun () -> perform Get)
  done;
  say_int "fibers: " !n
