open! Base
open Zinc_host

let run name =
  let t =
    Lockstep.run
      ~byte:("programs/" ^ name ^ ".byte")
      ~trace:("programs/" ^ name ^ ".trace")
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome), ~~(t.cycles : int)];
  t
;;

let%expect_test "arith: let x = 1 + 2 * 3" =
  let t = run "arith" in
  Stdio.print_s [%sexp (Lockstep.global t 12 : Lockstep.value)];
  [%expect {|
    ((Matched (steps 10)) (t.cycles 31))
    (Block (tag 0) (fields ((Int 7))))
    |}]
;;

let%expect_test "intops: arithmetic, logic, shifts and an if" =
  let t = run "intops" in
  Stdio.print_s [%sexp (Lockstep.global t 12 : Lockstep.value)];
  [%expect {|
    ((Matched (steps 36)) (t.cycles 118))
    (Block (tag 0)
     (fields ((Int 42) (Int 168) (Int 173) (Int -86) (Int 0) (Int -22))))
    |}]
;;

let%expect_test "loop: while loop over refs" =
  let t = run "loop" in
  Stdio.print_s [%sexp (Lockstep.global t 12 : Lockstep.value)];
  [%expect {|
    ((Matched (steps 113)) (t.cycles 351))
    (Block (tag 0) (fields ((Int 55))))
    |}]
;;
