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
  Stdio.print_s [%sexp (Lockstep.global t 12 : Heap.value)];
  [%expect {|
    ((Matched (steps 10)) (t.cycles 35))
    (Block (tag 0) (fields ((Int 7))))
    |}]
;;

let%expect_test "intops: arithmetic, logic, shifts and an if" =
  let t = run "intops" in
  Stdio.print_s [%sexp (Lockstep.global t 12 : Heap.value)];
  [%expect {|
    ((Matched (steps 36)) (t.cycles 121))
    (Block (tag 0)
     (fields ((Int 42) (Int 168) (Int 173) (Int -86) (Int 0) (Int -22))))
    |}]
;;

let%expect_test "loop: while loop over refs" =
  let t = run "loop" in
  Stdio.print_s [%sexp (Lockstep.global t 12 : Heap.value)];
  [%expect {|
    ((Matched (steps 113)) (t.cycles 372))
    (Block (tag 0) (fields ((Int 55))))
    |}]
;;

let%expect_test "fib: recursive function calls" =
  let t = run "fib" in
  Stdio.print_s [%sexp (Lockstep.global t 12 : Heap.value)];
  [%expect {|
    ((Matched (steps 1423)) (t.cycles 6403))
    (Block (tag 0)
     (fields ((Block (tag 247) (fields ((Code 2) (Int 2)))) (Int 55))))
    |}]
;;

let%expect_test "funs: multi-argument, partial and higher-order application" =
  let t = run "funs" in
  Stdio.print_s [%sexp (Lockstep.global t ~depth:1 12 : Heap.value)];
  [%expect {|
    ((Matched (steps 1150)) (t.cycles 4428))
    (Block (tag 0)
     (fields
      ((Pointer 1472) (Int 6) (Pointer 1484) (Int 10) (Pointer 1496) (Int 42)
       (Pointer 1520) (Pointer 1532) (Int 15) (Pointer 1548) (Int 5050)
       (Pointer 1560) (Int 21) (Pointer 1572) (Int 102))))
    |}]
;;

let%expect_test "modules: one compilation unit using another's values" =
  let t = run "modules" in
  Stdio.print_s [%sexp (Lockstep.global t ~depth:1 13 : Heap.value)];
  [%expect {|
    ((Matched (steps 23)) (t.cycles 102))
    (Block (tag 0) (fields ((Int 85))))
    |}]
;;
