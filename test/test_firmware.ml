(* The firmware's functions natively, against the C runtime's. *)

open! Base

external c_int64_format : string -> int64 -> string = "caml_int64_format"

let%expect_test "caml_int64_format" =
  let st = Random.State.make [| 3 |] in
  let formats =
    List.concat_map [ "d"; "i"; "u"; "x"; "X"; "o" ] ~f:(fun c ->
      List.map
        [ ""; "5"; "-5"; "05"; "+"; " "; "#"; ".3"; "8.3"; "-12.0"; "#08"; "+ 7"; ".0"; "020" ]
        ~f:(fun m -> "%" ^ m ^ c))
  in
  let values =
    [ 0L; 1L; -1L; 42L; -42L; Int64.max_value; Int64.min_value; 255L; 0x7FFF_FFFFL; -0x8000_0000L ]
    @ List.init 300 ~f:(fun _ -> Random.State.int64 st Int64.max_value |> fun x ->
      if Random.State.bool st then x else Int64.neg x)
  in
  let wrong = ref 0
  and total = ref 0 in
  List.iter formats ~f:(fun f ->
    List.iter values ~f:(fun v ->
      Int.incr total;
      let want = c_int64_format f v
      and got = Zinc_firmware.Fw_int64.format f v in
      if not (String.equal want got)
      then (
        Int.incr wrong;
        if !wrong <= 10 then Stdio.printf "%s %Ld: firmware %S, C %S\n" f v got want)));
  Stdio.printf "%d checked, %d wrong\n" !total !wrong;
  [%expect {| 26040 checked, 0 wrong |}]
;;
