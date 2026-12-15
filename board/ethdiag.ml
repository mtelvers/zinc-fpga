(* The MAC's counts over five seconds with the filter off, then five with
   it on: for checking Ethernet reception. *)

open Zinc_board

let counts what =
  Printf.printf "%s: received %d, bad FCS %d, dropped %d\n%!" what (Io.read Io.eth_received)
    (Io.read Io.eth_bad_fcs) (Io.read Io.eth_dropped)
;;

let drain_for seconds =
  let deadline = Io.frames () + (seconds * Io.frames_per_second) in
  while Io.frames () < deadline do
    ignore (Net.receive ())
  done
;;

let () =
  counts "at the start";
  Io.write Io.eth_filter 0;
  drain_for 5;
  counts "after 5 s unfiltered";
  Net.filter ();
  drain_for 5;
  counts "after 5 s filtered"
;;
