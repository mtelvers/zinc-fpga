(* On the network: get an address by DHCP, show it on the console and the
   host, then answer ARP and ping for [seconds] (60 unless given). *)

open Zinc_board

let () =
  let seconds = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 60 in
  Console.clear ();
  Console.output_string "ZINC on the network: asking DHCP for an address...\n";
  match Net.dhcp () with
  | exception Net.No_address ->
    Console.output_string "No DHCP reply.\n";
    Printf.printf "no DHCP reply; frames received %d, bad FCS %d, dropped %d\n"
      (Io.read Io.eth_received) (Io.read Io.eth_bad_fcs) (Io.read Io.eth_dropped)
  | () ->
    let line =
      Printf.sprintf
        "address %s, netmask %s, router %s, MAC %s"
        (Net.string_of_ip !Net.ip)
        (Net.string_of_ip !Net.netmask)
        (Net.string_of_ip !Net.router)
        (Net.string_of_mac Net.mac)
    in
    Console.output_string (line ^ "\nAnswering ping.\n");
    print_endline line;
    let deadline = Io.frames () + (seconds * Io.frames_per_second) in
    let shown = ref 0 in
    while Io.frames () < deadline do
      (match Net.receive () with
       | Some n -> ignore (Net.handle n)
       | None -> ());
      if !Net.pings <> !shown
      then (
        shown := !Net.pings;
        Console.output_string (Printf.sprintf "\rpings answered: %d" !shown))
    done;
    Printf.printf
      "pings answered %d, ARP replies %d; frames received %d, bad FCS %d, dropped %d\n"
      !Net.pings !Net.arp_replies
      (Io.read Io.eth_received) (Io.read Io.eth_bad_fcs) (Io.read Io.eth_dropped)
;;
