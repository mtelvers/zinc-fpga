(* NTP on the board: an address by DHCP, the clock set by SNTP (DHCP's
   server or pool.ntp.org), then the time, three times, a second apart. *)

open Zinc_board

let () =
  Net.dhcp ();
  Printf.printf
    "address %s, NTP server from DHCP %s\n%!"
    (Net.string_of_ip !Net.ip)
    (Net.string_of_ip !Net.ntp_server);
  match Ntp.sync () with
  | None -> print_endline "no answer"
  | Some offset ->
    Printf.printf "offset %.6f s\n%!" offset;
    for _ = 1 to 3 do
      let t = Option.get (Ntp.now ()) in
      Printf.printf "%s (%.3f)\n%!" (Ntp.to_string t) t;
      let until = Sys.time () +. 1.0 in
      while Sys.time () < until do
        ()
      done
    done
;;
