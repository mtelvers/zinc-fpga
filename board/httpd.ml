(* A web server on ZINC: an address by DHCP, then pages over TCP port 80
   until a key is pressed. *)

open Zinc_board

let started = Io.frames ()

let page () =
  let uptime = (Io.frames () - started) / Io.frames_per_second in
  String.concat
    ""
    [ "<!DOCTYPE html>\n<html><head><meta charset=\"utf-8\"><title>ZINC</title></head>\n"
    ; "<body style=\"font-family: monospace\">\n"
    ; "<h1>Hello from ZINC</h1>\n"
    ; "<p>This page was made by OCaml bytecode running on ZINC, a processor whose \
       instruction set is OCaml's bytecode, on an FPGA. The TCP/IP stack and this \
       server are OCaml too.</p>\n"
    ; Printf.sprintf "<p>Up %d s. Pages served: %d. Pings answered: %d.</p>\n" uptime
        (!Tcp.served + 1) !Net.pings
    ; Printf.sprintf
        "<p>Frames received: %d, with a bad FCS: %d, dropped: %d.</p>\n"
        (Io.read Io.eth_received) (Io.read Io.eth_bad_fcs) (Io.read Io.eth_dropped)
    ; "</body></html>\n"
    ]
;;

let respond request =
  let line = match String.index_opt request '\r' with Some i -> String.sub request 0 i | None -> request in
  Console.output_string (line ^ "\n");
  let status, body =
    match String.split_on_char ' ' line with
    | [ "GET"; "/"; _ ] -> "200 OK", page ()
    | _ -> "404 Not Found", "Not found\n"
  in
  Printf.sprintf
    "HTTP/1.1 %s\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
    status (String.length body) body
;;

let () =
  Console.clear ();
  Console.output_string "ZINC web server: asking DHCP for an address...\n";
  match Net.dhcp () with
  | exception Net.No_address -> print_endline "no DHCP reply"
  | () ->
    let url = "http://" ^ Net.string_of_ip !Net.ip ^ "/" in
    Console.output_string ("Serving " ^ url ^ " (press a key to stop)\n");
    print_endline ("serving " ^ url);
    let rec loop () =
      (match Net.receive () with
       | Some n ->
         (match Net.handle n with
          | Net.Tcp { src; src_mac; offset; length } ->
            Tcp.handle ~port:80 ~respond ~src ~src_mac ~offset ~length
          | _ -> ())
       | None -> Tcp.tick ());
      match Keyboard.poll () with
      | Some _ -> ()
      | None -> loop ()
    in
    loop ();
    Printf.printf "pages served %d, pings answered %d\n" !Tcp.served !Net.pings
;;
