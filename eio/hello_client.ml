(* cohttp-eio's client on ZINC: an address by DHCP, then for each URL its
   host looked up (DNS) and the page fetched; its status, size and first
   line shown. The URLs: a test server on my network (port 8080), a public
   page by name, a name that doesn't exist and a closed port. *)

open Zinc_board

let fetch ~sw client url =
  let t = Sys.time () in
  let p0 = !Eio_zinc.poll_time and n0 = !Eio_zinc.polls in
  let d0 = Io.read Io.eth_dropped and r0 = Io.read Io.eth_received in
  Fun.protect ~finally:(fun () ->
    Printf.printf
      "  polling: %.2f s in %d polls; frames %d, dropped %d\n%!"
      (!Eio_zinc.poll_time -. p0)
      (!Eio_zinc.polls - n0)
      (Io.read Io.eth_received - r0)
      (Io.read Io.eth_dropped - d0))
  @@ fun () ->
  match Cohttp_eio.Client.get ~sw client (Uri.of_string url) with
  | resp, body ->
    let page = Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int in
    let first = match String.index_opt page '\n' with Some i -> String.sub page 0 i | None -> page in
    Printf.printf
      "%s: %s, %d bytes in %.2f s: %s\n%!"
      url
      (Http.Status.to_string (Http.Response.status resp))
      (String.length page)
      (Sys.time () -. t)
      first
  | exception ex -> Printf.printf "%s: %s\n%!" url (Printexc.to_string ex)
;;

let () =
  Net.dhcp ();
  Printf.printf
    "address %s, router %s, DNS %s\n%!"
    (Net.string_of_ip !Net.ip)
    (Net.string_of_ip !Net.router)
    (Net.string_of_ip !Net.dns_server);
  Eio_zinc.run
  @@ fun env ->
  Eio.Switch.run
  @@ fun sw ->
  let client = Cohttp_eio.Client.make ~https:None env#net in
  List.iter
    (fetch ~sw client)
    [ "http://192.168.1.249:8080/"
    ; "http://192.168.1.249:8080/big.txt"
    ; "http://example.com/"
    ; "http://no-such-host.invalid/"
    ; "http://192.168.1.249:8081/"
    ]
;;
