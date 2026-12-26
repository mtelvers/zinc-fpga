(* The web from the board's toplevel, on Eio_zinc and cohttp-eio:

     Web.up ();;                              an address by DHCP (once)
     Web.get "http://example.com/";;          a page
     Web.serve (fun path -> "<h1>Hi</h1>");;  a web server, until Ctrl-C

   Each call is an Eio_zinc.run of its own; the Eio and cohttp-eio modules
   are there too, for more. *)

open Zinc_board

let up () =
  if String.equal !Net.ip "\000\000\000\000" then Net.dhcp ();
  Net.string_of_ip !Net.ip
;;

let get url =
  ignore (up ());
  Eio_zinc.run
  @@ fun env ->
  Eio.Switch.run
  @@ fun sw ->
  let client = Cohttp_eio.Client.make ~https:None env#net in
  let resp, body = Cohttp_eio.Client.get ~sw client (Uri.of_string url) in
  (match Http.Response.status resp with
   | `OK -> ()
   | status -> Printf.printf "%s\n%!" (Http.Status.to_string status));
  Eio.Buf_read.(parse_exn take_all) body ~max_size:max_int
;;

let html = Http.Header.of_list [ "content-type", "text/html; charset=utf-8" ]

let serve ?(port = 80) page =
  let address = up () in
  Printf.printf
    "Serving http://%s%s/ (Ctrl-C to stop)\n%!"
    address
    (if port = 80 then "" else ":" ^ string_of_int port);
  (* An interrupted run leaves its listener: closed whatever happens. *)
  let close () =
    List.iter
      (fun (l : Tcp_stack.listener) -> if l.lport = port then Tcp_stack.close_listener l)
      !Tcp_stack.listeners
  in
  Fun.protect ~finally:close
  @@ fun () ->
  Eio_zinc.run
  @@ fun env ->
  Eio.Switch.run
  @@ fun sw ->
  let socket =
    Eio.Net.listen ~sw ~backlog:5 ~reuse_addr:true env#net (`Tcp (Eio.Net.Ipaddr.V4.any, port))
  in
  let callback _conn req _body =
    let path = Uri.pct_decode (Http.Request.resource req) in
    let body =
      try page path with
      | e -> "<p>Error: " ^ Printexc.to_string e ^ "</p>"
    in
    Cohttp_eio.Server.respond_string ~headers:html ~status:`OK ~body ()
  in
  Cohttp_eio.Server.run
    socket
    (Cohttp_eio.Server.make ~callback ())
    ~on_error:(fun ex -> Printf.printf "error: %s\n%!" (Printexc.to_string ex))
;;
