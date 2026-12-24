(* A cohttp-eio web server on ZINC: an address by DHCP, then pages on port
   80, each from a fibre of its own. *)

open Zinc_board

let served = ref 0

let handler _conn req _body =
  incr served;
  let path = Http.Request.resource req in
  if path = "/big"
  then
    (* 64 KB, for timing. *)
    Cohttp_eio.Server.respond_string ~status:`OK ~body:(String.init 65536 (fun i -> Char.chr (97 + (i mod 26)))) ()
  else (
  Console.output_string (Printf.sprintf "%s %s\n" (Http.Method.to_string (Http.Request.meth req)) path);
  let body =
    Printf.sprintf
      "<!DOCTYPE html>\n<html><head><title>ZINC</title></head><body style=\"font-family: monospace\">\n\
       <h1>Hello from ZINC</h1>\n\
       <p>cohttp-eio on Eio's ZINC backend: OCaml 5 effects on a processor whose instruction set \
       is OCaml's bytecode.</p>\n\
       <p>You asked for %s. Requests served: %d. Up %.0f s.</p>\n</body></html>\n"
      path
      !served
      (Sys.time ())
  in
  Cohttp_eio.Server.respond_string
    ~headers:(Http.Header.of_list [ "content-type", "text/html; charset=utf-8" ])
    ~status:`OK
    ~body
    ())
;;

let () =
  Net.dhcp ();
  Printf.printf "http://%s/\n%!" (Net.string_of_ip !Net.ip);
  Eio_zinc.run
  @@ fun env ->
  Eio.Switch.run
  @@ fun sw ->
  let socket =
    Eio.Net.listen ~sw ~backlog:5 ~reuse_addr:true env#net (`Tcp (Eio.Net.Ipaddr.V4.any, 80))
  in
  Cohttp_eio.Server.run
    socket
    (Cohttp_eio.Server.make ~callback:handler ())
    ~on_error:(fun ex -> Console.output_string ("error: " ^ Printexc.to_string ex ^ "\n"))
;;
