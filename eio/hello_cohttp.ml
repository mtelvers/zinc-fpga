(* A cohttp-eio web server on ZINC: an address by DHCP, then pages on port
   80, each from a fibre of its own. /files/ lists the directory www (in the
   current directory) and /files/NAME serves a file from it, through
   Eio.Path (hosted, the host's files; standalone, the SD card's); PUT
   /files/NAME stores one there and DELETE removes it (no authentication: a demonstration, for a
   network you trust). www is made if missing. /big is 64 KB, for timing. *)

open Zinc_board

let served = ref 0
let html = Http.Header.of_list [ "content-type", "text/html; charset=utf-8" ]

let page title body =
  Printf.sprintf
    "<!DOCTYPE html>\n\
     <html><head><title>%s</title></head><body style=\"font-family: monospace\">\n\
     %s</body></html>\n"
    title
    body
;;

let escape s =
  String.concat
    ""
    (List.map
       (function
         | '<' -> "&lt;"
         | '>' -> "&gt;"
         | '&' -> "&amp;"
         | '"' -> "&quot;"
         | c -> String.make 1 c)
       (List.of_seq (String.to_seq s)))
;;

let files ~dir ~meth ~body name =
  let ( / ) = Eio.Path.( / ) in
  if name = ""
  then (
    let names = List.sort compare (Eio.Path.read_dir dir) in
    let items =
      List.map
        (fun n ->
          Printf.sprintf "<li><a href=\"/files/%s\">%s</a></li>\n" (Uri.pct_encode n) (escape n))
        names
    in
    Cohttp_eio.Server.respond_string
      ~headers:html
      ~status:`OK
      ~body:(page "Files" ("<h1>Files</h1>\n<ul>\n" ^ String.concat "" items ^ "</ul>\n"))
      ())
  else if String.contains name '/' || name = ".." || name = "."
  then Cohttp_eio.Server.respond_string ~status:`Forbidden ~body:"Forbidden\n" ()
  else if meth = `PUT
  then (
    let data = Eio.Flow.read_all body in
    Eio.Path.save ~create:(`Or_truncate 0o644) (dir / name) data;
    Cohttp_eio.Server.respond_string
      ~status:`Created
      ~body:(Printf.sprintf "%d bytes stored\n" (String.length data))
      ())
  else if meth = `DELETE
  then (
    match Eio.Path.unlink (dir / name) with
    | () -> Cohttp_eio.Server.respond_string ~status:`OK ~body:"Deleted\n" ()
    | exception Eio.Io (Eio.Fs.E (Not_found _), _) ->
      Cohttp_eio.Server.respond_string ~status:`Not_found ~body:"Not found\n" ())
  else (
    match Eio.Path.load (dir / name) with
    | data ->
      Cohttp_eio.Server.respond_string
        ~headers:(Http.Header.of_list [ "content-type", "application/octet-stream" ])
        ~status:`OK
        ~body:data
        ()
    | exception Eio.Io (Eio.Fs.E (Not_found _), _) ->
      Cohttp_eio.Server.respond_string ~status:`Not_found ~body:"Not found\n" ())
;;

let handler ~dir _conn req body =
  incr served;
  let path = Uri.pct_decode (Http.Request.resource req) in
  Console.output_string (Printf.sprintf "%s %s\n" (Http.Method.to_string (Http.Request.meth req)) path);
  let prefix = "/files/" in
  let n = String.length prefix in
  if path = "/big"
  then
    Cohttp_eio.Server.respond_string
      ~status:`OK
      ~body:(String.init 65536 (fun i -> Char.chr (97 + (i mod 26))))
      ()
  else if String.length path >= n && String.sub path 0 n = prefix
  then files ~dir ~meth:(Http.Request.meth req) ~body (String.sub path n (String.length path - n))
  else
    Cohttp_eio.Server.respond_string
      ~headers:html
      ~status:`OK
      ~body:
        (page
           "ZINC"
           (Printf.sprintf
              "<h1>Hello from ZINC</h1>\n\
               <p>cohttp-eio on Eio's ZINC backend: OCaml 5 effects on a processor whose \
               instruction set is OCaml's bytecode.</p>\n\
               <p>You asked for %s. Requests served: %d. Up %.0f s. %s <a \
               href=\"/files/\">Files</a>.</p>\n"
              (escape path)
              !served
              (Sys.time ())
              (match Zinc_board.Ntp.now () with
               | Some t -> "It's " ^ Zinc_board.Ntp.to_string t ^ " (NTP)."
               | None -> "")))
      ()
;;

let () =
  Net.dhcp ();
  Printf.printf "http://%s/\n%!" (Net.string_of_ip !Net.ip);
  Eio_zinc.run
  @@ fun env ->
  if Eio_zinc.sync_clock ()
  then Printf.printf "%s\n%!" (Zinc_board.Ntp.to_string (Eio.Time.now env#clock));
  Eio.Switch.run
  @@ fun sw ->
  let socket =
    Eio.Net.listen ~sw ~backlog:5 ~reuse_addr:true env#net (`Tcp (Eio.Net.Ipaddr.V4.any, 80))
  in
  let dir = Eio.Path.(env#cwd / "www") in
  Eio.Path.mkdirs ~exists_ok:true ~perm:0o755 dir;
  Cohttp_eio.Server.run
    socket
    (Cohttp_eio.Server.make ~callback:(handler ~dir) ())
    ~on_error:(fun ex -> Console.output_string ("error: " ^ Printexc.to_string ex ^ "\n"))
;;
