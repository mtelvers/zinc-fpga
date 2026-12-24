(* A test of Tcp_stack: DHCP, then on port 80 each request answered with a
   body of the size asked for (GET /N), or "hello"; for a while. *)

open Zinc_board

let () =
  Net.dhcp ();
  Printf.printf "address %s\n%!" (Net.string_of_ip !Net.ip);
  let l = Tcp_stack.listen 80 in
  let pending = ref [] in
  let deadline = Sys.time () +. 120.0 in
  let buf = Bytes.create 4096 in
  while Sys.time () < deadline do
    Tcp_stack.poll ();
    (match Tcp_stack.accept l with
     | Some c -> pending := (c, Buffer.create 256, ref None) :: !pending
     | None -> ());
    List.iter
      (fun (c, request, reply) ->
        (match Tcp_stack.recv c buf 0 4096 with
         | Tcp_stack.Data n -> Buffer.add_subbytes request buf 0 n
         | _ -> ());
        let r = Buffer.contents request in
        (match !reply with
         | None when String.length r >= 4 && String.sub r (String.length r - 4) 4 = "\r\n\r\n" ->
           let size =
             try Scanf.sscanf r "GET /%d" (fun n -> n) with _ -> -1
           in
           let body = if size < 0 then "hello\n" else String.init size (fun i -> Char.chr (97 + (i mod 26))) in
           reply
           := Some
                (Printf.sprintf "HTTP/1.1 200 OK\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                   (String.length body) body, ref 0)
         | _ -> ());
        match !reply with
        | Some (s, sent) when !sent < String.length s ->
          sent := !sent + Tcp_stack.send c s !sent (String.length s - !sent);
          if !sent = String.length s then Tcp_stack.close c
        | _ -> ())
      !pending;
    pending := List.filter (fun (c, _, _) -> c.Tcp_stack.state <> Tcp_stack.Closed) !pending
  done
;;
