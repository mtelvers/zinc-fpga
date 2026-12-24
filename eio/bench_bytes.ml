(* Where a download's time goes on ZINC: each stage of the receive path,
   for 64 KB, timed alone. *)

let total = 65536

let time name f =
  let t = Sys.time () in
  f ();
  Printf.printf "%-40s %6.3f s\n%!" name (Sys.time () -. t)
;;

let () =
  let page = String.init total (fun i -> Char.chr (97 + (i mod 26))) in
  let frame = Bytes.of_string (String.sub page 0 1514) in
  time "frames: 45 x Bytes.sub_string 1460" (fun () ->
    for _ = 1 to 45 do
      ignore (Sys.opaque_identity (Bytes.sub_string frame 54 1460))
    done);
  let rx = Buffer.create 1024 in
  time "Buffer.add_string 45 x 1460" (fun () ->
    for _ = 1 to 45 do
      Buffer.add_string rx (Bytes.sub_string frame 54 1460)
    done);
  let b = Bytes.create 4096 in
  time "Buffer.blit 16 x 4096" (fun () ->
    for k = 0 to 15 do
      Buffer.blit rx (k * 4096 mod (Buffer.length rx - 4096)) b 0 4096
    done);
  let cs = Cstruct.create 4096 in
  time "Cstruct.blit_from_bytes 16 x 4096" (fun () ->
    for _ = 1 to 16 do
      Cstruct.blit_from_bytes b 0 cs 0 4096
    done);
  time "Cstruct.to_string 16 x 4096" (fun () ->
    for _ = 1 to 16 do
      ignore (Sys.opaque_identity (Cstruct.to_string cs))
    done);
  time "Cstruct.get_char 65536" (fun () ->
    for i = 0 to total - 1 do
      ignore (Sys.opaque_identity (Cstruct.get_char cs (i land 4095)))
    done);
  time "Buf_read take_all 64 KB" (fun () ->
    let src = Eio.Flow.string_source page in
    ignore (Sys.opaque_identity (Eio.Buf_read.(parse_exn take_all) src ~max_size:max_int)));
  time "Buf_read line by line 64 KB" (fun () ->
    let src = Eio.Flow.string_source (String.concat "\n" (List.init 1024 (fun _ -> String.make 63 'x'))) in
    let r = Eio.Buf_read.of_flow src ~max_size:max_int in
    try
      while true do
        ignore (Sys.opaque_identity (Eio.Buf_read.line r))
      done
    with End_of_file -> ());
  (* Checks: the copies right, overlapping both ways, and fill. *)
  let ok name b = Printf.printf "%-40s %s\n%!" name (if b then "ok" else "WRONG") in
  Cstruct.blit_from_bytes b 0 cs 0 4096;
  ok "blit_from_bytes, to_string" (Cstruct.to_string cs = Bytes.to_string b);
  let c = Cstruct.of_string "abcdefghij" in
  Cstruct.blit c 0 c 2 6;
  ok "overlap upwards" (Cstruct.to_string c = "ababcdefij");
  let c = Cstruct.of_string "abcdefghij" in
  Cstruct.blit c 3 c 1 6;
  ok "overlap downwards" (Cstruct.to_string c = "adefghihij");
  let sub = Cstruct.sub (Cstruct.of_string "0123456789") 3 4 in
  ok "a view's to_string" (Cstruct.to_string sub = "3456");
  Cstruct.memset sub (Char.code 'x');
  ok "memset" (Cstruct.to_string sub = "xxxx");
  let src = Eio.Flow.string_source page in
  ok "take_all" (Eio.Buf_read.(parse_exn take_all) src ~max_size:max_int = page);
  time "Net.receive-like 45 x 1514 byte loop" (fun () ->
    for _ = 1 to 45 do
      for i = 0 to 1513 do
        Bytes.unsafe_set frame i (Char.unsafe_chr (i land 0xFF))
      done
    done)
;;
