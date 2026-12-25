(* Eio.Fs on ZINC: a directory made, a file written, read whole and by
   lines, stat'd, renamed, listed, the errors for a missing file and an
   existing one, then all removed. Hosted these are the host's files;
   standalone the SD card's. *)

let print_string s =
  print_string s;
  flush stdout
;;

let print_endline s = print_string (s ^ "\n")
let printf fmt = Printf.ksprintf print_string fmt

let () =
  (* stdio on the console, as the board's standalone boot sets it (the
     lockstep test runs this standalone). *)
  Zinc_board.Io.write Zinc_board.Io.stdio 1;
  Eio_zinc.run
  @@ fun env ->
  let ( / ) = Eio.Path.( / ) in
  let dir = env#cwd / "eiotest" in
  Eio.Path.mkdir ~perm:0o755 dir;
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "a.txt") "hello\nfrom eio\n";
  print_string (Eio.Path.load (dir / "a.txt"));
  Eio.Path.with_lines (dir / "a.txt") (Seq.iter (printf "line: %s\n"));
  printf "size %d\n" (Optint.Int63.to_int (Eio.Path.stat ~follow:true (dir / "a.txt")).size);
  Eio.Path.with_open_out ~append:true ~create:`Never (dir / "a.txt") (fun f ->
    Eio.Flow.copy_string "and more\n" f);
  Eio.Path.rename (dir / "a.txt") (dir / "b.txt");
  printf "listed: %s\n" (String.concat " " (Eio.Path.read_dir dir));
  print_string (Eio.Path.load (dir / "b.txt"));
  (match Eio.Path.load (dir / "a.txt") with
   | _ -> print_endline "a.txt: still there"
   | exception Eio.Io (Eio.Fs.E (Not_found _), _) -> print_endline "a.txt: not found");
  (match Eio.Path.save ~create:(`Exclusive 0o644) (dir / "b.txt") "x" with
   | () -> print_endline "b.txt: overwritten"
   | exception Eio.Io (Eio.Fs.E (Already_exists _), _) -> print_endline "b.txt: already exists"
   | exception ex -> print_endline ("b.txt: " ^ Printexc.to_string ex));
  Eio.Path.unlink (dir / "b.txt");
  Eio.Path.rmdir dir;
  printf "removed: %b\n" (not (Eio.Path.is_directory dir))
;;
