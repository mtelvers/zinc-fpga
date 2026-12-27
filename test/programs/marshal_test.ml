(* Marshal's output without a host (firmware/fw_extern.ml): each value's
   marshalled bytes (as a digest, with and without sharing), read back;
   to_buffer, a cycle, a closure. The reference runtime (32-bit) prints the
   same. *)
external io_write : int -> int -> unit = "zinc_io_write"

type r =
  { a : int
  ; b : string
  ; c : float
  ; d : int list
  ; e : float array
  }

let () = io_write 0x0103 1

let shared = "shared"

let values : (string * Obj.t) list =
  [ "ints", Obj.repr [ 0; 63; 64; -1; -129; 1000; -70000; 1_000_000_000; max_int; min_int ]
  ; "strings", Obj.repr [ ""; "a"; String.make 31 'b'; String.make 32 'c'; String.make 300 'd' ]
  ; "floats", Obj.repr (1.5, -0.0, 1e100, infinity)
  ; "float array", Obj.repr [| 1.5; -2.25; 3e-10 |]
  ; "boxed", Obj.repr (-1L, 0xFFFF_FFFF_FFFF_FFFEL, -2l, Int32.min_int, 7n, -1n)
  ; "record", Obj.repr { a = 7; b = "bee"; c = 2.5; d = [ 1; 2 ]; e = [| 0.5 |] }
  ; "long list", Obj.repr (List.init 1000 (fun i -> i * 3))
  ; "shared", Obj.repr (shared, [ shared; shared ], (shared, shared))
  ; "variants", Obj.repr (Some None, `Poly, `Poly 3, [| None; Some 1 |], ())
  ; "exception", Obj.repr (Not_found, Failure "x")
  ; "big block", Obj.repr (Array.init 20 (fun i -> i))
  ]

let () =
  List.iter
    (fun (name, v) ->
      let s = Marshal.to_string v [] in
      let u = Marshal.to_string v [ Marshal.No_sharing ] in
      let back = Marshal.from_string s 0 = v in
      Printf.printf
        "%s %d %s %s %b\n"
        name
        (String.length s)
        (String.sub (Digest.to_hex (Digest.string s)) 0 12)
        (String.sub (Digest.to_hex (Digest.string u)) 0 12)
        back)
    values;
  let b = Bytes.create 64 in
  let n = Marshal.to_buffer b 0 64 (1, "two", 3.0) [] in
  Printf.printf "to_buffer %d %b\n" n (Marshal.from_bytes b 0 = (1, "two", 3.0));
  (try ignore (Marshal.to_buffer b 0 10 (List.init 100 Fun.id) []) with
   | Failure m -> print_endline m);
  let rec cycle = 1 :: 2 :: cycle in
  let c = Marshal.to_string cycle [] in
  let back : int list = Marshal.from_string c 0 in
  Printf.printf "cycle %d %d %d\n" (String.length c) (List.nth back 0) (List.nth back 5);
  (try ignore (Marshal.to_string (fun x -> x + 1) []) with
   | Invalid_argument m -> print_endline m);
  print_endline "done"
;;
