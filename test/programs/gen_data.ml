(* Writes files/data.bin for unmarshal_test: values in every form the
   core's input_value reads (small and 8/16/32-bit ints, short and long
   strings, blocks, shared values, doubles, float arrays, int32, int64,
   nativeint), within 31 bits. Run by the 64-bit ocaml at build time. *)
let shared = "shared string"
let block = [ 1; 2; 3 ]

let value =
  ( (0, 63, 64, -1, 200, -129, 40000, -40000, 1_000_000_000, -1_000_000_000)
  , ("", "short", String.make 40 'm', String.make 300 'L')
  , (block, block, shared, shared, Some (Some [ `A; `B 5 ]))
  , (3.25, [| 1.5; -2.0; 1e100 |], 7l, -8L, 9n)
  , Array.init 12 (fun i -> i * i) )
;;

let () =
  let oc = open_out_bin Sys.argv.(1) in
  output_value oc value;
  output_value oc "second";
  close_out oc
;;
