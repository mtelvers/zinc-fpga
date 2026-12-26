(* A .cma without its debugging events (as if compiled without -g): less to
   read and unmarshal for a toplevel's #load. strip_cma IN OUT *)
open Cmo_format

let () =
  let input = Sys.argv.(1) and output = Sys.argv.(2) in
  let ic = open_in_bin input in
  let magic = really_input_string ic (String.length Config.cma_magic_number) in
  if magic <> Config.cma_magic_number then failwith (input ^ ": not a .cma");
  let toc = input_binary_int ic in
  seek_in ic toc;
  let lib : library = input_value ic in
  let oc = open_out_bin output in
  output_string oc Config.cma_magic_number;
  output_binary_int oc 0;
  let units =
    List.map
      (fun cu ->
        seek_in ic cu.cu_pos;
        let code = really_input_string ic cu.cu_codesize in
        let pos = pos_out oc in
        output_string oc code;
        { cu with cu_pos = pos; cu_debug = 0; cu_debugsize = 0 })
      lib.lib_units
  in
  let toc = pos_out oc in
  output_value oc { lib with lib_units = units };
  seek_out oc (String.length Config.cma_magic_number);
  output_binary_int oc toc;
  close_out oc;
  close_in ic
;;
