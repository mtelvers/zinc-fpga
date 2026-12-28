open! Base
open Zinc_host
open Zinc_sim

(* What the reference ocamlrund saw of its environment: dune runs it as
   ./NAME.byte from test/programs, so its executable name is ././NAME.byte,
   and /proc/self/exe is the runtime binary's real path. *)
let environment name =
  { Host_calls.executable_name = "././" ^ name ^ ".byte"
  ; proc_self_exe = Some (Unix.realpath "../tools/i686/ocamlrund")
  ; getenv = [ "OCAMLRUNPARAM", "t=2,v=0" ]
  }
;;

(* With [firmware], firmware/ linked in (DDR layout). *)
let run ?max_cycles ?layout ?memory ?(firmware = false) name =
  let t =
    Lockstep.run
      ?max_cycles
      ?layout
      ?memory
      ?firmware:(Option.some_if firmware "../firmware/firmware.byte")
      ~environment:(environment name)
      ~byte:("programs/" ^ name ^ ".byte")
      ~trace:("programs/" ^ name ^ ".trace")
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome), ~~(t.cycles : int)];
  t
;;

let%expect_test "arith: let x = 1 + 2 * 3" =
  let t = run "arith" in
  Stdio.print_s [%sexp (Lockstep.main_module t () : Heap.value)];
  [%expect {|
    ((Matched (steps 10)) (t.cycles 35))
    (Block (tag 0) (fields ((Int 7))))
    |}]
;;

let%expect_test "intops: arithmetic, logic, shifts and an if" =
  let t = run "intops" in
  Stdio.print_s [%sexp (Lockstep.main_module t () : Heap.value)];
  [%expect {|
    ((Matched (steps 36)) (t.cycles 121))
    (Block (tag 0)
     (fields ((Int 42) (Int 168) (Int 173) (Int -86) (Int 0) (Int -22))))
    |}]
;;

let%expect_test "io: zinc_io_read and zinc_io_write on the test registers" =
  let t = run "io_test" in
  Stdio.print_s [%sexp (Lockstep.main_module t () : Heap.value)];
  [%expect {|
    ((Matched (steps 75)) (t.cycles 307))
    (Block (tag 0)
     (fields
      ((Int 23068) (Int 0) (Int 42) (Int -7) (Int -1073741824) (Int 23068)
       (String abAAAAqhi) (String abAAAAqhi) (Int 104))))
    |}]
;;

let%expect_test "blocks: array, block, atomic, bytes and byte-bigarray primitives" =
  let t = run ~layout:Zinc_isa.Layout.ddr "blocks_test" in
  Stdio.print_s [%sexp (Lockstep.main_module t ~depth:2 () : Heap.value)];
  [%expect {|
    ((Matched (steps 138)) (t.cycles 684))
    (Block (tag 0)
     (fields
      ((Block (tag 0) (fields ((Int 7) (Int 7) (Int 9) (Int 9) (Int 7))))
       (Block (tag 0) (fields ()))
       (Block (tag 0) (fields ((Pointer 1496) (Pointer 1496) (Pointer 1496))))
       (Opaque (tag 254)) (Block (tag 0) (fields ((Int 7) (Int 7) (Int 7))))
       (Block (tag 0) (fields ((Int 7) (Int 7) (Int 9) (Int 9) (Int 7))))
       (Block (tag 0) (fields ()))
       (Block (tag 0) (fields ((Int 1) (Pointer 1532) (Int 3))))
       (Block (tag 0) (fields ((Int 20) (Int 0)))) (Int 10) (Int 1) (Int 0)
       (Int 20) (String aaazzzzaaa) (String aaazzzzaaa) (Opaque (tag 255))
       (Int 6) (Int 202) (Int 1) (Opaque (tag 255)) (Opaque (tag 255)))))
    |}]
;;

let%expect_test "tags: ocamllex with position memory, and an empty token (firmware)" =
  let t = run ~layout:Zinc_isa.Layout.ddr ~firmware:true "tags_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 6091)) (t.cycles 164649))
    output: "ab=12 x=3 cd=456 word ef=7 \nempty: lexing: empty token\n", host calls: 23
    |}]
;;

let%expect_test "console: the standard library's output on the console, not the host" =
  let t = run ~layout:Zinc_isa.Layout.ddr "console_test" in
  Stdio.printf "host output: %S, host calls: %d\n" t.output t.host_calls;
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    ((Matched (steps 3270)) (t.cycles 18960))
    host output: "", host calls: 1
    console|Hello from the console
    console|42 ok
    console|to stderr
    console|!
    |}]
;;

let%expect_test "input: stdin from the console's keyboard, edited" =
  let t =
    Lockstep.run
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "input_test")
      ~keyboard:"abc\bd\n12345\n"
      ~byte:"programs/input_test.byte"
      ~trace:"programs/input_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  Stdio.printf "host output: %S, host calls: %d\n" t.output t.host_calls;
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    (Matched (steps 4210))
    host output: "", host calls: 1
    console|abd
    console|12345
    console|first "abd"; then 6 bytes "12345\n"
    |}]
;;

let%expect_test "getenv: the image's environment table, and Not_found from the core" =
  let t = run ~layout:Zinc_isa.Layout.ddr "getenv_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 3451)) (t.cycles 19707))
    output: "t=2,v=0 None Some t=2,v=0 Not_found\n", host calls: 10
    |}]
;;

let%expect_test "small: dummies, domain-local storage, Obj, blits, named values" =
  let t = run ~layout:Zinc_isa.Layout.ddr "small_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 7833)) (t.cycles 39355))
    output: "1,2,1,2,1 | 5 7 | 252 1000 247 | true | 3 | 0,1,0,1,2,3,4,7 | 0,3,4,5,6,5,6,7\n", host calls: 49
    |}]
;;

let%expect_test "conv: format_int, int_of_string (firmware), Bigarray creation" =
  let t = run ~layout:Zinc_isa.Layout.ddr ~firmware:true "conv_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 8298)) (t.cycles 234046))
    output: "0 7 -42 1000000000 1073741823 -1073741824 123456\n-17|   42|ff|-1234|BEEF|10|2147483647|7fffffff|17777777777|7|0\n123 -45 6 1000 1073741823 -1073741824 F 31 F F F\n5 z 3 77 2 0\n", host calls: 23
    |}]
;;

(* The host's files, from programs/ (where ocamlrund ran), numbered from
   100 so that the program's fds (shared with the core) differ from them. *)
let programs_system () =
  let fds = Hashtbl.create (module Int) in
  let next = ref 100 in
  { Host_calls.no_system with
    open_file =
      (fun path ~flags:_ ->
        match Unix.openfile ("programs/" ^ path) [ Unix.O_RDONLY ] 0 with
        | d ->
          let n = !next in
          Int.incr next;
          Hashtbl.set fds ~key:n ~data:d;
          Ok n
        | exception Unix.Unix_error (e, _, _) -> Error (path ^ ": " ^ Unix.error_message e))
  ; read =
      (fun ~fd ~len ->
        let b = Bytes.create len in
        let got = Unix.read (Hashtbl.find_exn fds fd) b 0 len in
        Bytes.To_string.sub b ~pos:0 ~len:got)
  ; close =
      (fun ~fd ->
        Option.iter (Hashtbl.find fds fd) ~f:Unix.close;
        Hashtbl.remove fds fd)
  }
;;

let%expect_test "files: the image's files and directories" =
  let files =
    (* In the directory's own order, as ocamlrund's readdir saw it (it
       read this same directory to make the trace). *)
    List.map (Array.to_list (Stdlib.Sys.readdir "programs/files")) ~f:(fun n ->
      "files/" ^ n, Stdio.In_channel.read_all ("programs/files/" ^ n))
  in
  let t =
    Lockstep.run
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "files_test")
      ~files
      ~system:(programs_system ())
      ~byte:"programs/files_test.byte"
      ~trace:"programs/files_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    (Matched (steps 10336))
    output: "true true false | a.txt b.txt | \"beta\" \" beta\\n\" \"bet\" \"alpha\\n\" | 3,4,5 4 \"alpha\" \"(* The image's files: exists, readdir, open, read and close, in the core. *)\"\n", host calls: 31
    (caml_sys_file_exists caml_sys_open caml_ml_input_scan_line caml_ml_input
     caml_ml_input_char caml_channel_descriptor caml_ml_close_channel
     caml_format_int caml_ml_output caml_ml_output_char caml_ml_flush)
    |}]
;;

let%expect_test "obj_lazy: Obj.new_block and lazy values in the core" =
  let t =
    Lockstep.run
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "obj_lazy_test")
      ~byte:"programs/obj_lazy_test.byte"
      ~trace:"programs/obj_lazy_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    (Matched (steps 4960))
    output: "0 3 true\n254 1\n7 0\nObj.new_block\n10 10 0\nundefined\nboom\nagain boom\ntrue\n", host calls: 48
    (caml_format_int caml_ml_output caml_ml_output_char caml_obj_block
     caml_ml_flush caml_alloc_dummy_lazy caml_update_dummy_lazy)
    |}]
;;

let%expect_test "ba: bigarray views and blits in the core" =
  let t =
    Lockstep.run
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "ba_test")
      ~byte:"programs/ba_test.byte"
      ~trace:"programs/ba_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    (Matched (steps 8507))
    output: "fghijklmno hijk 4\nX fgXijklmno\nababcdefijklmnopqrstuvwxyz\nababcdefklmnopopqrstuvwxyz\n.uvwxyz......fklm.........\n1000 2000 3000 0\nBigarray.sub: bad sub-array\nff\n250 252 251 -1 -3\nindex out of bounds\nindex out of bounds\nfirst second\n", host calls: 113
    (caml_ba_get_1 caml_format_int caml_ml_output caml_ml_output_char
     caml_ba_set_1 caml_ml_flush caml_ba_fill caml_int32_format caml_ba_sub)
    |}]
;;

let%expect_test "reify: caml_reify_bytecode" =
  let t =
    Lockstep.run
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "reify_test")
      ~byte:"programs/reify_test.byte"
      ~trace:"programs/reify_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    (Matched (steps 26908))
    output: "2.5\n10 20 30 \n", host calls: 19
    (caml_float_of_string caml_format_int caml_format_float caml_ml_output
     caml_ml_output_char caml_ml_flush)
    |}]
;;

let%expect_test "float: float primitives in the core (float strings: the host)" =
  (* Without firmware: its exact conversions take too long to simulate
     here; fmt_small and test_firmware cover them. *)
  let t =
    Lockstep.run
      ~max_cycles:20_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "float_test")
      ~byte:"programs/float_test.byte"
      ~trace:"programs/float_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    (Matched (steps 174857))
    output: "truefalsefalsetruefalsetrue 0|truefalsefalsetruefalsetrue 0|falsetruetruetruefalsefalse -1|falsetruefalsefalsetruetrue 1|falsetruetruetruefalsefalse -1|falsetruetruetruefalsefalse -1|falsetruetruetruefalsefalse -1|falsetruefalsefalsefalsefalse 1|falsetruetruetruefalsefalse -1|\ntruefalsefalsetruefalsetrue 0|truefalsefalsetruefalsetrue 0|falsetruetruetruefalsefalse -1|falsetruefalsefalsetruetrue 1|falsetruetruetruefalsefalse -1|falsetruetruetruefalsefalse -1|falsetruetruetruefalsefalse -1|falsetruefalsefalsefalsefalse 1|falsetruetruetruefalsefalse -1|\nfalsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|truefalsefalsetruefalsetrue 0|falsetruefalsefalsetruetrue 1|falsetruetruetruefalsefalse -1|falsetruefalsefalsetruetrue 1|falsetruetruetruefalsefalse -1|falsetruefalsefalsefalsefalse 1|falsetruetruetruefalsefalse -1|\nfalsetruetruetruefalsefalse -1|falsetruetruetruefalsefalse -1|falsetruetruetruefalsefalse -1|truefalsefalsetruefalsetrue 0|falsetruetruetruefalsefalse -1|falsetruetruetruefalsefalse -1|falsetruetruetruefalsefalse -1|falsetruefalsefalsefalsefalse 1|falsetruetruetruefalsefalse -1|\nfalsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|truefalsefalsetruefalsetrue 0|falsetruefalsefalsetruetrue 1|falsetruetruetruefalsefalse -1|falsetruefalsefalsefalsefalse 1|falsetruefalsefalsetruetrue 1|\nfalsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruetruetruefalsefalse -1|falsetruefalsefalsetruetrue 1|falsetruetruetruefalsefalse -1|truefalsefalsetruefalsetrue 0|falsetruetruetruefalsefalse -1|falsetruefalsefalsefalsefalse 1|falsetruetruetruefalsefalse -1|\nfalsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|truefalsefalsetruefalsetrue 0|falsetruefalsefalsefalsefalse 1|falsetruefalsefalsetruetrue 1|\nfalsetruefalsefalsefalsefalse -1|falsetruefalsefalsefalsefalse -1|falsetruefalsefalsefalsefalse -1|falsetruefalsefalsefalsefalse -1|falsetruefalsefalsefalsefalse -1|falsetruefalsefalsefalsefalse -1|falsetruefalsefalsefalsefalse -1|falsetruefalsefalsefalsefalse 0|falsetruefalsefalsefalsefalse -1|\nfalsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruefalsefalsetruetrue 1|falsetruetruetruefalsefalse -1|falsetruefalsefalsetruetrue 1|falsetruetruetruefalsefalse -1|falsetruefalsefalsefalsefalse 1|truefalsefalsetruefalsetrue 0|\n-nan\n-0x1.4p+1 0x1.8p+1 -0x1.d6f3454p+26\n3 -3 1000000000 0\n0x1.07774ffbd3a82p+9\n0x1.5555555555555p-2 0x1.0000000000001p+1\n2 2 0 0 0 1 3 4 0 0x1.6a09e667f3bcdp+0 -nan 0x1.1297872d9cbaep-515 0x0p+0 -0x0p+0 0x1.3988e1409212ep+0 -nan 0x1.38d352e5096afp+498 0x1.1297872d9cbaep-515 infinity nan 0x1.bb67ae8584caap+0 \n1.5=0x1.8p+0 -0.0=-0x0p+0 +2.25=0x1.2p+1 1e10=0x1.2a05f2p+33 2.5e-3=0x1.47ae147ae147bp-9 1_000.25=0x1.f42p+9 0.1=0x1.999999999999ap-4 123456789012345=0x1.c12218377de4p+46 0.000123456789012345=0x1.02e85be180b5bp-13 1234567890123456=0x1.18b54f22aebp+50 1e23=0x1.52d02c7e14af6p+76 1e22=0x1.0f0cf064dd592p+73 1e-22=0x1.e392010175ee6p-74 3.=0x1.8p+1 .5=0x1p-1 0e500=0x0p+0 1e=! abc=! -=! .=! nan=nan 0x1p3=0x1p+3 4.9e-324=0x0.0000000000001p-1022 1E+2=0x1.9p+6 00012.50=0x1.9p+3 \n0.1 0.1 0.10000000000000001 0.1 0.1|3.70833333333 3.70833333333333 3.7083333333333335 4 3.70833|1e+15 1e+15 1000000000000000 1e+15 1e+15|1e-05 1e-05 1.0000000000000001e-05 1e-05 1e-05|123.456 123.456 123.456 1e+02 123.456|-2.5 -2.5 -2.5 -2 -2.5|1e+22 1e+22 1e+22 1e+22 1e+22|0. 0 0 0 0|-0. -0 -0 -0 -0|1.5 1.5 1.5 2 1.5|-2.25 -2.25 -2.25 -2 -2.25|1e+300 1e+300 1.0000000000000001e+300 1e+300 1e+300|1e-310 9.99999999999997e-311 9.9999999999999694e-311 1e-310 1e-310|inf inf inf inf inf|nan nan nan nan nan|3. 3 3 3 3|\n3.142   2.5 1.234500e+03\n0x1p+10 0x1.bp+1 -0x1p+3 0x1p+4 0x1.47ae147ae147bp-7 0x1.4f8b588e368f2p-17 0x1p+0 0x1p+0 0x1.01a4c11c742dap+0 0x1.cc3dceaf2b8bbp-38 0x1p+1 \n3.141590 3.14 3 3.141590e+00 3.142e+00 3.1415900000|-2.500000 -2.50 -2 -2.500000e+00 -2.500e+00 -2.5000000000|0.125000 0.12 0 1.250000e-01 1.250e-01 0.1250000000|9.960000 9.96 10 9.960000e+00 9.960e+00 9.9600000000|1000000000000000.000000 1000000000000000.00 1000000000000000 1.000000e+15 1.000e+15 1000000000000000.0000000000|0.001000 0.00 0 1.000000e-03 1.000e-03 0.0010000000|0.000000 0.00 0 1.000000e-07 1.000e-07 0.0000001000|123456.789000 123456.79 123457 1.234568e+05 1.235e+05 123456.7890000000|0.000000 0.00 0 0.000000e+00 0.000e+00 0.0000000000|-0.000000 -0.00 -0 -0.000000e+00 -0.000e+00 -0.0000000000|0.006000 0.01 0 6.000000e-03 6.000e-03 0.0060000000|-0.004000 -0.00 -0 -4.000000e-03 -4.000e-03 -0.0040000000|0.500000 0.50 0 5.000000e-01 5.000e-01 0.5000000000|inf inf inf inf inf inf|-inf -inf -inf -inf -inf -inf|nan nan nan nan nan nan|-nan -nan -nan -nan -nan -nan|\n\n", host calls: 1835
    (caml_format_int caml_ml_output caml_ml_output_char caml_ml_flush
     caml_hexstring_of_float caml_power_float caml_float_of_string
     caml_format_float)
    |}]
;;

let%expect_test "fmt_small: float strings by the firmware" =
  let t = run ~max_cycles:3_000_000 ~layout:Zinc_isa.Layout.ddr ~firmware:true "fmt_small" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    ((Matched (steps 546)) (t.cycles 234769))
    output: "1.5\n0.0025\n", host calls: 8
    (caml_ml_output caml_ml_output_char caml_ml_flush)
    |}]
;;

let%expect_test "standalone: a primitive without a host raises Failure" =
  let t =
    Lockstep.run
      ~max_cycles:5_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "standalone_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~byte:"programs/standalone_test.byte"
      ~trace:"programs/standalone_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    (Standalone_halted (steps 3246))
    console|Failure: caml_sys_system_command: not available without a host
    console|getcwd returned
    console|Not_found still matches
    console|done
    |}]
;;

let%expect_test "break: Ctrl-C (typed) raises Sys.Break (firmware's zinc_break)" =
  let t =
    Lockstep.run
      ~max_cycles:3_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "break_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~keyboard:"\001\001\003\001\001\003"
      ~byte:"programs/break_test.byte"
      ~trace:"programs/break_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    (Standalone_halted (steps 564254))
    console|Break out of a loop
    console|Break out of a recursion
    console|done
    |}]
;;

let%expect_test "sd_files: files on the SD card's FAT32, standalone (firmware)" =
  (* The card: test/fixtures' FAT32 image (its blocks that aren't zeros). *)
  let image = Stdio.In_channel.read_all "fat32.img" in
  let disk = Hashtbl.create (module Int) in
  for blk = 0 to (String.length image / 512) - 1 do
    let b = String.sub image ~pos:(blk * 512) ~len:512 in
    if String.exists b ~f:(fun c -> Char.(c <> '\000')) then Hashtbl.set disk ~key:blk ~data:b
  done;
  let card = Sd_card.create disk in
  let t =
    Lockstep.run
      ~max_cycles:60_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "sd_files_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~sd:(Sd_card.step card)
      ~byte:"programs/sd_files_test.byte"
      ~trace:"programs/sd_files_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  Stdio.printf "blocks read %d, written %d\n" card.reads card.writes;
  [%expect {|
    (Standalone_halted (steps 4157))
    console|first line
    console|second line
    console|7 squared is 49
    console|notes.txt
    console|true false
    console|[]
    console|missing: No such file or directory
    console|done
    blocks read 31, written 16
    |}]
;;

let%expect_test "eio fs: Eio.Path on the SD card's FAT32, standalone (Eio_zinc)" =
  (* Slow: about half an hour, mostly the SD card model. *)
  let image = Stdio.In_channel.read_all "fat32.img" in
  let disk = Hashtbl.create (module Int) in
  for blk = 0 to (String.length image / 512) - 1 do
    let b = String.sub image ~pos:(blk * 512) ~len:512 in
    if String.exists b ~f:(fun c -> Char.(c <> '\000')) then Hashtbl.set disk ~key:blk ~data:b
  done;
  let card = Sd_card.create disk in
  let empty_trace = Stdlib.Filename.temp_file "fs_test" ".trace" in
  let t =
    Lockstep.run
      ~max_cycles:400_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "fs_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~sd:(Sd_card.step card)
      ~byte:"../eio/fs_test.bc"
      ~trace:empty_trace
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  Stdio.printf "blocks read %d, written %d\n" card.reads card.writes;
  [%expect {|
    (Standalone_halted (steps 73158))
    console|hello
    console|from eio
    console|line: hello
    console|line: from eio
    console|size 15
    console|listed: b.txt
    console|hello
    console|from eio
    console|and more
    console|a.txt: not found
    console|b.txt: already exists
    console|removed: true
    blocks read 66, written 29
    |}]
;;

let%expect_test "graphics: the console's bitmap, plots, fills and points read back" =
  let t =
    Lockstep.run
      ~max_cycles:20_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "graphics_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~byte:"programs/graphics_test.byte"
      ~trace:"programs/graphics_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    (Standalone_halted (steps 23454))
    console|mode 1
    console|busy 1
    console|filled 1 1 1
    console|plot 4 1
    console|rect 9 9 1 1 1
    console|outside 1
    console|clipped 3 3 1 1
    console|done
    |}]
;;

let%expect_test "marshal: Marshal's output standalone (firmware), as the reference" =
  let t =
    Lockstep.run
      ~max_cycles:200_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "marshal_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~byte:"programs/marshal_test.byte"
      ~trace:"programs/marshal_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  let reference = String.split_lines (Stdio.In_channel.read_all "programs/marshal_test.out") in
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  Stdio.printf "same as the reference: %b\n" ([%equal: string list] t.console reference);
  [%expect {|
    (Standalone_halted (steps 58152))
    console|ints 63 9e807c944768 8a79044f51ed true
    console|strings 400 2bda2e5576bd f1fbab8fa648 true
    console|floats 57 6fa30a4b3da6 71915c8867af true
    console|float array 46 d4c6426aab51 e65578f698d8 true
    console|boxed 79 46fb11cfc0c0 f9ed9c6c893a true
    console|record 50 21500122902b fa0a19c2c658 true
    console|long list 3956 5b6b67ab3b5b 4dc811e72e73 true
    console|shared 40 e9b5025df8fa 4b99100c981e true
    console|variants 40 8d8b39abea43 280470ff854b true
    console|exception 56 f730e989cc55 b218827faf71 true
    console|big block 45 507acda5077a 771cc62a56fc true
    console|to_buffer 35 true
    console|Marshal.to_buffer: buffer overflow
    console|cycle 26 1 2
    console|output_value: functional value
    console|done
    same as the reference: true
    |}]
;;

let%expect_test "stdlib fallbacks: Random, maths, bytes, float arrays, Digest, %h, standalone" =
  let t =
    Lockstep.run
      ~max_cycles:60_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "stdlib_fallbacks_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~byte:"programs/stdlib_fallbacks_test.byte"
      ~trace:"programs/stdlib_fallbacks_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  (* as the console shows it: 80 columns *)
  let rec wrap l = if String.length l <= 80 then [ l ] else String.prefix l 80 :: wrap (String.drop_prefix l 80) in
  let reference =
    String.split_lines (Stdio.In_channel.read_all "programs/stdlib_fallbacks_test.out") |> List.concat_map ~f:wrap
  in
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  Stdio.printf "same as the reference: %b\n" ([%equal: string list] t.console reference);
  [%expect {|
    (Standalone_halted (steps 25852))
    console|864 320 147 296 351 386
    console|0.584 false
    console|2 -2 3 -3 1.5
    console|0.841470984807897 -0.416146836547142 2.71828182845905 2.30258509299405 0.4636476
    console|09000806
    console|1.4142135623731 0.00316227766016838 3
    console|1000000000000000 -123 123456789012.0
    console|513 100992003 807060504030201
    console|ABCD
    console|1.5,1.5,1.5,2.5,3.5
    console|7 1.5
    console|9.75 4
    console|a2004f37730b9445670a738fa0fc9ee5
    console|0x1p+0 0x1.999999999999ap-4 -0x1.ep+1
    console|gc true
    console|true false -1 true
    console|compare: functional value
    console|done
    same as the reference: true
    |}]
;;

let%expect_test "read_line on the console, standalone (firmware's scan_line)" =
  let t =
    Lockstep.run
      ~max_cycles:20_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "read_line_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~keyboard:"hello world\nsecond\n"
      ~byte:"programs/read_line_test.byte"
      ~trace:"programs/read_line_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    (Standalone_halted (steps 626))
    console|hello world
    console|second
    console|got [hello world] [second]
    |}]
;;

let%expect_test "break after reading a line: Ctrl-C, no Return after it" =
  let t =
    Lockstep.run
      ~max_cycles:4_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "break_after_input_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~keyboard:"go\n\001\001\003"
      ~byte:"programs/break_after_input_test.byte"
      ~trace:"programs/break_after_input_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    (Standalone_halted (steps 315106))
    console|go
    console|read
    console|Break
    console|done
    |}]
;;

let%expect_test "break while reading: Ctrl-C, no Return; a dropped partial line" =
  let t =
    Lockstep.run
      ~max_cycles:4_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "break_at_input_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~keyboard:"\001\001ab\003\001after\n"
      ~byte:"programs/break_at_input_test.byte"
      ~trace:"programs/break_at_input_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    (Standalone_halted (steps 724))
    console|ab
    console|Break while reading
    console|after
    console|after
    |}]
;;

let%expect_test "break: Ctrl-C held down (repeats, back to back and 10 ms apart)" =
  let run keyboard =
    let t =
      Lockstep.run
        ~max_cycles:8_000_000
        ~layout:Zinc_isa.Layout.ddr
        ~environment:(environment "break_repeat_test")
        ~firmware:"../firmware/firmware.byte"
        ~standalone:true
        ~keyboard
        ~byte:"programs/break_repeat_test.byte"
        ~trace:"programs/break_repeat_test.trace"
        ()
    in
    Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
    List.iter t.console ~f:(Stdio.printf "console|%s\n")
  in
  run "\001\001\003\003\003\003\003\003";
  run "\001\001\003\001\003\001\003\001\003\001\003\001\003";
  [%expect {|
    (Uncaught_exception (steps 312411))
    console|Interrupted 1
    console|Interrupted 2
    console|Interrupted 3
    console|Interrupted 4
    console|Interrupted 5
    (Standalone_halted (steps 312496))
    console|Interrupted 1
    console|Interrupted 2
    console|Interrupted 3
    console|Interrupted 4
    console|Interrupted 5
    console|done
    |}]
;;

let%expect_test "keys: Graphics's keyboard events, the keyboard raw while it waits" =
  let t =
    Lockstep.run
      ~max_cycles:60_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "keys_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~keyboard:"\001\001\001x"
      ~byte:"programs/keys_test.byte"
      ~trace:"programs/keys_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    (Standalone_halted (steps 282532))
    console|stdio 0, raw true, key 'x', polled true
    |}]
;;

let%expect_test "edit: the toplevel's editor, a file saved on the SD card" =
  let image = Stdio.In_channel.read_all "fat32.img" in
  let disk = Hashtbl.create (module Int) in
  for blk = 0 to (String.length image / 512) - 1 do
    let b = String.sub image ~pos:(blk * 512) ~len:512 in
    if String.exists b ~f:(fun c -> Char.(c <> '\000')) then Hashtbl.set disk ~key:blk ~data:b
  done;
  let card = Sd_card.create disk in
  let t =
    Lockstep.run
      ~max_cycles:150_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "edit_test")
      ~firmware:"../firmware/firmware.byte"
      ~standalone:true
      ~sd:(Sd_card.step card)
      (* typed: two lines, up, end, more, Ctrl-S, Ctrl-Q *)
      ~keyboard:"\001\001\001let x = 1\n\001\001let y = x + 1\b2\n\001\001\019\001\001\001\017"
      ~byte:"programs/edit_test.byte"
      ~trace:"programs/edit_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  List.iter t.console ~f:(Stdio.printf "console|%s\n");
  [%expect {|
    (Standalone_halted (steps 771779))
    console|let x = 1
    console|let y = x + 2
    console|hello.ml
    |}]
;;

let%expect_test "firmware: caml_int64_format by the firmware" =
  let t =
    Lockstep.run
      ~max_cycles:50_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "int64_test")
      ~firmware:"../firmware/firmware.byte"
      ~byte:"programs/int64_test.byte"
      ~trace:"programs/int64_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    (Matched (steps 11574))
    output: "0 0 0 0 00000000 0     | 0\n1 1 1 1 00000001 1     | 1\n-1 ffffffffffffffff 18446744073709551615 1777777777777777777777 -0000001 -1    | -1\n42 2a 42 52 00000042 42    | 42\n9223372036854775807 7fffffffffffffff 9223372036854775807 777777777777777777777 9223372036854775807 9223372036854775807| 9223372036854775807\n-9223372036854775808 8000000000000000 9223372036854775808 1000000000000000000000 -9223372036854775808 -9223372036854775808| -9223372036854775808\n123456789012345 7048860ddf79 123456789012345 3404420603357571 123456789012345 123456789012345| 123456789012345\n-9876543210 fffffffdb34fe916 18446744063833008406 1777777777666323764426 -9876543210 -9876543210| -9876543210\n", host calls: 114
    (caml_ml_output caml_ml_output_char caml_ml_flush)
    |}]
;;

let%expect_test "realloc: caml_realloc_global in the core" =
  let t =
    Lockstep.run
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "realloc_test")
      ~byte:"programs/realloc_test.byte"
      ~trace:"programs/realloc_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    (Matched (steps 4524))
    output: "0,3,6,9,12\nSTILL HERE\n", host calls: 14
    (caml_format_int caml_ml_output caml_ml_output_char caml_gc_full_major
     caml_ml_flush)
    |}]
;;

let%expect_test "unmarshal: input_value from the image's files" =
  let files = [ "data/data.bin", Stdio.In_channel.read_all "programs/data/data.bin" ] in
  let t =
    Lockstep.run
      ~layout:Zinc_isa.Layout.ddr
      ~environment:(environment "unmarshal_test")
      ~files
      ~byte:"programs/unmarshal_test.byte"
      ~trace:"programs/unmarshal_test.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome)];
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    (Matched (steps 8447))
    output: "0 63 64 -1 200 -129 40000 -40000 1000000000 -1000000000\n\"\" \"short\" 40 300 L\n1,2,3 true true AB5\n3.25 1.5 -2 1e+100 7 -8 9\n12 121 second\n", host calls: 92
    (caml_format_int caml_ml_output caml_ml_output_char caml_floatarray_get
     caml_format_float caml_int32_format caml_int64_format caml_nativeint_format
     caml_ml_flush)
    |}]
;;

let%expect_test "loop: while loop over refs" =
  let t = run "loop" in
  Stdio.print_s [%sexp (Lockstep.main_module t () : Heap.value)];
  [%expect {|
    ((Matched (steps 113)) (t.cycles 372))
    (Block (tag 0) (fields ((Int 55))))
    |}]
;;

let%expect_test "fib: recursive function calls" =
  let t = run "fib" in
  Stdio.print_s [%sexp (Lockstep.main_module t () : Heap.value)];
  [%expect {|
    ((Matched (steps 1423)) (t.cycles 6404))
    (Block (tag 0)
     (fields ((Block (tag 247) (fields ((Code 2) (Int 2)))) (Int 55))))
    |}]
;;

let%expect_test "funs: multi-argument, partial and higher-order application" =
  let t = run "funs" in
  Stdio.print_s [%sexp (Lockstep.main_module t ~depth:1 () : Heap.value)];
  [%expect {|
    ((Matched (steps 1150)) (t.cycles 4430))
    (Block (tag 0)
     (fields
      ((Pointer 1480) (Int 6) (Pointer 1492) (Int 10) (Pointer 1504) (Int 42)
       (Pointer 1528) (Pointer 1540) (Int 15) (Pointer 1556) (Int 5050)
       (Pointer 1568) (Int 21) (Pointer 1580) (Int 102))))
    |}]
;;

let%expect_test "modules: one compilation unit using another's values" =
  let t = run "modules" in
  Stdio.print_s [%sexp (Lockstep.main_module t ~depth:1 () : Heap.value)];
  [%expect {|
    ((Matched (steps 23)) (t.cycles 102))
    (Block (tag 0) (fields ((Int 85))))
    |}]
;;

let%expect_test "mutual: mutually recursive functions (instructions-only trace)" =
  let t = run "mutual" in
  Stdio.print_s [%sexp (Lockstep.main_module t ~depth:1 () : Heap.value)];
  [%expect {|
    ((Matched (steps 176)) (t.cycles 732))
    (Block (tag 0)
     (fields ((Pointer 1480) (Pointer 1492) (Int 1) (Int 1) (Int 0))))
    |}]
;;

let%expect_test "exn: raise, handlers, unwinding, Division_by_zero; div and mod" =
  let t = run "exn" in
  Stdio.print_s [%sexp (Lockstep.main_module t ~depth:1 () : Heap.value)];
  [%expect {|
    ((Matched (steps 246)) (t.cycles 1228))
    (Block (tag 0)
     (fields
      ((Pointer 1512) (Pointer 1524) (Pointer 1536) (Int 11) (Int 1)
       (Pointer 1564) (Int 100) (Int 7) (Int 99) (Int 14) (Int -14) (Int 2)
       (Int -2) (Int 2))))
    |}]
;;

let%expect_test "switch: pattern matching on constructors and integers" =
  let t = run "switch" in
  Stdio.print_s [%sexp (Lockstep.main_module t ~depth:1 () : Heap.value)];
  [%expect {|
    ((Matched (steps 102)) (t.cycles 466))
    (Block (tag 0) (fields ((Pointer 1520) (Int 50) (Pointer 1532) (Int 135))))
    |}]
;;

let%expect_test "mutable: records, arrays, strings and bytes" =
  let t = run "mutable" in
  Stdio.print_s [%sexp (Lockstep.main_module t ~depth:2 () : Heap.value)];
  [%expect {|
    ((Matched (steps 303)) (t.cycles 1024))
    (Block (tag 0)
     (fields
      ((Block (tag 0) (fields ((Int 10) (Int 55))))
       (Block (tag 0) (fields ((Int 5) (Int 7) (Int 9) (Int 11)))) (Int 4)
       (String "Hello, ZINC!") (Int 72) (Int 90) (String AbcdeX) (Int 65)
       (Int 88) (Int 98))))
    |}]
;;

let%expect_test "uncaught: an exception with no handler stops the core" =
  let t = run "uncaught" in
  (* The exception: Boom 42, i.e. a block of the constructor and 42. *)
  Stdio.print_s [%sexp (Heap.read ~read_word:t.read_word t.accu : Heap.value)];
  [%expect {|
    ((Uncaught_exception (steps 9)) (t.cycles 35))
    (Block (tag 0)
     (fields
      ((Block (tag 248) (fields ((String Uncaught.Boom) (Int 0)))) (Int 42))))
    |}]
;;

let%expect_test "gc: allocate far more than a 1024-word semispace holds" =
  let t =
    Lockstep.run
      ~semispace_words:1024
      ~max_cycles:5_000_000
      ~byte:"programs/gc.byte"
      ~trace:"programs/gc.trace"
      ()
  in
  Stdio.print_s [%sexp (t.outcome : Lockstep.outcome), ~~(t.collections : int)];
  (match Lockstep.main_module t ~depth:1 () with
   | Block { fields; _ } ->
     (* The checks are the last six fields. *)
     Stdio.print_s
       [%sexp (List.drop fields (List.length fields - 6) : Heap.value list)]
   | v -> Stdio.print_s [%sexp (v : Heap.value)]);
  [%expect {|
    ((Matched (steps 28181)) (t.collections 5))
    ((Int 465) (Int 1) (Int 1) (Int 820) (Int 8) (Int 303))
    |}]
;;

let%expect_test "gc: out of memory when live data doesn't fit a semispace" =
  (* With 300 words, the global data and live lists fill a semispace. *)
  List.iter [ 300; 400 ] ~f:(fun semispace_words ->
    let t =
      Lockstep.run
        ~semispace_words
        ~max_cycles:5_000_000
        ~byte:"programs/gc.byte"
        ~trace:"programs/gc.trace"
        ()
    in
    Stdio.print_s
      [%sexp ~~(semispace_words : int), (t.outcome : Lockstep.outcome), ~~(t.collections : int)]);
  [%expect {|
    ((semispace_words 300) (Out_of_memory (steps 527)) (t.collections 1))
    ((semispace_words 400) (Out_of_memory (steps 1352)) (t.collections 1))
    |}]
;;

let%expect_test "hello: the standard library, with I/O done by host calls" =
  let t = run "hello" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 428)) (t.cycles 2468))
    output: "Hello, ZINC!\n", host calls: 6
    |}]
;;

let%expect_test "printf_test: Printf from the standard library" =
  let t = run "printf_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 3394)) (t.cycles 19311))
    output: "fib 20 = 6765 (ok)\n", host calls: 24
    |}]
;;

let%expect_test "lists_test: List, Array.sort, String" =
  let t = run "lists_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 47493)) (t.cycles 206347))
    output: "1617001,2,39801\n", host calls: 24
    |}]
;;

let%expect_test "hashtbl_test: Hashtbl and Buffer" =
  let t = run "hashtbl_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 27114)) (t.cycles 124354))
    output: "752550100\n", host calls: 119
    |}]
;;

let%expect_test "prims_test: hardware primitives and their host fallbacks" =
  let t = run "prims_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 5267)) (t.cycles 27196))
    output: "376 19 5.5 1,3,5,7,9 0 12\n", host calls: 44
    |}]
;;

let%expect_test "hash_test: caml_hash in hardware" =
  let t = run "hash_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 19143)) (t.cycles 328719))
    output: "129913994 883721435 911466517 600019664 208076259 0 721651713 856662637 767105082 65890154 335633756 640011927 723237272 256347020 256347020 819188451 841516429 841516429 602560251 94337138 1014741498 282433907 468619635 129913994 771557183 54494416 678737325 742229647 719568011 1043574520 1058613066 181395 1043574520 77309637 1176184 828515708 77309637 182325193 \n958285513 958285513 332890686 \n126479342 1014741498\n", host calls: 149
    |}]
;;

let%expect_test "compare_test: caml_compare in hardware, with host fallbacks" =
  let t = run "compare_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 17238)) (t.cycles 85500))
    output: "-1<0=-1<0=-1<1>-1<-1<1>0=-1<0=0>-1>1>1>1>-1<-1<-1<0=1>-1<1>0=1>-1<-1<0=-1<1>0=\nfalsefalsefalse falsefalsefalse falsefalsefalse falsefalsefalse falsefalsefalse truefalsetrue falsefalsetrue falsefalsetrue falsefalsefalse falsetruefalse truefalsetrue truefalsetrue falsefalsefalse falsetruefalse truefalsetrue truefalsetrue \n-1 true true 5\ncompare: functional value\n", host calls: 195
    |}]
;;

let%expect_test "effects_test: OCaml 5 effect handlers on fibers" =
  let t = run "effects_test" in
  Stdio.printf
    "output: %S, host calls: %d, collections: %d\n"
    t.output
    t.host_calls
    t.collections;
  [%expect {|
    ((Matched (steps 47091)) (t.cycles 550215))
    output: "counter: 15\nreturned 9\nraised Effects_test.Boom(7)\nreturned 99\nnested: 12\ndiscontinue: 42\nunhandled Get\nreturned 5\nalready resumed\nshallow: 16\ngenerated: 51200\nfibers: 1275\n", host calls: 251, collections: 8
    |}]
;;

let%expect_test "effects_test with firmware: fibres made and continuations taken by it" =
  let t = run ~layout:Zinc_isa.Layout.ddr ~firmware:true "effects_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  Stdio.print_s [%sexp (t.host_primitives : string list)];
  [%expect {|
    ((Matched (steps 47091)) (t.cycles 360366))
    output: "counter: 15\nreturned 9\nraised Effects_test.Boom(7)\nreturned 99\nnested: 12\ndiscontinue: 42\nunhandled Get\nreturned 5\nalready resumed\nshallow: 16\ngenerated: 51200\nfibers: 1275\n", host calls: 47
    (caml_ml_output caml_ml_output_char caml_ml_flush zinc_store_int
     caml_array_unsafe_set)
    |}]
;;

let%expect_test "objects_test: method lookup and object ids" =
  let t = run "objects_test" in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 19791)) (t.cycles 89022))
    output: "counter: 7\nreveal: 701\ntotal area: 21\nsquare of area 0 (really 9)\ncircle of area 0\nblob of area 0\nlen2: 25\ndistinct ids\ncopy: 8\noriginal: 7\n", host calls: 65
    |}]
;;

let%expect_test "calc_test: ocamlyacc (host) and ocamllex (firmware) automata, from DDR2" =
  (* Its module initialisers leave more live data than the block RAM's
     semispaces hold, so this runs with the DDR2 layout behind caches. *)
  let t =
    run
      ~layout:Zinc_isa.Layout.ddr
      ~memory:(Cached { code_index_bits = 10; data_index_bits = 10; latency = 4 })
      ~firmware:true
      "calc_test"
  in
  Stdio.printf "output: %S, host calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 16204)) (t.cycles 430752))
    output: "7 9 -2 \n42 80 0 \nparse error\n5 \n", host calls: 140
    |}]
;;

let%expect_test "strings_test: string and bytes primitives in hardware" =
  let t = run "strings_test" in
  Stdio.printf "%s\nhost calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 4898)) (t.cycles 27662))
    od
    index out of bounds
    index out of bounds
    index out of bounds
    A.....Z
    05
    06789abc89abcdefghij
    016789abc9abcdefghij
    0126789abcabcdefghij
    01236789abcbcdefghij
    012346789abccdefghij
    0123456789abcdefghij
    01234566789abcefghij
    012345676789abcfghij
    0123456786789abcghij
    01234567896789abchij
    0123456789a6789abcij
    ---ABCDEFG--
    ----BCDEFG--
    -----CDEFG--
    ------DEFG--
    -------EFG--
    a+bb+ccc++dddd
    str

    host calls: 94
    |}]
;;

let%expect_test "boxed_test: Int32, Int64 and Nativeint arithmetic in hardware" =
  let t =
    run
      ~layout:Zinc_isa.Layout.ddr
      ~memory:(Cached { code_index_bits = 10; data_index_bits = 10; latency = 4 })
      "boxed_test"
  in
  (* All but the formatting (to_string) is done in hardware. *)
  Stdio.printf "host calls: %d, output: %d lines\n" t.host_calls
    (List.length (String.split_lines t.output));
  [%expect {|
    ((Matched (steps 79700)) (t.cycles 581267))
    host calls: 6781, output: 231 lines
    |}]
;;

let%expect_test "weak_test: weak arrays and ephemerons in hardware" =
  let t =
    run
      ~max_cycles:3_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~memory:(Cached { code_index_bits = 10; data_index_bits = 10; latency = 4 })
      "weak_test"
  in
  Stdio.printf "%s\nhost calls: %d\n" t.output t.host_calls;
  [%expect {|
    ((Matched (steps 216733)) (t.cycles 1135222))
    -.-.-.-.-.-.-.-.-.-.
    -.v1+v2+-.v4+v5+-.v7+v8+-.
    -.v1+v2+-.-.v5+-.v7+v8+-.
    copy v5
    -.v1+v2+-.v1+v2+-.-.v5+-.
    -.v1+v2+-.-.v5+-.-.v5+-.
    -.-.v5+-.
    v99+v99+v99+-.-.v5+-.-.v5+-.
    0
    120 v42 no
    49 49 no
    49

    host calls: 530
    |}]
;;

let%expect_test "weakgc_test: the collector clears dead weak keys and ephemeron data" =
  (* With the DDR2 layout nothing collects but Gc.full_major, so what gets
     cleared, and when, matches the reference runtime. *)
  let t =
    run
      ~max_cycles:3_000_000
      ~layout:Zinc_isa.Layout.ddr
      ~memory:(Cached { code_index_bits = 10; data_index_bits = 10; latency = 4 })
      "weakgc_test"
  in
  Stdio.printf "%s\ncollections: %d\n" t.output t.collections;
  [%expect {|
    ((Matched (steps 88771)) (t.cycles 1555803))
    AAA BBB CCC DDD EEE FFF GGG HHH
    AAA --- CCC --- EEE --- GGG ---
    4
    110 10 3
    dd gone
    zz

    collections: 5
    |}]
;;
