open! Base
open Hardcaml
open Zinc_isa
open Zinc_fpga

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; io : 'a Io_port.t [@rtlprefix "io_"]
    }
  [@@deriving hardcaml]
end

module Sim = Cyclesim.With_interface (I) (Console.O)

let create ?blink_shift () =
  let sim =
    Sim.create (fun (i : _ I.t) -> Console.create ?blink_shift ~clock:i.clock ~clear:i.clear i.io)
  in
  let i = Cyclesim.inputs sim
  and o = Cyclesim.outputs sim in
  let cycle () = Cyclesim.cycle sim in
  let write addr v =
    i.io.addr := Bits.of_int ~width:16 addr;
    i.io.wdata := Bits.of_int ~width:32 v;
    i.io.we := Bits.vdd;
    cycle ();
    i.io.we := Bits.gnd
  in
  (* A read, then the cycle after (when the answer is there), with the port
     idle as the core leaves it. *)
  let read addr =
    i.io.addr := Bits.of_int ~width:16 addr;
    i.io.re := Bits.vdd;
    cycle ();
    i.io.re := Bits.gnd;
    i.io.addr := Bits.of_int ~width:16 0;
    cycle ();
    Bits.to_int !(o.rdata)
  in
  i, o, cycle, write, read
;;

(* The top-left of the next frame: [lines] lines of [width] pixels, '#'
   where the colour is [ink], '+' another colour, '.' black. *)
let draw ~o ~cycle ~ink ~lines ~width =
  let rgb () =
    (Bits.to_int !(o.Console.O.red) lsl 8)
    lor (Bits.to_int !(o.green) lsl 4)
    lor Bits.to_int !(o.blue)
  in
  (* Wait for the next vertical sync, then for the first visible pixel. *)
  while Bits.to_bool !(o.vsync) do
    cycle ()
  done;
  while Bits.to_bool !(o.vsync) |> not do
    cycle ()
  done;
  let rows = Array.init lines ~f:(fun _ -> Bytes.make width ' ') in
  let n = ref 0 in
  while !n < Console.h_visible * lines do
    if Bits.to_bool !(o.pixel)
    then (
      let x = !n % Console.h_visible
      and y = !n / Console.h_visible in
      if x < width
      then (
        let c = rgb () in
        Bytes.set rows.(y) x (if c = ink then '#' else if c = 0 then '.' else '+'));
      Int.incr n);
    cycle ()
  done;
  Array.iter rows ~f:(fun r -> Stdio.print_endline (Bytes.to_string r))
;;

let%expect_test "console: characters in their colours, a cursor, reads" =
  let _i, o, cycle, write, read = create () in
  let white = 0xF00 in
  String.iteri "ZINC" ~f:(fun n c -> write (Io_map.console_cells + n) (white lor Char.to_int c));
  (* '!' in light green on blue. *)
  write (Io_map.console_cells + 4) (0x1A00 lor Char.to_int '!');
  write Io_map.console_cursor 2000;
  draw ~o ~cycle ~ink:0xFFF ~lines:16 ~width:40;
  [%expect {|
    ................................++++++++
    ................................++++++++
    #######...####..##...##...####..++++++++
    ##...##....##...###..##..##..##.++++++++
    #....##....##...####.##.##....#.++++++++
    ....##.....##...#######.##......++++++++
    ...##......##...##.####.##......++++++++
    ..##.......##...##..###.##......++++++++
    .##........##...##...##.##......++++++++
    ##....#....##...##...##.##....#.++++++++
    ##...##....##...##...##..##..##.++++++++
    #######...####..##...##...####..++++++++
    ................................++++++++
    ................................++++++++
    ................................++++++++
    ................................++++++++
    |}];
  Stdio.printf
    "cell 1: %#x, cell 4: %#x, cursor: %d, id-less address: %d\n"
    (read (Io_map.console_cells + 1))
    (read (Io_map.console_cells + 4))
    (read Io_map.console_cursor)
    (read 0x7777);
  [%expect {| cell 1: 0xf49, cell 4: 0x1a21, cursor: 2000, id-less address: 0 |}]
;;

let%expect_test "console: origin scrolls, cursor blinks on its cell" =
  (* The cursor shows in odd frames, as in the first. *)
  let _i, o, cycle, write, _read = create ~blink_shift:0 () in
  write (Io_map.console_cells + 0) (0x700 lor Char.to_int 'A');
  (* Row 1, column 1: shown at the top once the origin is 1. *)
  write (Io_map.console_cells + 81) (0x700 lor Char.to_int 'B');
  write Io_map.console_origin 1;
  (* The cursor is drawn in the cell's colour: give it one. *)
  write (Io_map.console_cells + 80) (0x700 lor Char.to_int ' ');
  write Io_map.console_cursor 80;
  draw ~o ~cycle ~ink:0xAAA ~lines:16 ~width:24;
  [%expect {|
    ........................
    ........................
    ........######..........
    .........##..##.........
    .........##..##.........
    .........##..##.........
    .........#####..........
    .........##..##.........
    .........##..##.........
    .........##..##.........
    .........##..##.........
    ........######..........
    ........................
    ........................
    ########................
    ########................
    |}]
;;

(* The screen as text, top row first, through the cell registers. *)
let screen ~read =
  let origin = read Io_map.console_origin in
  List.init Console.rows ~f:(fun r ->
    let row = (origin + r) % Console.rows in
    String.init Console.columns ~f:(fun c ->
      let v = read (Io_map.console_cells + (row * Console.columns) + c) land 0xFF in
      if v = 0 then '.' else Char.of_int_exn v)
    |> String.rstrip ~drop:(Char.equal '.'))
;;

let%expect_test "console: the terminal: newline, tab, backspace, return, scrolling, wrapping" =
  let _i, _o, cycle, write, read = create () in
  let put s =
    String.iter s ~f:(fun ch ->
      while read Io_map.tty = 0 do
        cycle ()
      done;
      write Io_map.tty (Char.to_int ch))
  in
  let settle () =
    for _ = 1 to 2000 do
      cycle ()
    done
  in
  put "first\n\tTAB\nabcd\b\bXY\nwill be replaced\r>";
  settle ();
  List.iteri (screen ~read) ~f:(fun n l -> if not (String.is_empty l) then Stdio.printf "%2d|%s\n" n l);
  [%expect {|
     0|first
     1|........TAB
     2|abXY
     3|>ill be replaced
    |}];
  (* 30 more lines: the first ones scroll away. *)
  for n = 1 to 30 do
    put (Printf.sprintf "\nline %d" n)
  done;
  put ("\n" ^ String.init 90 ~f:(fun k -> Char.of_int_exn (Char.to_int 'a' + (k % 26))));
  settle ();
  List.iteri (screen ~read) ~f:(fun n l -> if not (String.is_empty l) then Stdio.printf "%2d|%s\n" n l);
  Stdio.printf
    "origin %d, cursor at row %d, column %d of the cells\n"
    (read Io_map.console_origin)
    (read Io_map.console_cursor / 80)
    (read Io_map.console_cursor % 80);
  [%expect {|
     0|line 8
     1|line 9
     2|line 10
     3|line 11
     4|line 12
     5|line 13
     6|line 14
     7|line 15
     8|line 16
     9|line 17
    10|line 18
    11|line 19
    12|line 20
    13|line 21
    14|line 22
    15|line 23
    16|line 24
    17|line 25
    18|line 26
    19|line 27
    20|line 28
    21|line 29
    22|line 30
    23|abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzab
    24|cdefghijkl
    origin 11, cursor at row 10, column 10 of the cells
    |}]
;;
