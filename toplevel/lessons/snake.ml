(* Snake, for ZINC: Graphics, the keyboard, and the board's display,
   lights and sound. Steer with w a s d; eat the red squares; q stops.
   #use "snake.ml";; then play ();; for another go. *)

open Graphics

let cell = 8
let cols = 320 / cell
let rows = 200 / cell

let square (x, y) colour =
  set_color colour;
  fill_rect (x * cell) (y * cell) (cell - 1) (cell - 1)
;;

let play () =
  open_graph "";
  hide_text ();
  set_color black;
  fill_rect 0 0 320 200;
  Random.self_init ();
  let snake = ref [ 20, 12; 19, 12; 18, 12 ] in
  let dir = ref (1, 0) in
  let food = ref (0, 0) in
  let rec place () =
    let f = Random.int cols, Random.int rows in
    if List.mem f !snake then place () else food := f
  in
  let score = ref 0 in
  place ();
  List.iter (fun p -> square p green) !snake;
  square !food red;
  Board.display 0;
  Board.leds 0b111;
  set_color white;
  moveto 72 100;
  draw_string "press a key to start";
  ignore (read_key ());
  set_color black;
  fill_rect 72 100 160 16;
  let alive = ref true in
  while !alive do
    Board.wait 0.12;
    while key_pressed () do
      let dx, dy = !dir in
      match read_key () with
      | 'w' when dy = 0 -> dir := 0, 1
      | 's' when dy = 0 -> dir := 0, -1
      | 'a' when dx = 0 -> dir := -1, 0
      | 'd' when dx = 0 -> dir := 1, 0
      | 'q' -> alive := false
      | _ -> ()
    done;
    let hx, hy = List.hd !snake in
    let next = hx + fst !dir, hy + snd !dir in
    let nx, ny = next in
    if nx < 0 || nx >= cols || ny < 0 || ny >= rows || List.mem next !snake
    then alive := false
    else (
      snake := next :: !snake;
      square next green;
      if next = !food
      then (
        incr score;
        Board.display !score;
        Board.leds ((1 lsl min 16 (List.length !snake)) - 1);
        Board.beep 880 0.04;
        place ();
        square !food red)
      else (
        let rev = List.rev !snake in
        square (List.hd rev) black;
        snake := List.rev (List.tl rev)))
  done;
  Board.beep 220 0.4;
  show_text ();
  Printf.printf "Score %d. play ();; for another go, close_graph ();; to finish.\n%!" !score
;;

let () = play ()
