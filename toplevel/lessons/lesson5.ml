(* Lesson 5: pictures, with Graphics. #use "lesson5.ml";; *)

let () = Zinc.say {|
Lesson 5: pictures

ZINC has OCaml's Graphics library: 320 by 200 points, (0, 0) at the
bottom left, in 16 colours. The text stays over the picture, so you can
go on typing.

  open Graphics;;
  open_graph "";;
  set_color blue;;  fill_circle 160 100 60;;
  set_color red;;   fill_rect 20 20 80 40;;
  set_color black;; moveto 0 0;; lineto 319 199;;
|};;
open Graphics;;
open_graph "";;
set_color blue;;
fill_circle 160 100 60;;
set_color red;;
fill_rect 20 20 80 40;;
set_color black;;
moveto 0 0;;
lineto 319 199;;
let () = Zinc.pause ();;

let () = Zinc.say {|
Loops draw patterns. A star of lines from the middle:

  for i = 0 to 35 do
    let a = float i *. 3.14159 /. 18.0 in
    moveto 160 100;
    lineto (160 + truncate (90.0 *. cos a)) (100 + truncate (90.0 *. sin a))
  done;;
|};;
clear_graph ();;
for i = 0 to 35 do
  let a = float i *. 3.14159 /. 18.0 in
  set_color (if i mod 2 = 0 then magenta else green);
  moveto 160 100;
  lineto (160 + truncate (90.0 *. cos a)) (100 + truncate (90.0 *. sin a))
done;;
let () = Zinc.pause ();;

let () = Zinc.say {|
Text too: moveto 10 10;; draw_string "Hello";;
hide_text ();; shows the picture alone, show_text ();; brings the text
back, and close_graph ();; goes back to text. Keys, for games:
read_key () waits for one, key_pressed () only looks (Ctrl-C still stops
a program). Try your own: a house, a face, a chess board (fill_rect in two
loops), or a dot you steer with the keys w, a, s and d.
Then #use "lesson6.ml";; for the board's lights, switches and sound.
|};;
set_color black;;
moveto 10 10;;
draw_string "Hello from ZINC";;
