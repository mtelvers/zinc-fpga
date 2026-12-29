(* Lesson 6: the board itself - lights, switches, buttons, sound.
   #use "lesson6.ml";; *)

let () = Zinc.say {|
Lesson 6: the board itself

Under the screen are 16 lights (LEDs), 16 switches, 5 buttons, an
8-digit display and a speaker socket. Board talks to them.

  Board.leds 0b1010101010101010;;   every other light on
  Board.display 0xC0FFEE;;          the 8-digit display, in hex
|};;
Board.leds 0b1010101010101010;;
Board.display 0xC0FFEE;;
let () = Zinc.pause ();;

let () = Zinc.say {|
A light that walks along, with [lsl] (shift left) and a short wait:

  for i = 0 to 15 do Board.leds (1 lsl i); Board.wait 0.1 done;;
|};;
for i = 0 to 15 do
  Board.leds (1 lsl i);
  Board.wait 0.1
done;;
let () = Zinc.say {|
Switches: Board.switches () reads all 16 as a number, Board.switch 3
just one. Now the lights follow the switches until you press the middle
button. Flick some switches!

  while not (Board.button `Centre) do Board.leds (Board.switches ()) done;;
|};;
while not (Board.button `Centre) do
  Board.leds (Board.switches ())
done;;
let () = Zinc.pause ();;

let () = Zinc.say {|
Sound (headphones or a speaker in the socket): a note's frequency in Hz
and how long, in seconds. A scale:

  List.iter (fun hz -> Board.beep hz 0.25)
    [262; 294; 330; 349; 392; 440; 494; 523];;
|};;
List.iter (fun hz -> Board.beep hz 0.25) [ 262; 294; 330; 349; 392; 440; 494; 523 ];;
let () = Zinc.say {|
Your turn: a counter on the display that goes up while a button is held;
a light show; a tune (a list of (note, length) pairs). With Graphics too,
a game: steer with the buttons, Board.beep when you score.
|};;
