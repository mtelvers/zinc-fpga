(* Lesson 4: files, Marshal and the editor. #use "lesson4.ml";; *)

let () = Zinc.say {|
Lesson 4: files

Files live on the SD card (FAT32: a PC can read them too). Writing:

  let oc = open_out "notes.txt";;
  output_string oc "ZINC was here\n";;
  close_out oc;;
|};;
let oc = open_out "notes.txt";;
output_string oc "ZINC was here\n";;
close_out oc;;
let () = Zinc.say {|
and reading back, a line at a time:

  let ic = open_in "notes.txt";;
  input_line ic;;
  close_in ic;;
|};;
let ic = open_in "notes.txt";;
input_line ic;;
close_in ic;;
let () = Zinc.pause ();;

let () = Zinc.say {|
Any value can be saved whole with Marshal, and read back later:

  let scores = [ ("ada", 42); ("alan", 37) ];;
  let oc = open_out_bin "scores.bin" in
  Marshal.to_channel oc scores []; close_out oc;;
  let ic = open_in_bin "scores.bin";;
  (Marshal.from_channel ic : (string * int) list);;
|};;
let scores = [ "ada", 42; "alan", 37 ];;
let oc = open_out_bin "scores.bin" in Marshal.to_channel oc scores []; close_out oc;;
let ic = open_in_bin "scores.bin";;
(Marshal.from_channel ic : (string * int) list);;
close_in ic;;
let () = Zinc.say {|
Zinc.ls ();; shows them. To write programs, use the editor:
  Zinc.edit "hello.ml";;   (Ctrl-S saves, Ctrl-Q quits)
  #use "hello.ml";;
That's the whole loop: edit, save, #use, repeat.
#use "lesson5.ml";; for pictures.
|};;
