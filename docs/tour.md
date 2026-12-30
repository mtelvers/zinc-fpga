# A tour of the OCaml computer

ZINC is a computer in the spirit of the 1980s micros that came with BASIC
built in, except that what's built in is OCaml 5.5: switch it on and you're
at an OCaml prompt, with a screen, a keyboard, files, pictures, sound and
the network, and no other computer involved. This is a walk through it, in
the order you might show it to someone.

## What you need

- A Digilent Nexys A7-100T with ZINC's bitstream (`fpga/build.sh zinc_ddr`).
  To have it at power-on, write it to the board's flash:
  `openFPGALoader -b nexys_a7_100 -f fpga/build/zinc_ddr/top.bit`.
- A microSD card prepared by `tools/sd-format.sh` (a FAT32 partition for
  files, a boot partition for the system), with the toplevel written to it:
  `tools/zinc-pi.sh sd-write _build/default/toplevel/ocaml-toplevel.byte`.
- A VGA monitor and a USB keyboard (in the board's USB host port).
- Optional: an Ethernet cable (for the network), headphones or a speaker in
  the audio socket, and the Eio library on the card (below).

Put switch SW0 up (boot from the card) and press CPU RESET, or power on.

## 1. Switching on

About ten seconds later (nine to load 5 MB from the card, half a second to
start OCaml's toplevel):

```
ZINC, an OCaml computer: loaded in 9.0 s, started in 0.6 s.
Zinc.help ();; for what's here.

OCaml version 5.5.2
#
```

`Zinc.help ();;` lists what's here, in a screen.

## 2. OCaml at the prompt

Phrases are typed, type-checked, compiled and run, about 20 ms each:

```ocaml
# 6 * 7;;
- : int = 42
# let square x = x * x;;
val square : int -> int = <fun>
# List.map square [1; 2; 3; 4];;
- : int list = [1; 4; 9; 16]
# square 1.5;;
Error: This expression has type float but an expression was expected of type int
```

Ctrl-C stops a runaway computation (`let rec loop () = loop () in loop ();;`)
and gives the prompt back. `#quit;;` starts the machine again.

## 3. Lessons

Six lessons travel with the system: `#use "lesson1.ml";;` to
`#use "lesson6.ml";;`: values and functions, lists and recursion, effects,
files and Marshal, pictures, and the board. Each shows the code it runs,
runs it, and waits for Enter between screens.

## 4. Writing programs

```ocaml
# Zinc.edit "hello.ml";;
```

opens a full-screen editor (Ctrl-S saves, Ctrl-Q quits, Ctrl-K cuts a
line). Then:

```ocaml
# #use "hello.ml";;
# Zinc.ls ();;   Zinc.cat "hello.ml";;   Zinc.rm "old.ml";;
```

Files are on the card's FAT32 partition: take it out and a PC reads them.

## 5. Something OCaml 5 can do: effects

```ocaml
# type _ Effect.t += Ask : string -> int Effect.t;;
# let sum () = Effect.perform (Ask "first") + Effect.perform (Ask "second");;
# Effect.Deep.match_with sum ()
    { retc = Fun.id; exnc = raise;
      effc = fun (type a) (e : a Effect.t) -> match e with
        | Ask q -> Some (fun (k : (a, _) Effect.Deep.continuation) ->
            Effect.Deep.continue k (String.length q))
        | _ -> None };;
- : int = 11
```

The handler answers the question and the computation carries on: the
hardware switches between fibres (lesson 3).

## 6. Pictures

OCaml's `Graphics` library is built in: 320 by 200 points, 16 colours, the
text over the picture so you can keep typing.

```ocaml
# open Graphics;;
# open_graph "";;
# set_color blue;;  fill_circle 160 100 60;;
# set_color red;;   moveto 0 0;;  lineto 319 199;;
# moveto 10 10;;  draw_string "Hello";;
```

`hide_text ();;` shows the picture alone, `close_graph ();;` goes back to
text. Programs can read keys (`read_key`, `key_pressed`), so games work:

```ocaml
# #use "snake.ml";;
```

Steer with w, a, s and d, q to stop; the score is on the board's display
and the LEDs fill up as the snake grows.

## 7. The board itself

```ocaml
# Board.leds 0b1010101010101010;;
# Board.display 0xC0FFEE;;
# while not (Board.button `Centre) do Board.leds (Board.switches ()) done;;
# Board.beep 440 0.5;;
```

The lights follow the switches until the middle button is pressed; the
last line plays a note (lesson 6).

## 8. Saving anything

```ocaml
# let scores = [ ("ada", 42); ("alan", 37) ];;
# let oc = open_out_bin "scores.bin" in Marshal.to_channel oc scores []; close_out oc;;
# (Marshal.from_channel (open_in_bin "scores.bin") : (string * int) list);;
```

## 9. The network

With a cable in, the machine gets an address by DHCP and speaks TCP/IP,
DNS, NTP and HTTP, all in OCaml. Eio and cohttp-eio load from the card on
demand (make the directory with `tools/eio-lib.sh`, copy it to the card as
`/lib/eio`):

```ocaml
# #directory "/lib/eio";;
# #use "zinc_eio.ml";;        (* about 18 s: Eio, cohttp-eio, ZINC's Eio backend *)
# #mod_use "web.ml";;
# Web.get "http://example.com/";;
# Web.serve (fun path -> "<h1>Hello from the OCaml computer</h1><p>" ^ path);;
```

The last line prints the machine's address; open it on a phone. Ctrl-C
stops the server.

## Under the hood

- The processor's instruction set is OCaml's bytecode: `ocamlc`'s output
  runs on it directly, with the garbage collector, exceptions, effect
  handlers, `compare` and `hash` in hardware (`src/core.ml`).
- What the C runtime would do in C (formatting, maths, files on the card,
  Marshal, the stubs Eio's libraries need) is OCaml too, run by the same
  processor as firmware (`firmware/`).
- The network stack, the DNS and NTP clients and the Eio backend are OCaml
  (`board/`, `eio/`); so are the editor, the lessons and `Graphics`
  (`toplevel/`).
- Every test program is checked instruction by instruction against OCaml's
  own runtime (`test/`), and the board runs OCaml's conformance tests
  (`conformance/`).
