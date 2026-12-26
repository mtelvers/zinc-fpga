# Examples: Eio and cohttp-eio on ZINC

ZINC runs OCaml 5 programs that use [Eio](https://github.com/ocaml-multicore/eio)
and [cohttp-eio](https://github.com/mirage/ocaml-cohttp), on its own Eio
backend (`eio/eio_zinc.ml`): fibres on the core's effects, `Eio.Net` on the
board's TCP/IP stack (`board/`), files on the SD card's FAT32 partition, the
core's time for the clocks.

There are two ways to use them.

## A program, built on a PC

The usual way: write a program, build it with dune, and run it on the board,
hosted or from the SD card. `eio/` has three:

| | |
|---|---|
| `eio/hello_cohttp.ml` | a web server: a page, `/files/` (the card's `www/`, with PUT and DELETE), `/big` (64 KB) |
| `eio/hello_client.ml` | cohttp-eio's client: pages fetched by name (DNS) and by address |
| `eio/fs_test.ml` | `Eio.Path` on the card's files |

```
day10 exec . -- dune build eio
tools/zinc-pi.sh run _build/default/eio/hello_cohttp.bc        # with the host
tools/zinc-pi.sh sd-write _build/default/eio/hello_cohttp.bc   # alone: SW0 up, CPU RESET
```

A program's main is `Eio_zinc.run (fun env -> ...)`, with `env#net`,
`env#clock`, `env#mono_clock`, `env#cwd`/`env#fs` and `env#stdout`, after
`Zinc_board.Net.dhcp ()` for an address. `env#clock` counts from the
core's start until `Eio_zinc.sync_clock ()` sets it by NTP (DHCP's server,
else pool.ntp.org): then it's UTC, and `Zinc_board.Ntp.to_string` shows it.
Without Eio, `Zinc_board.Ntp.sync ()` and `Ntp.now ()`.

## From the toplevel, with #load

The board's own toplevel can load the libraries from the SD card, so that
Eio code can be written and run on the board itself (with `Zinc.edit`, say).
Make the directory, and copy it to the card (as `lib/eio`, say):

```
tools/eio-lib.sh /tmp/eio      # the .cma (without debug events), .cmi, zinc_eio.ml, web.ml
```

Then, at the toplevel:

```
# #directory "/lib/eio";;
# #use "zinc_eio.ml";;          (* #loads Eio, cohttp-eio, Eio_zinc *)
# #mod_use "web.ml";;           (* Web: get and serve, below *)
# Web.get "http://example.com/";;
# Web.serve (fun path -> "<h1>Hello from the OCaml computer</h1>" ^ path);;
```

`Web.serve` runs until Ctrl-C. On the board alone, `#use "zinc_eio.ml"`
takes about 18 s (30 libraries, 2.4 MB) and `#mod_use "web.ml"` about 12 s
(it's compiled there); none of it is in the toplevel's image until it's
asked for. The toplevel finds a library's C primitives in its own table of
all of ZINC's (`toplevel/prims_gen.ml`): the firmware's replacements for
bigstringaf's, cstruct's and mtime's stubs, say.

`web.ml` is this directory's: a page of OCaml on top of `Eio_zinc` and
cohttp-eio, a starting point for more.
