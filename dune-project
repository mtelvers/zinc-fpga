(lang dune 3.11)

(name zinc_fpga)

(generate_opam_files true)

(license ISC)

(package
 (name zinc_fpga)
 (allow_empty)
 (synopsis "An OCaml bytecode (ZINC) CPU in Hardcaml for the Nexys A7-100T")
 (depends
  (ocaml
   (>= 5.3.0))
  ; programs for the board (eio/): cohttp-eio on ZINC's own Eio backend
  eio
  cohttp-eio
  (hardcaml
   (and
    (>= v0.17)
    (< v0.18~)))
  (ppx_hardcaml
   (and
    (>= v0.17)
    (< v0.18~)))
  (ppx_jane
   (and
    (>= v0.17)
    (< v0.18~)))
  (stdio
   (and
    (>= v0.17)
    (< v0.18~)))
  (ppx_expect
   (and
    (>= v0.17)
    (< v0.18~)
    :with-test))))
