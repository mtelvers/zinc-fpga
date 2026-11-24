(* The OCaml bytecode instruction set, in the order of [enum instructions] in
   OCaml 5.5's runtime/caml/instruct.h. The constructor order *is* the encoding:
   [to_int] is the position in this list. The tests check every name against
   what ocamlrund prints, so a mistake in the order shows up there. *)

open! Base

type t =
  | ACC0
  | ACC1
  | ACC2
  | ACC3
  | ACC4
  | ACC5
  | ACC6
  | ACC7
  | ACC
  | PUSH
  | PUSHACC0
  | PUSHACC1
  | PUSHACC2
  | PUSHACC3
  | PUSHACC4
  | PUSHACC5
  | PUSHACC6
  | PUSHACC7
  | PUSHACC
  | POP
  | ASSIGN
  | ENVACC1
  | ENVACC2
  | ENVACC3
  | ENVACC4
  | ENVACC
  | PUSHENVACC1
  | PUSHENVACC2
  | PUSHENVACC3
  | PUSHENVACC4
  | PUSHENVACC
  | PUSH_RETADDR
  | APPLY
  | APPLY1
  | APPLY2
  | APPLY3
  | APPTERM
  | APPTERM1
  | APPTERM2
  | APPTERM3
  | RETURN
  | RESTART
  | GRAB
  | CLOSURE
  | CLOSUREREC
  | OFFSETCLOSUREM3
  | OFFSETCLOSURE0
  | OFFSETCLOSURE3
  | OFFSETCLOSURE
  | PUSHOFFSETCLOSUREM3
  | PUSHOFFSETCLOSURE0
  | PUSHOFFSETCLOSURE3
  | PUSHOFFSETCLOSURE
  | GETGLOBAL
  | PUSHGETGLOBAL
  | GETGLOBALFIELD
  | PUSHGETGLOBALFIELD
  | SETGLOBAL
  | ATOM0
  | ATOM
  | PUSHATOM0
  | PUSHATOM
  | MAKEBLOCK
  | MAKEBLOCK1
  | MAKEBLOCK2
  | MAKEBLOCK3
  | MAKEFLOATBLOCK
  | GETFIELD0
  | GETFIELD1
  | GETFIELD2
  | GETFIELD3
  | GETFIELD
  | GETFLOATFIELD
  | SETFIELD0
  | SETFIELD1
  | SETFIELD2
  | SETFIELD3
  | SETFIELD
  | SETFLOATFIELD
  | VECTLENGTH
  | GETVECTITEM
  | SETVECTITEM
  | GETBYTESCHAR
  | SETBYTESCHAR
  | BRANCH
  | BRANCHIF
  | BRANCHIFNOT
  | SWITCH
  | BOOLNOT
  | PUSHTRAP
  | POPTRAP
  | RAISE
  | CHECK_SIGNALS
  | C_CALL1
  | C_CALL2
  | C_CALL3
  | C_CALL4
  | C_CALL5
  | C_CALLN
  | CONST0
  | CONST1
  | CONST2
  | CONST3
  | CONSTINT
  | PUSHCONST0
  | PUSHCONST1
  | PUSHCONST2
  | PUSHCONST3
  | PUSHCONSTINT
  | NEGINT
  | ADDINT
  | SUBINT
  | MULINT
  | DIVINT
  | MODINT
  | ANDINT
  | ORINT
  | XORINT
  | LSLINT
  | LSRINT
  | ASRINT
  | EQ
  | NEQ
  | LTINT
  | LEINT
  | GTINT
  | GEINT
  | OFFSETINT
  | OFFSETREF
  | ISINT
  | GETMETHOD
  | BEQ
  | BNEQ
  | BLTINT
  | BLEINT
  | BGTINT
  | BGEINT
  | ULTINT
  | UGEINT
  | BULTINT
  | BUGEINT
  | GETPUBMET
  | GETDYNMET
  | STOP
  | EVENT
  | BREAK
  | RERAISE
  | RAISE_NOTRACE
  | GETSTRINGCHAR
  | PERFORM
  | RESUME
  | RESUMETERM
  | REPERFORMTERM
[@@deriving compare, enumerate, equal, sexp_of]

let by_int = Array.of_list all
let count = Array.length by_int
let of_int i = if i >= 0 && i < count then Some by_int.(i) else None

let to_int =
  let table = Hashtbl.Poly.create () in
  Array.iteri by_int ~f:(fun i op -> Hashtbl.set table ~key:op ~data:i);
  fun op -> Hashtbl.find_exn table op
;;

let to_string t = Sexp.to_string (sexp_of_t t)

(* How each instruction's operands are laid out, from OCaml 5.5.2's
   tools/dumpobj.ml ([op_shapes]). Used by the host tools to walk the code
   instruction by instruction. *)
module Shape = struct
  type t =
    | Nothing
    | Uint
    | Sint
    | Uint_Uint
    | Disp
    | Uint_Disp
    | Sint_Disp
    | Getglobal
    | Getglobal_Uint
    | Setglobal
    | Primitive
    | Uint_Primitive
    | Switch (* n, then (n land 0xFFFF) + (n lsr 16) displacements *)
    | Closurerec (* nfuncs, nvars, then nfuncs displacements *)
    | Pubmet
  [@@deriving sexp_of]
end

let shape : t -> Shape.t = function
  | ACC0 | ACC1 | ACC2 | ACC3 | ACC4 | ACC5 | ACC6 | ACC7 | PUSH | PUSHACC0 | PUSHACC1 | PUSHACC2 | PUSHACC3 | PUSHACC4 | PUSHACC5 | PUSHACC6 | PUSHACC7 | ENVACC1 | ENVACC2 | ENVACC3 | ENVACC4 | PUSHENVACC1 | PUSHENVACC2 | PUSHENVACC3 | PUSHENVACC4 | APPLY1 | APPLY2 | APPLY3 | RESTART | OFFSETCLOSUREM3 | OFFSETCLOSURE0 | OFFSETCLOSURE3 | PUSHOFFSETCLOSUREM3 | PUSHOFFSETCLOSURE0 | PUSHOFFSETCLOSURE3 | ATOM0 | PUSHATOM0 | GETFIELD0 | GETFIELD1 | GETFIELD2 | GETFIELD3 | SETFIELD0 | SETFIELD1 | SETFIELD2 | SETFIELD3 | VECTLENGTH | GETVECTITEM | SETVECTITEM | GETSTRINGCHAR | GETBYTESCHAR | SETBYTESCHAR | BOOLNOT | POPTRAP | RAISE | CHECK_SIGNALS | CONST0 | CONST1 | CONST2 | CONST3 | PUSHCONST0 | PUSHCONST1 | PUSHCONST2 | PUSHCONST3 | NEGINT | ADDINT | SUBINT | MULINT | DIVINT | MODINT | ANDINT | ORINT | XORINT | LSLINT | LSRINT | ASRINT | EQ | NEQ | LTINT | LEINT | GTINT | GEINT | ISINT | GETMETHOD | GETDYNMET | ULTINT | UGEINT | PERFORM | RESUME | STOP | EVENT | BREAK | RERAISE | RAISE_NOTRACE -> Shape.Nothing
  | ACC | PUSHACC | POP | ASSIGN | ENVACC | PUSHENVACC | APPLY | APPTERM1 | APPTERM2 | APPTERM3 | RETURN | GRAB | ATOM | PUSHATOM | MAKEBLOCK1 | MAKEBLOCK2 | MAKEBLOCK3 | MAKEFLOATBLOCK | GETFIELD | GETFLOATFIELD | SETFIELD | SETFLOATFIELD | RESUMETERM | REPERFORMTERM -> Shape.Uint
  | PUSH_RETADDR | BRANCH | BRANCHIF | BRANCHIFNOT | PUSHTRAP -> Shape.Disp
  | APPTERM | MAKEBLOCK -> Shape.Uint_Uint
  | CLOSURE | BULTINT | BUGEINT -> Shape.Uint_Disp
  | CLOSUREREC -> Shape.Closurerec
  | OFFSETCLOSURE | PUSHOFFSETCLOSURE | CONSTINT | PUSHCONSTINT | OFFSETINT | OFFSETREF -> Shape.Sint
  | GETGLOBAL | PUSHGETGLOBAL -> Shape.Getglobal
  | GETGLOBALFIELD | PUSHGETGLOBALFIELD -> Shape.Getglobal_Uint
  | SETGLOBAL -> Shape.Setglobal
  | SWITCH -> Shape.Switch
  | C_CALL1 | C_CALL2 | C_CALL3 | C_CALL4 | C_CALL5 -> Shape.Primitive
  | C_CALLN -> Shape.Uint_Primitive
  | GETPUBMET -> Shape.Pubmet
  | BEQ | BNEQ | BLTINT | BLEINT | BGTINT | BGEINT -> Shape.Sint_Disp
;;

(* Number of operand words for fixed-size instructions; [None] for SWITCH and
   CLOSUREREC, whose length depends on their first operands. *)
let operand_words t =
  match (shape t : Shape.t) with
  | Nothing -> Some 0
  | Uint | Sint | Disp | Getglobal | Setglobal | Primitive -> Some 1
  | Uint_Uint | Uint_Disp | Sint_Disp | Getglobal_Uint | Uint_Primitive | Pubmet -> Some 2
  | Switch | Closurerec -> None
;;
