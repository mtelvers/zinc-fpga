(* caml_lex_engine and caml_new_lex_engine: ocamllex's automaton
   interpreters, as runtime/lexing.c. The tables are strings of 16-bit
   little-endian signed entries. *)

let short tbl n =
  let lo = Char.code (String.unsafe_get tbl (2 * n))
  and hi = Char.code (String.unsafe_get tbl ((2 * n) + 1)) in
  let v = lo lor (hi lsl 8) in
  if v >= 0x8000 then v - 0x10000 else v
;;

(* The memory moves of the new engine: pairs (dst, src) of bytes from [pc]
   in lex_code, to 0xff. A src of 0xff is [fill]. *)
let run code pc (mem : int array) fill =
  let pc = ref pc in
  while Char.code (String.unsafe_get code !pc) <> 0xff do
    let dst = Char.code (String.unsafe_get code !pc)
    and src = Char.code (String.unsafe_get code (!pc + 1)) in
    Array.unsafe_set mem dst (if src = 0xff then fill else Array.unsafe_get mem src);
    pc := !pc + 2
  done
;;

let engine ~memory (tbl : Lexing.lex_tables) start_state (lexbuf : Lexing.lexbuf) =
  let rec step s =
    let base = short tbl.lex_base s in
    if base < 0
    then (
      if memory then run tbl.lex_code (short tbl.lex_base_code s) lexbuf.lex_mem (-1);
      -base - 1)
    else (
      let backtrk = short tbl.lex_backtrk s in
      if backtrk >= 0
      then (
        if memory then run tbl.lex_code (short tbl.lex_backtrk_code s) lexbuf.lex_mem (-1);
        lexbuf.lex_last_pos <- lexbuf.lex_curr_pos;
        lexbuf.lex_last_action <- backtrk);
      let c =
        if lexbuf.lex_curr_pos >= lexbuf.lex_buffer_len
        then if lexbuf.lex_eof_reached then 256 else -1
        else (
          let c = Char.code (Bytes.unsafe_get lexbuf.lex_buffer lexbuf.lex_curr_pos) in
          lexbuf.lex_curr_pos <- lexbuf.lex_curr_pos + 1;
          c)
      in
      if c < 0
      then (* Refill, then come back to this state. *)
        -s - 1
      else (
        let next =
          if short tbl.lex_check (base + c) = s
          then short tbl.lex_trans (base + c)
          else short tbl.lex_default s
        in
        if next < 0
        then (
          lexbuf.lex_curr_pos <- lexbuf.lex_last_pos;
          if lexbuf.lex_last_action = -1
          then failwith "lexing: empty token"
          else lexbuf.lex_last_action)
        else (
          if memory
          then (
            let base_code = short tbl.lex_base_code s in
            let pc =
              if short tbl.lex_check_code (base_code + c) = s
              then short tbl.lex_trans_code (base_code + c)
              else short tbl.lex_default_code s
            in
            if pc > 0 then run tbl.lex_code pc lexbuf.lex_mem lexbuf.lex_curr_pos);
          if c = 256 then lexbuf.lex_eof_reached <- false;
          step next)))
  in
  if start_state >= 0
  then (
    lexbuf.lex_start_pos <- lexbuf.lex_curr_pos;
    lexbuf.lex_last_pos <- lexbuf.lex_curr_pos;
    lexbuf.lex_last_action <- -1;
    step start_state)
  else step (-start_state - 1)
;;

let lex_engine tbl state lexbuf = engine ~memory:false tbl state lexbuf
let new_lex_engine tbl state lexbuf = engine ~memory:true tbl state lexbuf
