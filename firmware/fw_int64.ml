(* caml_int64_format: printf's integer conversions of an int64, as the C
   runtime's (runtime/ints.c: parse_format, then the C library's printf).
   The format is "%" [flags] [width] ["." precision] conv, conv one of d i u
   x X o; flags among - 0 + space #. No Printf here: it would call this. *)

let digits ~base ~upper (x : int64) ~unsigned =
  let alphabet = if upper then "0123456789ABCDEF" else "0123456789abcdef" in
  let b = Int64.of_int base in
  let buf = Bytes.create 64 in
  let pos = ref 64 in
  let push c =
    decr pos;
    Bytes.set buf !pos c
  in
  if unsigned
  then (
    let x = ref x in
    if Int64.equal !x 0L then push '0';
    while not (Int64.equal !x 0L) do
      push alphabet.[Int64.to_int (Int64.unsigned_rem !x b)];
      x := Int64.unsigned_div !x b
    done)
  else (
    (* Negative: digit by digit on the negative value, so min_int works. *)
    let x = ref (if Int64.compare x 0L > 0 then Int64.neg x else x) in
    if Int64.equal !x 0L then push '0';
    while not (Int64.equal !x 0L) do
      push alphabet.[- Int64.to_int (Int64.rem !x b)];
      x := Int64.div !x b
    done);
  Bytes.sub_string buf !pos (64 - !pos)
;;

let format fmt (x : int64) =
  let n = String.length fmt in
  let i = ref 1 (* after the '%' *) in
  let minus = ref false
  and zero = ref false
  and plus = ref false
  and space = ref false
  and alt = ref false in
  let continue = ref true in
  while !continue && !i < n do
    (match fmt.[!i] with
     | '-' -> minus := true
     | '0' -> zero := true
     | '+' -> plus := true
     | ' ' -> space := true
     | '#' -> alt := true
     | _ -> continue := false);
    if !continue then incr i
  done;
  let number () =
    let v = ref 0 in
    while !i < n && fmt.[!i] >= '0' && fmt.[!i] <= '9' do
      v := (!v * 10) + Char.code fmt.[!i] - Char.code '0';
      incr i
    done;
    !v
  in
  let width = number () in
  let precision =
    if !i < n && fmt.[!i] = '.'
    then (
      incr i;
      Some (number ()))
    else None
  in
  (* Length modifiers (the runtime adds its own): skipped. *)
  while !i < n - 1 && (fmt.[!i] = 'l' || fmt.[!i] = 'L' || fmt.[!i] = 'n') do
    incr i
  done;
  let conv = fmt.[n - 1] in
  let signed = conv = 'd' || conv = 'i' in
  let base, upper =
    match conv with
    | 'x' -> 16, false
    | 'X' -> 16, true
    | 'o' -> 8, false
    | _ -> 10, false
  in
  let body = digits ~base ~upper x ~unsigned:(not signed) in
  (* A precision is a minimum number of digits; ".0" of zero is empty. *)
  let body =
    match precision with
    | Some 0 when Int64.equal x 0L -> ""
    | Some p when String.length body < p -> String.make (p - String.length body) '0' ^ body
    | _ -> body
  in
  let sign =
    if signed && Int64.compare x 0L < 0
    then "-"
    else if signed && !plus
    then "+"
    else if signed && !space
    then " "
    else ""
  in
  let prefix =
    if !alt && not (Int64.equal x 0L)
    then (
      match conv with
      | 'x' -> "0x"
      | 'X' -> "0X"
      | 'o' when String.length body = 0 || body.[0] <> '0' -> "0"
      | _ -> "")
    else ""
  in
  let len = String.length sign + String.length prefix + String.length body in
  if len >= width
  then sign ^ prefix ^ body
  else if !minus
  then sign ^ prefix ^ body ^ String.make (width - len) ' '
  else if !zero && precision = None
  then sign ^ prefix ^ String.make (width - len) '0' ^ body
  else String.make (width - len) ' ' ^ sign ^ prefix ^ body
;;
