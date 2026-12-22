(* Polymorphic comparison, for a core without a host
   (Zinc_isa.Primitive.fallbacks): the cases the core's own caml_compare
   leaves to the host - Forward blocks, objects (exceptions: by their ids),
   abstract, functional and continuation values (which raise), custom
   blocks other than boxed integers, structures deeper than its stack - as
   runtime/compare.c. Nothing here compares polymorphically (it would come
   back here): ints, floats and strings only. *)

exception Unordered

let forward_tag = 250
let abstract_tag = 251
let closure_tag = 247
let infix_tag = 249
let cont_tag = 245
let object_tag = 248
let string_tag = 252
let double_tag = 253
let double_array_tag = 254
let custom_tag = 255

let int_cmp (a : int) (b : int) = if a < b then -1 else if a > b then 1 else 0

(* NaN: equal to itself when total (compare), else unordered. *)
let float_cmp ~total (a : float) (b : float) =
  if a < b
  then -1
  else if a > b
  then 1
  else if a = b
  then 0
  else if not total
  then raise Unordered
  else if a = a
  then 1 (* b is NaN *)
  else if b = b
  then -1
  else 0
;;

let id (c : Obj.t) : int = Obj.obj (Obj.field c 0)

(* Custom blocks: ZINC's identifiers (Zinc_isa.Layout): boxed integers by
   value; others can't be compared. *)
let custom_cmp (a : Obj.t) (b : Obj.t) =
  let ia = id a
  and ib = id b in
  if ia <> ib
  then int_cmp ia ib
  else if ia = Char.code 'j'
  then Int64.compare (Obj.obj a) (Obj.obj b)
  else if ia = Char.code 'i'
  then Int32.compare (Obj.obj a) (Obj.obj b)
  else if ia = Char.code 'n'
  then Nativeint.compare (Obj.obj a) (Obj.obj b)
  else invalid_arg "compare: abstract value"
;;

let rec cmp ~total (a : Obj.t) (b : Obj.t) =
  if a == b && total
  then 0
  else if Obj.is_int a
  then
    if Obj.is_int b
    then int_cmp (Obj.obj a) (Obj.obj b)
    else if Obj.tag b = forward_tag
    then cmp ~total a (Obj.field b 0)
    else -1
  else if Obj.is_int b
  then if Obj.tag a = forward_tag then cmp ~total (Obj.field a 0) b else 1
  else (
    let ta = Obj.tag a
    and tb = Obj.tag b in
    if ta = forward_tag
    then cmp ~total (Obj.field a 0) b
    else if tb = forward_tag
    then cmp ~total a (Obj.field b 0)
    else (
      let norm t = if t = infix_tag then closure_tag else t in
      if norm ta <> norm tb
      then int_cmp (norm ta) (norm tb)
      else if ta = string_tag
      then String.compare (Obj.obj a) (Obj.obj b)
      else if ta = double_tag
      then float_cmp ~total (Obj.obj a) (Obj.obj b)
      else if ta = double_array_tag
      then (
        let fa : float array = Obj.obj a
        and fb : float array = Obj.obj b in
        let la = Array.length fa
        and lb = Array.length fb in
        if la <> lb
        then int_cmp la lb
        else (
          let rec go i =
            if i = la
            then 0
            else (
              let c = float_cmp ~total (Array.unsafe_get fa i) (Array.unsafe_get fb i) in
              if c <> 0 then c else go (i + 1))
          in
          go 0))
      else if ta = abstract_tag
      then invalid_arg "compare: abstract value"
      else if ta = closure_tag || ta = infix_tag
      then invalid_arg "compare: functional value"
      else if ta = cont_tag
      then invalid_arg "compare: continuation value"
      else if ta = object_tag
      then int_cmp (Obj.obj (Obj.field a 1)) (Obj.obj (Obj.field b 1))
      else if ta = custom_tag
      then custom_cmp a b
      else (
        let sa = Obj.size a
        and sb = Obj.size b in
        if sa <> sb
        then int_cmp sa sb
        else (
          let rec go i =
            if i = sa
            then 0
            else (
              let c = cmp ~total (Obj.field a i) (Obj.field b i) in
              if c <> 0 then c else go (i + 1))
          in
          go 0))))
;;

(* As compare.c: caml_compare is total; the others are false when
   unordered (NaN). *)
let compare (a : Obj.t) (b : Obj.t) : int = cmp ~total:true a b
let test f (a : Obj.t) (b : Obj.t) : bool = match cmp ~total:false a b with c -> f c | exception Unordered -> false
let equal a b = test (fun c -> c = 0) a b
let notequal a b = not (test (fun c -> c = 0) a b)
let lessthan a b = test (fun c -> c < 0) a b
let lessequal a b = test (fun c -> c <= 0) a b
let greaterthan a b = test (fun c -> c > 0) a b
let greaterequal a b = test (fun c -> c >= 0) a b
