(* Objects: method calls (GETPUBMET, GETDYNMET via send), inherited and
   private methods (GETMETHOD), object ids (caml_set_oo_id). *)

let say s = print_string s; print_newline ()
let say_int s n = print_string s; print_int n; print_newline ()

class counter init =
  object (self)
    val mutable n = init
    method get = n
    method incr = n <- n + 1; self
    method private secret = n * 100
    method reveal = self#secret + 1
  end

class shape name =
  object
    method name : string = name
    method area = 0
    method describe = name ^ " of area " ^ string_of_int (0 + 0)
  end

class square side =
  object (self)
    inherit shape "square" as super
    method! area = side * side
    method! describe = super#describe ^ " (really " ^ string_of_int self#area ^ ")"
  end

class circle r =
  object
    inherit shape "circle"
    method! area = 3 * r * r
    method radius = r
  end

let total_area (l : shape list) = List.fold_left (fun acc s -> acc + s#area) 0 l

let () =
  let c = new counter 5 in
  say_int "counter: " (c#incr#incr#get);
  say_int "reveal: " c#reveal;
  let shapes = [ new square 3; (new circle 2 :> shape); new shape "blob" ] in
  say_int "total area: " (total_area shapes);
  List.iter (fun s -> say s#describe) shapes;
  (* Immediate objects and structural typing. *)
  let point = object method x = 3 method y = 4 end in
  let len p = p#x * p#x + p#y * p#y in
  say_int "len2: " (len point);
  (* Distinct ids. *)
  let a = new counter 0 and b = new counter 0 in
  say (if Oo.id a <> Oo.id b then "distinct ids" else "same ids!");
  (* Copies. *)
  let d = Oo.copy c in
  ignore (d#incr);
  say_int "copy: " d#get;
  say_int "original: " c#get
