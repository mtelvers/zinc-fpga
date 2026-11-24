(* Parsing the instruction trace printed by the debug runtime:

     OCAMLRUNPARAM=t=2,v=0 ocamlrund prog.byte

   Before each instruction it prints:

     ##3
     [00]      2  MULINT
     env=0x5f090bbd9628=block<T0/s0>
     accu=0x5=long2
      sp=0x5f0946c87a88 @1:
     [1] 0x7=long3

   i.e. a step number, the domain and code offset (in words) with the
   instruction and its operands, then env, accu, the stack depth and the stack
   contents, all as they are *before* the instruction executes. Values are
   described in a word-size-independent way (long3, block<T0/s1>), which is what
   lets a 64-bit ocamlrund check a 32-bit core. *)

open! Base

module Value = struct
  type t =
    | Long of int
    | Block of
        { tag : int
        ; size : int
        }
    | Closure of
        { size : int
        ; code : int
        }
    | Code of int (* a code pointer: "code@30" *)
    | Custom (* custom[s2]: the size differs between 64- and 32-bit *)
    | Float of string (* as printed by C's %g *)
    | Float_array
    (* floatarray[s6] ...: compared by kind only. On 32-bit ocamlrund prints
       one double per *word*, i.e. twice as many as there are, reading past
       the end of the array. *)
    | String of
        { length : int
        ; prefix : string (* the first 31 bytes, unprintable ones as '?' *)
        }
    | Other of string
  [@@deriving equal, sexp_of]

  (* Parse the description after "0x...=". *)
  let of_description d =
    let scan format f = try Some (Stdlib.Scanf.sscanf d format f) with _ -> None in
    List.find_map
      ~f:Fn.id
      [ scan "long%d%!" (fun n -> Long n)
      ; scan "block<T%d/s%d>" (fun tag size -> Block { tag; size })
      ; scan "closure[s%d,cod%d]" (fun size code -> Closure { size; code })
      ; scan "code@%d" (fun pc -> Code pc)
      ; scan "custom[s%d]" (fun _ -> Custom)
      ; scan "float[s%d]=%[^=]" (fun _ g -> Float g)
      ; scan "floatarray[s%d]" (fun _ -> Float_array)
      ; (* string[s2L12]'Hello, ZINC!'=(...): the size in words depends on
           the word size, so only the length and bytes are kept. *)
        scan "string[s%dL%d]'%n" (fun _ length start ->
          String { length; prefix = String.sub d ~pos:start ~len:(Int.min length 31) })
      ]
    |> Option.value ~default:(Other d)
  ;;

  (* "accu=0x5=long2" -> Long 2; "[1] 0x7=long3" -> Long 3. The description
     itself may contain '=', as in "block<T0/s1>=(0xf)", so split on the first
     '=' after the "0x". *)
  let of_field s =
    match String.substr_index s ~pattern:"0x" with
    | None -> Other s
    | Some i ->
      (match String.lsplit2 (String.drop_prefix s i) ~on:'=' with
       | Some (_, d) -> of_description d
       | None -> Other s)
  ;;
end

type values =
  { env : Value.t
  ; accu : Value.t
  ; depth : int
  ; stack : Value.t list (* top first, at most 16 entries at t=2 *)
  }
[@@deriving sexp_of]

type step =
  { pc : int
  ; instruction : string (* opcode name and operands, e.g. "MAKEBLOCK1 0" *)
  ; values : values option (* [None] for a t=1 trace: instructions only *)
  }
[@@deriving sexp_of]

let opcode_name step =
  match String.lsplit2 step.instruction ~on:' ' with
  | Some (name, _) -> name
  | None -> step.instruction
;;

let parse_step lines =
  let find prefix =
    List.find_map lines ~f:(fun l ->
      String.chop_prefix (String.lstrip l) ~prefix |> Option.map ~f:(fun _ -> String.lstrip l))
  in
  let get prefix =
    match find prefix with
    | Some l -> l
    | None -> failwith ("trace: step without a " ^ prefix ^ " line")
  in
  let instr_line = get "[00]" in
  let pc, instruction =
    let rest = String.lstrip (String.drop_prefix instr_line 4) in
    match String.lsplit2 rest ~on:' ' with
    | Some (pc, instr) -> Int.of_string pc, String.strip instr
    | None -> failwith ("trace: can't parse " ^ instr_line)
  in
  let sp_line = get "sp=" in
  let depth =
    match String.lsplit2 sp_line ~on:'@' with
    | Some (_, d) -> Int.of_string (String.rstrip d ~drop:(Char.equal ':'))
    | None -> failwith ("trace: can't parse " ^ sp_line)
  in
  let stack =
    List.drop_while lines ~f:(fun l -> not (String.is_prefix (String.lstrip l) ~prefix:"sp="))
    |> List.tl
    |> Option.value ~default:[]
    |> List.filter ~f:(fun l -> String.is_prefix l ~prefix:"[")
    |> List.map ~f:Value.of_field
  in
  { pc
  ; instruction
  ; values =
      Some { env = Value.of_field (get "env="); accu = Value.of_field (get "accu="); depth; stack }
  }
;;

let parse_instruction line =
  let rest = String.lstrip (String.drop_prefix line 4) in
  match String.lsplit2 rest ~on:' ' with
  | Some (pc, instr) -> { pc = Int.of_string pc; instruction = String.strip instr; values = None }
  | None -> failwith ("trace: can't parse " ^ line)
;;

(* Split the output on "##N" lines and parse each step. Anything the program
   itself printed is ignored. A t=1 trace has no "##N" lines and no values,
   just one "[00] pc INSTRUCTION" line per step. *)
let of_string s =
  let lines = String.split_lines s in
  if not (List.exists lines ~f:(String.is_prefix ~prefix:"##"))
  then
    List.filter_map lines ~f:(fun l ->
      if String.is_prefix l ~prefix:"[00]" then Some (parse_instruction l) else None)
  else
  let rec group acc current = function
    | [] -> List.rev (if List.is_empty current then acc else List.rev current :: acc)
    | l :: rest when String.is_prefix l ~prefix:"##" ->
      group (if List.is_empty current then acc else List.rev current :: acc) [] rest
    | l :: rest -> group acc (l :: current) rest
  in
  match group [] [] lines with
  | [] -> []
  | _preamble :: steps when not (String.is_prefix s ~prefix:"##") ->
    List.map steps ~f:parse_step
  | steps -> List.map steps ~f:parse_step
;;

let read path = of_string (Stdio.In_channel.read_all path)
