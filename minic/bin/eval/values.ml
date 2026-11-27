open Minic_lib

type value =
  | Nil
  | Int of int
  | Float of float
  | Bool of bool
  | Char of char
  | Void
  | List of value array
  | Tuple of value list
  (* closure captures, sym count, body loc *)
  | Fn of value array * int * int
  | Builtin of ((int -> value Array.t -> value) -> value Stack.t -> value)

(* recursively print a value, indented by lvl *)
let rec print (v : value) lvl : unit =
  let indent = String.make (2 * lvl) ' ' in
  match v with
  | Nil -> Printf.printf "%suninitialized\n" indent
  | Int n -> Printf.printf "%sint %d\n" indent n
  | Float n -> Printf.printf "%sfloat %f\n" indent n
  | Bool b -> Printf.printf "%sbool %b\n" indent b
  | Char c -> Printf.printf "%schar %c\n" indent c
  | Void -> Printf.printf "%svoid\n" indent
  | List a ->
      Printf.printf "%slist [%d]\n" indent (Array.length a);
      Array.iter (fun v -> print v (lvl + 1)) a
  | Tuple ts ->
      Printf.printf "%stuple [%d]\n" indent (List.length ts);
      List.iter (fun v -> print v (lvl + 1)) ts
  | Fn (c, symcnt, loc) ->
      Printf.printf "%sfn @ %d\n" indent loc;
      Array.iteri
        (fun i v ->
          let indent = String.make (2 * (lvl + 1)) ' ' in
          Printf.printf "%s%d =\n" indent i;
          print v (lvl + 1))
        c
  | Builtin _ -> Printf.printf "%sbuiltin\n" indent

let print_top v = print v 0
