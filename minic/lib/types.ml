exception TypeError of Errors.error

type t =
  | Any
  | All of int
  | Some of int
  | Int
  | Float
  | Bool
  | Char
  | Unit
  | List of t
  | Fn of t * t
  | Tuple of t list

let rec t_to_str (t : t) : string =
  match t with
  | Any -> "any"
  | All n -> Printf.sprintf "all %d" n
  | Some n -> Printf.sprintf "some %d" n
  | Int -> "int"
  | Float -> "float"
  | Bool -> "bool"
  | Char -> "char"
  | Unit -> "void"
  | List t -> Printf.sprintf "list <%s>" (t_to_str t)
  | Fn (t1, t2) -> Printf.sprintf "%s -> %s" (t_to_str t1) (t_to_str t2)
  | Tuple ts ->
      Printf.sprintf "(%s)" (String.concat ", " (List.map t_to_str ts))

let print t lvl =
  print_string (String.make (2 * lvl) ' ');
  print_endline (t_to_str t)

(* HM unification *)
let rec walk t assignments : t =
  match t with
  | All n -> (
      match Hashtbl.find_opt assignments n with
      | None -> t
      | Some t' -> walk t' assignments)
  | _ -> t

let rec apply t assignments =
  match t with
  | Any -> t
  | All n -> walk t assignments
  | Some n -> walk t assignments
  | Int | Float | Bool | Char | Unit -> t
  | List t' -> List (apply t' assignments)
  | Fn (t1, t2) -> Fn (apply t1 assignments, apply t2 assignments)
  | Tuple ts -> Tuple (List.map (fun t -> apply t assignments) ts)

let unify t_def t_call assignments span =
  let unify_err t0 t1 span =
    TypeError
      {
        v =
          Printf.sprintf "failed to unify %s with %s" (t_to_str t0)
            (t_to_str t1);
        span;
      }
  in
  let rec occurs n t =
    match walk t assignments with
    | All n' -> n == n'
    | Any | Some _ | Int | Float | Bool | Char | Unit -> false
    | List t' -> occurs n t'
    | Fn (f, t) -> occurs n f || occurs n t
    | Tuple ts -> List.fold_left (fun acc t -> acc || occurs n t) false ts
  in
  let assign n t =
    let t' = walk t assignments in
    if occurs n t then
      raise
        (TypeError
           {
             v =
               Printf.sprintf "failed to unify: %s occurs in %s (from %s)"
                 (t_to_str (All n)) (t_to_str t') (t_to_str t);
             span;
           })
    else Hashtbl.replace assignments n t'
  in
  let rec helper t_def t_call =
    let td', tc' = (walk t_def assignments, walk t_call assignments) in
    match (td', tc') with
    | Any, _ -> tc'
    | _, Any -> td'
    | All n0, _ ->
        assign n0 tc';
        tc'
    | _, All n1 ->
        assign n1 td';
        td'
    | Some n0, Some n1 ->
        if n0 = n1 then td' else raise (unify_err t_def t_call span)
    | Int, Int | Float, Float | Bool, Bool | Char, Char | Unit, Unit -> t_def
    | List t0, List t1 -> List (helper t0 t1)
    | Fn (from0, to0), Fn (from1, to1) -> Fn (helper from0 from1, helper to0 to1)
    | Tuple ts0, Tuple ts1 ->
        if List.length ts0 <> List.length ts1 then
          raise (unify_err t_def t_call span)
        else Tuple (List.map2 (fun t0 t1 -> helper t0 t1) ts0 ts1)
    | _ -> raise (unify_err t_def t_call span)
  in
  helper t_def t_call
