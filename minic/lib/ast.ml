type pt =
  | PtBase of string * parsed_type list
  | PtList of parsed_type
  | PtFn of parsed_type * parsed_type
  | PtTup of parsed_type list
  | PtUnit

and parsed_type = pt Loc.spanned

type prm = PrmUnit | PrmLeaf of string * parsed_type | PrmTuple of param list
and param = prm Loc.spanned

type typevars = string list
type pattern = PtrnUnit | PtrnLeaf of string | PtrnTuple of pattern list
type typedef = string * typevars * parsed_type

type e =
  (* atoms *)
  | Int of int
  | Float of float
  | Char of char
  | Str of string
  | Name of string
  | True
  | False
  | Void
  (* arith *)
  | Neg of expr
  | Pos of expr
  | Add of expr * expr
  | Sub of expr * expr
  | Mul of expr * expr
  | Div of expr * expr
  | Mod of expr * expr
  (* logic *)
  | Not of expr
  | And of expr * expr
  | Or of expr * expr
  | Xor of expr * expr
  (* comp *)
  | Eq of expr * expr
  | Gt of expr * expr
  | Lt of expr * expr
  | Neq of expr * expr
  | Ge of expr * expr
  | Le of expr * expr
  (* lists *)
  | List of expr list
  | At of expr * expr
  (* tuples *)
  | Tuple of expr list
  (* function *)
  | FnVal of typevars * param * parsed_type * expr
  | FnCall of expr * expr
  (* decs *)
  | If of expr * expr * expr
  | Block of stmt Queue.t * expr

and expr = e Loc.spanned

and stmt =
  | Typedef of typedef
  | Let of pattern * expr
  | Fun of string * string list * param * parsed_type * expr
  | Expr of expr

let rec print p lvl =
  Queue.iter
    (fun stmt ->
      match stmt with
      | Expr expr -> print_expr expr lvl
      | Typedef td -> print_typedef td lvl
      | Let (p, e) ->
          print_string (String.make (2 * lvl) ' ');
          Printf.printf "let : name = %s\n" (ptrn2s p);
          print_expr e (lvl + 1)
      | Fun (n, tvs, p, t, body) ->
          print_string (String.make (2 * lvl) ' ');
          Printf.printf "fun %s [%s] (%s) -> %s\n" n (String.concat " " tvs)
            (param2s p) (pt2s t);
          print_expr body (lvl + 1))
    p

and print_expr (expr : expr) lvl : unit =
  Loc.print expr.span;
  print_string (String.make (2 * lvl) ' ');
  match expr.v with
  | Int n -> Printf.printf "%d\n" n
  | Float n -> Printf.printf "%f\n" n
  | Char c -> Printf.printf "%c\n" c
  | Str s -> Printf.printf "%s\n" s
  | Name n -> Printf.printf "name %s\n" n
  | True -> Printf.printf "true\n"
  | False -> Printf.printf "false\n"
  | Void -> Printf.printf "void\n"
  | Neg e ->
      Printf.printf "neg\n";
      print_expr e (lvl + 1)
  | Pos e ->
      Printf.printf "pos\n";
      print_expr e (lvl + 1)
  | Not e ->
      Printf.printf "not\n";
      print_expr e (lvl + 1)
  | Eq (e1, e2) ->
      Printf.printf "eq\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Neq (e1, e2) ->
      Printf.printf "eq\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Gt (e1, e2) ->
      Printf.printf "gt\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Ge (e1, e2) ->
      Printf.printf "ge\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Lt (e1, e2) ->
      Printf.printf "lt\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Le (e1, e2) ->
      Printf.printf "le\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Add (e1, e2) ->
      Printf.printf "add\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Sub (e1, e2) ->
      Printf.printf "sub\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Mul (e1, e2) ->
      Printf.printf "mul\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Div (e1, e2) ->
      Printf.printf "div\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Mod (e1, e2) ->
      Printf.printf "mod\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | And (e1, e2) ->
      Printf.printf "and\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Or (e1, e2) ->
      Printf.printf "or\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Xor (e1, e2) ->
      Printf.printf "xor\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | List es ->
      Printf.printf "list\n";
      List.fold_left (fun () -> fun e -> print_expr e (lvl + 1)) () es
  | At (e1, e2) ->
      Printf.printf "at\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Tuple es ->
      Printf.printf "tuple\n";
      List.fold_left (fun () -> fun e -> print_expr e (lvl + 1)) () es
  | FnVal (tvs, p, t, body) ->
      Printf.printf "fnval [%s] (%s) -> %s\n" (String.concat " " tvs)
        (param2s p) (pt2s t);
      print_expr body (lvl + 1)
  | FnCall (e1, e2) ->
      Printf.printf "fncall\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | If (e, ds, ds2) ->
      Printf.printf "if then else\n";
      print_expr e (lvl + 1);
      print_expr ds (lvl + 1);
      print_expr ds2 (lvl + 1)
  | Block (head, tail) ->
      Printf.printf "block\n";
      print head (lvl + 1);
      print_expr tail (lvl + 1)

and print_typedef (name, tvs, t) lvl =
  Printf.printf "[%s] " (String.concat " " tvs);
  print_string (String.make (2 * lvl) ' ');
  print_endline (name ^ pt2s t)

and param2s (param : param) =
  match param.v with
  | PrmUnit -> "()"
  | PrmLeaf (name, mt) -> Printf.sprintf "%s: %s" name (pt2s mt)
  | PrmTuple ps ->
      ps
      |> List.map (fun t -> param2s t)
      |> List.fold_left (fun acc s -> acc ^ s ^ ",") ""
      |> Printf.sprintf "(%s)"

and ptrn2s (ptrn : pattern) =
  match ptrn with
  | PtrnUnit -> "()"
  | PtrnLeaf name -> name
  | PtrnTuple ps ->
      ps
      |> List.map (fun t -> ptrn2s t)
      |> List.fold_left (fun acc s -> acc ^ s ^ ",") ""
      |> Printf.sprintf "(%s)"

and pt2s t : string =
  match t.v with
  | PtUnit -> "()"
  | PtBase (s, ps) ->
      Printf.sprintf "%s <%s>" s (ps |> List.map pt2s |> String.concat ", ")
  | PtList t -> Printf.sprintf "%s[]" (pt2s t)
  | PtFn (t1, t2) -> Printf.sprintf "%s -> %s" (pt2s t1) (pt2s t2)
  | PtTup ts ->
      ts |> List.map pt2s |> String.concat ", " |> Printf.sprintf "(%s)"
