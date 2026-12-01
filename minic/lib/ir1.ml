(* IR-1 - SSA form *)

type rt =
  | RtBase of int * resolved_type list
  | RtList of resolved_type
  | RtFn of resolved_type * resolved_type
  | RtTup of resolved_type list
  | RtUnit

and resolved_type = rt Loc.spanned

type typevars = int list
type param = PrmUnit | PrmLeaf of int * resolved_type | PrmTuple of param list
type pattern = PtrnUnit | PtrnLeaf of int | PtrnTuple of pattern list
type typedef = int * typevars * resolved_type

type e =
  (* atoms *)
  | Int of int
  | Float of float
  | Char of char
  | Str of string
  | Name of int
  | Bool of bool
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
  | Neq of expr * expr
  | Gt of expr * expr
  | Ge of expr * expr
  | Lt of expr * expr
  | Le of expr * expr
  (* lists *)
  | List of expr list
  | At of expr * expr
  (* tuple *)
  | Tuple of expr list
  (* function *)
  (* type vars, param, closure, return type, self, symcnt, body*)
  | FnVal of typevars * param * int list * resolved_type * int * int * expr
  | FnCall of expr * expr
  (* decs *)
  | If of expr * expr * expr
  (* closure captures, body *)
  | Block of stmt Array.t * expr

and expr = e Loc.spanned
and stmt = Typedef of typedef | Let of pattern * expr | Expr of expr

type program = (stmt Array.t * expr) * int

let rec print (head, tail) lvl =
  Array.iter
    (fun stmt ->
      match stmt with
      | Typedef td -> print_typedef td lvl
      | Let (p, e) ->
          print_string (String.make (2 * lvl) ' ');
          Printf.printf "let %s\n" (ptrn2s1 p);
          print_expr e (lvl + 1)
      | Expr expr -> print_expr expr lvl)
    head;
  print_expr tail lvl

and print_expr (expr : expr) lvl : unit =
  print_string (String.make (2 * lvl) ' ');
  match expr.v with
  | Int n -> Printf.printf "%d\n" n
  | Float n -> Printf.printf "%f\n" n
  | Char c -> Printf.printf "%c\n" c
  | Str s -> Printf.printf "%s\n" s
  | Name n -> Printf.printf "name %d\n" n
  | Bool b -> Printf.printf "%s\n" (if b then "true" else "false")
  | Void -> Printf.printf "void\n"
  | Neg e ->
      Printf.printf "neg\n";
      print_expr e (lvl + 1)
  | Pos e ->
      Printf.printf "pos\n";
      print_expr e (lvl + 1)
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
  | Not e ->
      Printf.printf "not\n";
      print_expr e (lvl + 1)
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
  | Eq (e1, e2) ->
      Printf.printf "eq\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Neq (e1, e2) ->
      Printf.printf "neq\n";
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
  | List es ->
      Printf.printf "list\n";
      List.iter (fun e -> print_expr e (lvl + 1)) es
  | At (e1, e2) ->
      Printf.printf "listat\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Tuple es ->
      Printf.printf "tuple\n";
      List.iter (fun e -> print_expr e (lvl + 1)) es
  | FnVal (tvs, p, c, _, _, _, body) ->
      Printf.printf "fnval [%s] (%s)\n"
        (tvs |> List.map Int.to_string |> String.concat " ")
        (param2s1 p);
      List.iter (fun name -> print_closure name (lvl + 1)) c;
      print_expr body (lvl + 1)
  | FnCall (fn, arg) ->
      Printf.printf "fncall\n";
      print_expr fn (lvl + 1);
      print_expr arg (lvl + 1)
  | If (e, e1, e2) ->
      Printf.printf "if\n";
      print_expr e (lvl + 1);
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Block (head, tail) ->
      Printf.printf "block\n";
      print (head, tail) (lvl + 1)

and rt2s (t : resolved_type) : string =
  match t.v with
  | RtUnit -> "()"
  | RtBase (i, ps) ->
      Printf.sprintf "%d <%s>" i (ps |> List.map rt2s |> String.concat ", ")
  | RtList t -> Printf.sprintf "%s[]" (rt2s t)
  | RtFn (t1, t2) -> Printf.sprintf "%s -> %s" (rt2s t1) (rt2s t2)
  | RtTup ts ->
      ts |> List.map rt2s |> String.concat ", " |> Printf.sprintf "(%s)"

and param2s1 (p : param) =
  match p with
  | PrmUnit -> "()"
  | PrmLeaf (i, t) -> Printf.sprintf "%d: %s" i (rt2s t)
  | PrmTuple ps ->
      ps
      |> List.map (fun t -> param2s1 t)
      |> List.fold_left (fun acc s -> acc ^ s ^ ",") ""
      |> Printf.sprintf "(%s)"

and ptrn2s1 (p : pattern) =
  match p with
  | PtrnUnit -> "()"
  | PtrnLeaf i -> Int.to_string i
  | PtrnTuple ps ->
      ps
      |> List.map (fun t -> ptrn2s1 t)
      |> List.fold_left (fun acc s -> acc ^ s ^ ",") ""
      |> Printf.sprintf "(%s)"

and print_typedef (name, tvs, t) lvl =
  Printf.printf "[%s] " (tvs |> List.map Int.to_string |> String.concat " ");
  print_string (String.make (2 * lvl) ' ');
  Printf.printf "typedef %d %s\n" name (rt2s t)

and print_closure name lvl =
  print_string (String.make (2 * lvl) ' ');
  Printf.printf "closure %d\n" name
