(* IR-2 - Typed SSA form *)
type pattern = PtrnUnit | PtrnLeaf of int | PtrnTuple of pattern list

type e =
  (* atoms *)
  | Int of int
  | Float of float
  | Char of char
  | Name of int
  | Bool of bool
  | Void
  (* arith *)
  (* int *)
  | INeg of expr
  | IAdd of expr * expr
  | ISub of expr * expr
  | IMul of expr * expr
  | IDiv of expr * expr
  | IMod of expr * expr
  (* float *)
  | FNeg of expr
  | FAdd of expr * expr
  | FSub of expr * expr
  | FMul of expr * expr
  | FDiv of expr * expr
  (* logic *)
  | Not of expr
  | And of expr * expr
  | Or of expr * expr
  | Xor of expr * expr
  (* comp *)
  (* int *)
  | IEq of expr * expr
  | INeq of expr * expr
  | IGt of expr * expr
  | IGe of expr * expr
  | ILt of expr * expr
  | ILe of expr * expr
  (* float *)
  | FGt of expr * expr
  | FLt of expr * expr
  (* char *)
  | CEq of expr * expr
  | CNeq of expr * expr
  | CGt of expr * expr
  | CGe of expr * expr
  | CLt of expr * expr
  | CLe of expr * expr
  (* bool *)
  | BEq of expr * expr
  (* lists *)
  | List of expr array
  | At of expr * expr
  (* tuple *)
  | Tuple of expr list
  (* function *)
  (* closure, symcnt, body *)
  | FnVal of pattern * int list * int * expr
  | FnCall of expr * expr
  | FnTailCall of expr * expr
  (* decs *)
  | If of expr * expr * expr
  (* closure captures, body *)
  | Block of stmt Array.t * expr
  (* etc *)
  | Do of expr
  | Noop

and expr = e Loc.spanned
and stmt = Let of pattern * expr | Expr of expr

type program = (stmt Array.t * expr) * int

let rec print ((head, tail) : stmt Array.t * expr) lvl =
  Array.iter
    (fun stmt ->
      match stmt with
      | Let (p, e) ->
          print_string (String.make (2 * lvl) ' ');
          Printf.printf "let %s\n" (ptrn2s p);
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
  | Name n -> Printf.printf "name %d\n" n
  | Bool b -> Printf.printf "%s\n" (if b then "true" else "false")
  | Void -> Printf.printf "void\n"
  | INeg e ->
      Printf.printf "ineg\n";
      print_expr e (lvl + 1)
  | IAdd (e1, e2) ->
      Printf.printf "iadd\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | ISub (e1, e2) ->
      Printf.printf "isub\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | IMul (e1, e2) ->
      Printf.printf "imul\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | IDiv (e1, e2) ->
      Printf.printf "idiv\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | IMod (e1, e2) ->
      Printf.printf "imod\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | FNeg e ->
      Printf.printf "fneg\n";
      print_expr e (lvl + 1)
  | FAdd (e1, e2) ->
      Printf.printf "fadd\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | FSub (e1, e2) ->
      Printf.printf "fsub\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | FMul (e1, e2) ->
      Printf.printf "fmul\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | FDiv (e1, e2) ->
      Printf.printf "fdiv\n";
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
  | IEq (e1, e2) ->
      Printf.printf "ieq\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | INeq (e1, e2) ->
      Printf.printf "ineq\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | IGt (e1, e2) ->
      Printf.printf "igt\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | IGe (e1, e2) ->
      Printf.printf "ige\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | ILt (e1, e2) ->
      Printf.printf "ilt\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | ILe (e1, e2) ->
      Printf.printf "ile\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | FGt (e1, e2) ->
      Printf.printf "fgt\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | FLt (e1, e2) ->
      Printf.printf "flt\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | CEq (e1, e2) ->
      Printf.printf "ceq\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | CNeq (e1, e2) ->
      Printf.printf "cneq\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | CGt (e1, e2) ->
      Printf.printf "cgt\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | CGe (e1, e2) ->
      Printf.printf "cge\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | CLt (e1, e2) ->
      Printf.printf "clt\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | CLe (e1, e2) ->
      Printf.printf "cle\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | BEq (e1, e2) ->
      Printf.printf "beq\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | List es ->
      Printf.printf "list\n";
      Array.iter (fun e -> print_expr e (lvl + 1)) es
  | At (e1, e2) ->
      Printf.printf "listat\n";
      print_expr e1 (lvl + 1);
      print_expr e2 (lvl + 1)
  | Tuple es ->
      Printf.printf "tuple\n";
      List.iter (fun e -> print_expr e (lvl + 1)) es
  | FnVal (p, c, symcnt, body) ->
      Printf.printf "fnval (%s)\n" (ptrn2s p);
      List.iter (fun name -> print_closure name (lvl + 1)) c;
      print_expr body (lvl + 1)
  | FnCall (fn, arg) ->
      Printf.printf "fncall\n";
      print_expr fn (lvl + 1);
      print_expr arg (lvl + 1)
  | FnTailCall (fn, arg) ->
      Printf.printf "fntailcall\n";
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
  | Do e ->
      Printf.printf "do\n";
      print_expr e (lvl + 1)
  | Noop -> Printf.printf "noop\n"

and print_param name lvl =
  print_string (String.make (2 * lvl) ' ');
  Printf.printf "param %d\n" name

and print_closure name lvl =
  print_string (String.make (2 * lvl) ' ');
  Printf.printf "closure %d\n" name

and ptrn2s p =
  match p with
  | PtrnUnit -> "()"
  | PtrnLeaf i -> Int.to_string i
  | PtrnTuple ps ->
      ps
      |> List.map (fun t -> ptrn2s t)
      |> List.fold_left (fun acc s -> acc ^ s ^ ",") ""
      |> Printf.sprintf "(%s)"
