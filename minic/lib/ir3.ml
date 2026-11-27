type ir3 =
  (* atoms *)
  | Int of int
  | Float of float
  | Char of char
  | Name of int
  | Bool of bool
  | Void
  | Pop
  (* arith *)
  (* int *)
  | INeg
  | IAdd
  | ISub
  | IMul
  | IDiv
  | IMod
  (* float *)
  | FNeg
  | FAdd
  | FSub
  | FMul
  | FDiv
  (* logic *)
  | Not
  | And
  | Or
  | Xor
  (* comp *)
  (* int *)
  | IEq
  | INeq
  | IGt
  | IGe
  | ILt
  | ILe
  (* float *)
  | FGt
  | FLt
  (* char *)
  | CEq
  | CNeq
  | CGt
  | CGe
  | CLt
  | CLe
  (* bool *)
  | BEq
  (* lists *)
  | List of int
  | At
  (* tuples *)
  | Tuple of int
  | Destruct
  (* function *)
  (* closure captures, sym count, body size *)
  | FnVal of int array * int * int
  | FnCall
  | FnTailCall
  (* decs *)
  | Let of int
  (* skip if true *)
  | If
  | Jmp of int
  | JmpBck

type program = ir3 Array.t * int

let print (ds : ir3 Array.t) =
  Array.iteri
    (fun i instr ->
      Printf.printf "%-5d| " i;
      match instr with
      | Int n -> Printf.printf "int %d\n" n
      | Float n -> Printf.printf "float %f\n" n
      | Char c -> Printf.printf "char %c\n" c
      | Name n -> Printf.printf "name %d\n" n
      | Bool b -> Printf.printf "bool %b\n" b
      | Void -> Printf.printf "void\n"
      | Pop -> Printf.printf "pop\n"
      | INeg -> Printf.printf "ineg\n"
      | IAdd -> Printf.printf "iadd\n"
      | ISub -> Printf.printf "isub\n"
      | IMul -> Printf.printf "imul\n"
      | IDiv -> Printf.printf "idiv\n"
      | IMod -> Printf.printf "imod\n"
      | FNeg -> Printf.printf "fneg\n"
      | FAdd -> Printf.printf "fadd\n"
      | FSub -> Printf.printf "fsub\n"
      | FMul -> Printf.printf "fmul\n"
      | FDiv -> Printf.printf "fdiv\n"
      | Not -> Printf.printf "not\n"
      | And -> Printf.printf "and\n"
      | Or -> Printf.printf "or\n"
      | Xor -> Printf.printf "xor\n"
      | IEq -> Printf.printf "ieq\n"
      | INeq -> Printf.printf "ineq\n"
      | IGt -> Printf.printf "igt\n"
      | IGe -> Printf.printf "ige\n"
      | ILt -> Printf.printf "ilt\n"
      | ILe -> Printf.printf "ile\n"
      | FGt -> Printf.printf "fgt\n"
      | FLt -> Printf.printf "flt\n"
      | CEq -> Printf.printf "ceq\n"
      | CNeq -> Printf.printf "cneq\n"
      | CGt -> Printf.printf "cgt\n"
      | CGe -> Printf.printf "cge\n"
      | CLt -> Printf.printf "clt\n"
      | CLe -> Printf.printf "cle\n"
      | BEq -> Printf.printf "beq\n"
      | List n -> Printf.printf "list %d\n" n
      | At -> Printf.printf "at\n"
      | Tuple n -> Printf.printf "tuple %d\n" n
      | Destruct -> Printf.printf "destruct \n"
      | FnVal (c, symcnt, len) ->
          Printf.printf "fnval body=%d caps=[" len;
          Array.iter (fun name -> Printf.printf "%d " name) c;
          Printf.printf "]\n"
      | FnCall -> Printf.printf "fncall\n"
      | FnTailCall -> Printf.printf "fntailcall\n"
      | Let n -> Printf.printf "let %d\n" n
      | If -> Printf.printf "if\n"
      | Jmp n -> Printf.printf "jmp %d\n" n
      | JmpBck -> Printf.printf "jmpbck\n")
    ds
