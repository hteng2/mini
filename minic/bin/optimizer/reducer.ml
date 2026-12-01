open Minic_lib

type value = Int of int | Float of float | Char of char | Bool of bool | Void

let lookup (scopes : (int, value) Hashtbl.t list) (name : int) : value option =
  let rec helper = function
    | [] -> None
    | scope :: rest -> (
        match Hashtbl.find_opt scope name with
        | Some value -> Some value
        | None -> helper rest)
  in
  helper scopes

let value_of_expr (e : Ir2.expr) : value option =
  match e.v with
  | Ir2.Int n -> Some (Int n)
  | Ir2.Float f -> Some (Float f)
  | Ir2.Char c -> Some (Char c)
  | Ir2.Bool b -> Some (Bool b)
  | Ir2.Void -> Some Void
  | _ -> None

let expr_of_value (value : value) : Ir2.e =
  match value with
  | Int n -> Ir2.Int n
  | Float f -> Ir2.Float f
  | Char c -> Ir2.Char c
  | Bool b -> Ir2.Bool b
  | Void -> Ir2.Void

type ctx = {
  exprtail : bool;
  fntail : bool;
  consts : (int, value) Hashtbl.t list;
}

let rec reduce (ir : Ir2.expr) ctx : bool * Ir2.expr =
  let pure, (ir' : Ir2.expr) =
    match ir.v with
    | Ir2.Int _ | Ir2.Float _ | Ir2.Char _ | Ir2.Bool _ | Ir2.Void -> (true, ir)
    | Ir2.Name name -> (
        match lookup ctx.consts name with
        | Some value -> (true, { ir with v = expr_of_value value })
        | None -> (false, ir))
    | Ir2.INeg e -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure, e' = reduce e ctx' in
        if not pure then (false, ir)
        else
          match e'.v with
          | Ir2.Int n -> (true, { e' with v = Ir2.Int (-n) })
          | _ -> assert false)
    | Ir2.IAdd (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.IAdd (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 -> (true, { ir with v = Ir2.Int (n1 + n2) })
          | _ -> assert false)
    | Ir2.ISub (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.ISub (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 -> (true, { ir with v = Ir2.Int (n1 - n2) })
          | _ -> assert false)
    | Ir2.IMul (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.IMul (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 -> (true, { ir with v = Ir2.Int (n1 * n2) })
          | _ -> assert false)
    | Ir2.IDiv (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.IDiv (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 ->
              if n2 <> 0 then (true, { ir with v = Ir2.Int (n1 / n2) })
              else (false, { ir with v = Ir2.IDiv (e1', e2') })
          | _ -> assert false)
    | Ir2.IMod (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.IMod (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 ->
              if n2 <> 0 then (true, { ir with v = Ir2.Int (n1 mod n2) })
              else (false, { ir with v = Ir2.IMod (e1', e2') })
          | _ -> assert false)
    | Ir2.FNeg e -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure, e' = reduce e ctx' in
        if not pure then (false, ir)
        else
          match e'.v with
          | Ir2.Float n -> (true, { e' with v = Ir2.Float (-.n) })
          | _ -> assert false)
    | Ir2.FAdd (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.FAdd (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Float n1, Ir2.Float n2 ->
              (true, { ir with v = Ir2.Float (Float.add n1 n2) })
          | _ -> assert false)
    | Ir2.FSub (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.FSub (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Float n1, Ir2.Float n2 ->
              (true, { ir with v = Ir2.Float (Float.sub n1 n2) })
          | _ -> assert false)
    | Ir2.FMul (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.FMul (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Float n1, Ir2.Float n2 ->
              (true, { ir with v = Ir2.Float (Float.mul n1 n2) })
          | _ -> assert false)
    | Ir2.FDiv (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.FDiv (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Float n1, Ir2.Float n2 ->
              (true, { ir with v = Ir2.Float (Float.div n1 n2) })
          | _ -> assert false)
    | Ir2.Not e -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure, e' = reduce e ctx' in
        if not pure then (false, { ir with v = Ir2.Not e' })
        else
          match e'.v with
          | Ir2.Bool b -> (true, { e' with v = Ir2.Bool (not b) })
          | _ -> assert false)
    | Ir2.And (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.And (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Bool b1, Ir2.Bool b2 ->
              (true, { ir with v = Ir2.Bool (b1 && b2) })
          | _ -> assert false)
    | Ir2.Or (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.Or (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Bool b1, Ir2.Bool b2 ->
              (true, { ir with v = Ir2.Bool (b1 || b2) })
          | _ -> assert false)
    | Ir2.Xor (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.Xor (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Bool b1, Ir2.Bool b2 ->
              (true, { ir with v = Ir2.Bool (b1 <> b2) })
          | _ -> assert false)
    | Ir2.IEq (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.IEq (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 -> (true, { ir with v = Ir2.Bool (n1 = n2) })
          | _ -> assert false)
    | Ir2.CEq (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.CEq (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Char c1, Ir2.Char c2 ->
              (true, { ir with v = Ir2.Bool (c1 = c2) })
          | _ -> assert false)
    | Ir2.BEq (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.BEq (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Bool b1, Ir2.Bool b2 ->
              (true, { ir with v = Ir2.Bool (b1 = b2) })
          | _ -> assert false)
    | Ir2.INeq (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.INeq (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 -> (true, { ir with v = Ir2.Bool (n1 <> n2) })
          | _ -> assert false)
    | Ir2.CNeq (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.CNeq (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Char c1, Ir2.Char c2 ->
              (true, { ir with v = Ir2.Bool (c1 <> c2) })
          | _ -> assert false)
    | Ir2.IGt (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.IGt (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 -> (true, { ir with v = Ir2.Bool (n1 > n2) })
          | _ -> assert false)
    | Ir2.FGt (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.FGt (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Float f1, Ir2.Float f2 ->
              (true, { ir with v = Ir2.Bool (f1 > f2) })
          | _ -> assert false)
    | Ir2.CGt (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.CGt (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Char c1, Ir2.Char c2 ->
              (true, { ir with v = Ir2.Bool (c1 > c2) })
          | _ -> assert false)
    | Ir2.IGe (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.IGe (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 -> (true, { ir with v = Ir2.Bool (n1 >= n2) })
          | _ -> assert false)
    | Ir2.CGe (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.CGe (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Char c1, Ir2.Char c2 ->
              (true, { ir with v = Ir2.Bool (c1 >= c2) })
          | _ -> assert false)
    | Ir2.ILt (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.ILt (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 -> (true, { ir with v = Ir2.Bool (n1 < n2) })
          | _ -> assert false)
    | Ir2.FLt (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.FLt (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Float f1, Ir2.Float f2 ->
              (true, { ir with v = Ir2.Bool (f1 < f2) })
          | _ -> assert false)
    | Ir2.CLt (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.CLt (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Char c1, Ir2.Char c2 ->
              (true, { ir with v = Ir2.Bool (c1 < c2) })
          | _ -> assert false)
    | Ir2.ILe (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.ILe (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Int n1, Ir2.Int n2 -> (true, { ir with v = Ir2.Bool (n1 <= n2) })
          | _ -> assert false)
    | Ir2.CLe (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.CLe (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.Char c1, Ir2.Char c2 ->
              (true, { ir with v = Ir2.Bool (c1 <= c2) })
          | _ -> assert false)
    | Ir2.List es ->
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let es' = Array.map (fun e -> reduce e ctx') es in
        let pure = Array.for_all fst es' in
        let es'' = Array.map snd es' in
        (pure, { ir with v = Ir2.List es'' })
    | Ir2.At (e1, e2) -> (
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 ctx' in
        let pure2, e2' = reduce e2 ctx' in
        if (not pure1) || not pure2 then
          (false, { ir with v = Ir2.At (e1', e2') })
        else
          match (e1'.v, e2'.v) with
          | Ir2.List l, Ir2.Int i when i >= 0 && i < Array.length l ->
              (true, { ir with v = l.(i).v })
          | _ -> (false, { ir with v = Ir2.At (e1', e2') }))
    | Ir2.Tuple es ->
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let es' = List.map (fun e -> reduce e ctx') es in
        let pure = List.for_all fst es' in
        let es'' = List.map snd es' in
        (pure, { ir with v = Ir2.Tuple es'' })
    | Ir2.FnVal (p, closure, symcnt, body) ->
        let ctx' =
          {
            exprtail = true;
            fntail = true;
            consts = Hashtbl.create 0 :: ctx.consts;
          }
        in
        let pure, body' = reduce body ctx' in
        (pure, { ir with v = Ir2.FnVal (p, closure, symcnt, body') })
    | Ir2.FnCall (fn, arg) ->
        let ctx' = { ctx with exprtail = true; fntail = false } in
        let pure1, fn' = reduce fn ctx' in
        let pure2, arg' = reduce arg ctx' in
        if ctx.fntail then (false, { ir with v = Ir2.FnTailCall (fn', arg') })
        else (pure1 && pure2, { ir with v = Ir2.FnCall (fn', arg') })
    | Ir2.FnTailCall (e1, es) -> assert false
    | Ir2.If (e1, e2, e3) ->
        let cond_ctx = { ctx with exprtail = true; fntail = false } in
        let pure1, e1' = reduce e1 cond_ctx in
        let branch_ctx () =
          {
            exprtail = true;
            fntail = ctx.fntail;
            consts = Hashtbl.create 0 :: ctx.consts;
          }
        in
        let pure2, e2' = reduce e2 (branch_ctx ()) in
        let pure3, e3' = reduce e3 (branch_ctx ()) in
        if pure1 then
          match e1'.v with
          | Ir2.Bool b ->
              ( (if b then pure2 else pure3),
                { (if b then e2' else e3') with span = ir.span } )
          | _ -> (false, { ir with v = Ir2.If (e1', e2', e3') })
        else (false, { ir with v = Ir2.If (e1', e2', e3') })
    | Ir2.Block (head, tail) ->
        let pure, (head', tail') =
          reduce_seq (head, tail) (Hashtbl.create 0 :: ctx.consts) ctx.fntail
        in
        (pure, { ir with v = Ir2.Block (head', tail') })
    | Ir2.Do e ->
        let pure, e' = reduce e ctx in
        (pure, { ir with v = Ir2.Do e' })
    | Ir2.Noop -> assert false
  in
  match (ctx.exprtail, pure) with
  | false, true -> (pure, { ir' with v = Ir2.Noop })
  | _, _ -> (pure, ir')

and reduce_stmt (stmt : Ir2.stmt) ctx : bool * Ir2.stmt option =
  match stmt with
  | Ir2.Let (s, e) ->
      let ctx' = { ctx with exprtail = true; fntail = false } in
      let pure, e' = reduce e ctx' in
      (match (s, pure, value_of_expr e') with
      | Ir2.PtrnLeaf name, true, Some value ->
          Hashtbl.replace (List.hd ctx.consts) name value
      | _ -> ());
      (false, Some (Ir2.Let (s, e')))
  | Ir2.Expr e ->
      let ctx' = { ctx with exprtail = false; fntail = false } in
      let pure, e' = reduce e ctx' in
      if pure then (true, None) else (false, Some (Ir2.Expr e'))

and reduce_stmts (ss : Ir2.stmt Array.t) consts : bool * Ir2.stmt Array.t =
  let results =
    Array.to_list ss
    |> List.map (fun stmt ->
        reduce_stmt stmt { exprtail = false; fntail = false; consts })
  in
  let pure = List.for_all fst results in
  let ss' = List.filter_map snd results |> Array.of_list in
  (pure, ss')

and reduce_seq (head, tail) consts fntail =
  let head_pure, head' = reduce_stmts head consts in
  let tail_pure, tail' = reduce tail { exprtail = true; fntail; consts } in
  (head_pure && tail_pure, (head', tail'))

let run (head, tail) =
  let _, (head', tail') = reduce_seq (head, tail) [ Hashtbl.create 0 ] false in
  (head', tail')
