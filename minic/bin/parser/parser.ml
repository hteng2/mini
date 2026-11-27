open Minic_lib

type token_stream = (Token.token, Loc.range) Stream.t

let ( let* ) (m : 's -> 's * 'a) (f : 'a -> 's -> 'b) (s : 's) =
  let s, x = m s in
  f x s

let return x s = (s, x)

(* Look at the next token without consuming it. *)
let peek ts : token_stream * (Token.token, Loc.range) Stream.front =
  let front = ts () in
  ((fun () -> front), front)

(* Consume the next token. *)
let skip ts : token_stream * unit =
  match ts () with
  | Stream.Head (_, ts') -> (ts', ())
  | Stream.End span -> ((fun () -> Stream.End span), ())

let expect f e =
  let* front = peek in
  fun ts ->
    match f ts with
    | Some y -> y
    | _ ->
        let span =
          match front with
          | Stream.Head ({ span; _ }, _) -> span
          | Stream.End span -> span
        in
        raise (Errors.Expected { v = e; span })

let expect_x x =
  expect (fun ts ->
      match ts () with
      | Stream.Head ({ v; span }, ts') when v = x -> Some (ts', span)
      | _ -> None)

let expect_name e x =
  expect
    (fun ts ->
      match ts () with
      | Stream.Head ({ v = Token.Name name }, ts') -> Some (ts', name)
      | _ -> None)
    e x

(* parse_fn must recover the token stream in the fail case *)
let rec parse_mult (parse_fn : token_stream -> token_stream * 'a option) sep =
  let rec helper acc ts =
    match parse_fn ts with
    | ts1, None -> (ts1, acc)
    | ts1, Some x -> (
        match ts1 () with
        | Stream.Head ({ v; _ }, ts2) when v = sep -> helper (x :: acc) ts2
        | front ->
            let old_ts1 = fun () -> front in
            (old_ts1, x :: acc))
  in
  let* acc = helper [] in
  return (List.rev acc)

let parse_type =
  let rec head ts =
    ts
    |> let* front = peek in
       match front with
       | Stream.Head ({ v = Token.Lparen; span }, _) ->
           let* () = skip in
           let sn, start_loc, _ = span in
           let* types = parse_mult head Token.Comma in
           let* _, _, end_loc = expect_x Token.Rparen "matching )" in
           let t =
             if List.is_empty types then Ast.PtUnit else Ast.PtTup types
           in
           let* t = advance { v = t; span = (sn, start_loc, end_loc) } in
           return (Some t)
       | Stream.Head ({ v = Token.Name name; span = sn, start_loc, end_loc }, _)
         -> (
           let* () = skip in
           let* next = peek in
           match next with
           | Stream.Head ({ v = Token.Lt; _ }, _) ->
               let* () = skip in
               let* types = parse_mult head Token.Comma in
               let* sn, _, end_loc = expect_x Token.Gt "matching >" in
               let t = Ast.PtBase (name, types) in
               let* t = advance { v = t; span = (sn, start_loc, end_loc) } in
               return (Some t)
           | _ ->
               let* t =
                 advance
                   {
                     v = Ast.PtBase (name, []);
                     span = (sn, start_loc, end_loc);
                   }
               in
               return (Some t))
       | _ -> return None
  and advance (left : Ast.parsed_type) =
    let* front = peek in
    match front with
    | Stream.Head ({ v = Token.Lbrack; _ }, _) ->
        let* () = skip in
        let* _, _, end_loc = expect_x Token.Rbrack "matching ]" in
        let sn, start_loc, _ = left.span in
        advance { v = Ast.PtList left; span = (sn, start_loc, end_loc) }
    | Stream.Head ({ v = Token.To; span }, _) ->
        let* () = skip in
        let* t' =
         fun ts ->
          match head ts with
          | _, None -> raise (Errors.Expected { v = "type"; span })
          | ts, Some t' -> (ts, t')
        in
        let sn, start_loc, _ = left.span in
        let _, _, end_loc = t'.span in
        advance { v = Ast.PtFn (left, t'); span = (sn, start_loc, end_loc) }
    | _ -> return left
  in
  head

let expect_type =
  expect (fun ts ->
      match parse_type ts with ts', None -> None | ts', Some t -> Some (ts', t))

let parse_param =
  let rec helper ts =
    ts
    |> let* front = peek in
       match front with
       | Stream.Head ({ v = Token.Name name; span }, _) ->
           let* () = skip in
           let sn, start_loc, _ = span in
           let* _ = expect_x Token.Colon ":" in
           let* mt = expect_type "param type" in
           let _, _, end_loc = mt.span in
           return
             (Some
                ({ v = Ast.PrmLeaf (name, mt); span = (sn, start_loc, end_loc) }
                  : Ast.param))
       | Stream.Head ({ v = Token.Lparen; span }, _) ->
           let* () = skip in
           let sn, start_loc, _ = span in
           let* ps = parse_mult helper Token.Comma in
           let* sn, _, end_loc = expect_x Token.Rparen "matching )" in
           let v' =
             if List.length ps = 0 then Ast.PrmUnit
             else if List.length ps = 1 then (List.hd (ps : Ast.param list)).v
             else Ast.PrmTuple ps
           in
           return
             (Some ({ v = v'; span = (sn, start_loc, end_loc) } : Ast.param))
       | _ -> return None
  in
  let* front = peek in
  match front with
  | Stream.Head ({ v = Token.Lparen; _ }, _) -> helper
  | _ -> return None

let expect_param e x =
  expect
    (fun ts ->
      match parse_param ts with
      | ts', None -> None
      | ts', Some t -> Some (ts', t))
    e x

let rec parse_params ts =
  ts
  |> let* param = parse_param in
     match param with
     | None -> return []
     | Some p ->
         let* ps = parse_params in
         return (p :: ps)

let rec param2pt (p : Ast.param) : Ast.parsed_type =
  match p.v with
  | Ast.PrmUnit -> { v = Ast.PtUnit; span = p.span }
  | Ast.PrmLeaf (_, t) -> { v = t.v; span = p.span }
  | Ast.PrmTuple ps -> { v = Ast.PtTup (List.map param2pt ps); span = p.span }

let parse_typevars =
  let typevar =
    let* front = peek in
    match front with
    | Stream.Head ({ v = Token.Name n; _ }, _) ->
        let* () = skip in
        return (Some n)
    | _ -> return None
  in
  let* front = peek in
  match front with
  | Stream.Head ({ v = Token.Lbrack; _ }, _) ->
      let* () = skip in
      let* typevars = parse_mult typevar Token.Comma in
      let* _ = expect_x Token.Rbrack "matching ]" in
      return typevars
  | _ -> return []

let parse_typedef =
  let* name = expect_name "name" in
  let* tvs = parse_typevars in
  let* t = expect_type "type" in
  return (name, tvs, t)

let rec parse_pattern ts =
  ts
  |> let* front = peek in
     match front with
     | Stream.Head ({ v = Token.Name name; _ }, _) ->
         let* () = skip in
         return (Some (Ast.PtrnLeaf name))
     | Stream.Head ({ v = Token.Lparen; _ }, _) ->
         let* () = skip in
         let* ps = parse_mult parse_pattern Token.Comma in
         let* _ = expect_x Token.Rparen "matching )" in
         let v' =
           if List.length ps = 0 then Ast.PtrnUnit
           else if List.length ps = 1 then List.hd ps
           else Ast.PtrnTuple ps
         in
         return (Some v')
     | _ -> return None

let prefix_bp = 13

let is_prefix op =
  match op with Token.Sub | Token.Add | Token.Not -> true | _ -> false

let prefix_combine ({ v = op; span = sn, start_loc, _ } : Token.token)
    ({ span = sn, _, end_loc } as r : Ast.expr) =
  let v =
    match op with
    | Token.Sub -> Some (Ast.Neg r)
    | Token.Add -> Some (Ast.Pos r)
    | Token.Not -> Some (Ast.Not r)
    | _ -> None
  in
  Option.bind v (fun v ->
      Some ({ v; span = (sn, start_loc, end_loc) } : Ast.expr))

let bp op =
  match op with
  | Token.Or -> Some (1, 2)
  | Token.Xor -> Some (3, 4)
  | Token.And -> Some (5, 6)
  | Token.Eq | Token.Gt | Token.Lt | Token.Neq | Token.Ge | Token.Le ->
      Some (7, 8)
  | Token.Add | Token.Sub -> Some (9, 10)
  | Token.Mul | Token.Div | Token.Mod -> Some (11, 12)
  | _ -> None

let combine ({ v = _; span = sn, start_loc, _ } as l : Ast.expr)
    ({ v = op } : Token.token)
    ({ v = _; span = sn, _, end_loc } as r : Ast.expr) =
  let v =
    match op with
    | Token.Or -> Some (Ast.Or (l, r))
    | Token.Xor -> Some (Ast.Xor (l, r))
    | Token.And -> Some (Ast.And (l, r))
    | Token.Eq -> Some (Ast.Eq (l, r))
    | Token.Gt -> Some (Ast.Gt (l, r))
    | Token.Lt -> Some (Ast.Lt (l, r))
    | Token.Neq -> Some (Ast.Neq (l, r))
    | Token.Ge -> Some (Ast.Ge (l, r))
    | Token.Le -> Some (Ast.Le (l, r))
    | Token.Add -> Some (Ast.Add (l, r))
    | Token.Sub -> Some (Ast.Sub (l, r))
    | Token.Mul -> Some (Ast.Mul (l, r))
    | Token.Div -> Some (Ast.Div (l, r))
    | Token.Mod -> Some (Ast.Mod (l, r))
    | _ -> None
  in
  Option.bind v (fun v ->
      Some ({ v; span = (sn, start_loc, end_loc) } : Ast.expr))

let rec expect_expr min_bp =
  expect (fun ts ->
      match parse_expr min_bp ts with
      | ts', Some expr -> Some (ts', expr)
      | _ -> None)

and parse_expr =
  let rec head min_bp =
    let* front = peek in
    match front with
    | Stream.End _ -> return None
    | Stream.Head (({ v; span } as token), _) -> (
        match v with
        | Token.Int n ->
            let* () = skip in
            let* expr = advance min_bp { v = Ast.Int n; span } in
            return (Some expr)
        | Token.Float n ->
            let* () = skip in
            let* expr = advance min_bp { v = Ast.Float n; span } in
            return (Some expr)
        | Token.Char c ->
            let* () = skip in
            let* expr = advance min_bp { v = Ast.Char c; span } in
            return (Some expr)
        | Token.Str s ->
            let* () = skip in
            let* expr = advance min_bp { v = Ast.Str s; span } in
            return (Some expr)
        | Token.Name n ->
            let* () = skip in
            let* expr = advance min_bp { v = Ast.Name n; span } in
            return (Some expr)
        | Token.True ->
            let* () = skip in
            let* expr = advance min_bp { v = Ast.True; span } in
            return (Some expr)
        | Token.False ->
            let* () = skip in
            let* expr = advance min_bp { v = Ast.False; span } in
            return (Some expr)
        | Token.Lparen ->
            let* () = skip in
            let* (es : Ast.expr list) = parse_mult (parse_expr 0) Token.Comma in
            let* _, _, end_loc = expect_x Token.Rparen "matching )" in
            let sn, start_loc, _ = span in
            let e =
              if List.length es = 0 then Ast.Void
              else if List.length es = 1 then (List.hd es).v
              else Ast.Tuple es
            in
            let* expr =
              advance min_bp { v = e; span = (sn, start_loc, end_loc) }
            in
            return (Some expr)
        | Token.Lbrack ->
            let* () = skip in
            let* (es : Ast.expr list) = parse_mult (parse_expr 0) Token.Comma in
            let* _, _, end_loc = expect_x Token.Rbrack "closing bracket" in
            let sn, start_loc, _ = span in
            let* expr =
              advance min_bp
                { v = Ast.List es; span = (sn, start_loc, end_loc) }
            in
            return (Some expr)
        | Token.Fn ->
            let* () = skip in
            let* typevars = parse_typevars in
            let* param = expect_param "parameters" in
            let* _ = expect_x Token.Colon ":" in
            let* rett = expect_type "result type spec" in
            let* body = expect_expr 0 "body" in
            let sn, start_loc, _ = span in
            let _, _, end_loc = body.span in
            let* expr' =
              advance min_bp
                {
                  v = Ast.FnVal (typevars, param, rett, body);
                  span = (sn, start_loc, end_loc);
                }
            in
            return (Some expr')
        | Token.Let -> (
            let* () = skip in
            let _, start_loc, _ = span in
            let* ptrn = parse_pattern in
            match ptrn with
            | None -> raise (Errors.Expected { v = "pattern"; span })
            | Some ptrn ->
                let* _ = expect_x Token.Eq "=" in
                let* expr = expect_expr 0 "expression" in
                let sn, _, end_loc = expr.span in
                let* expr =
                  advance min_bp
                    {
                      v = Ast.Let (ptrn, expr);
                      span = (sn, start_loc, end_loc);
                    }
                in
                return (Some expr))
        | Token.Fun ->
            let* () = skip in
            let* name = expect_name "name" in
            let* typevars = parse_typevars in
            let* params = parse_params in
            let* _ = expect_x Token.Colon ":" in
            let* rett = expect_type "result type spec" in
            let* body = expect_expr 0 "body" in
            let sn, start_loc, _ = span in
            let _, _, end_loc = body.span in
            let span = (sn, start_loc, end_loc) in
            let expr =
              let p, ps' =
                match params with
                | [] -> (({ v = Ast.PrmUnit; span } : Ast.param), [])
                | p :: ps' -> (p, ps')
              in
              let rec helper ps =
                match ps with
                | [] -> (body, rett)
                | p :: ps' ->
                    let e, t = helper ps' in
                    ( { v = Ast.FnVal ([], p, t, e); span },
                      { v = Ast.PtFn (param2pt p, t); span } )
              in
              let e, t = helper ps' in
              ({ v = Ast.Fun (name, typevars, p, t, e); span } : Ast.expr)
            in
            let* expr' = advance min_bp expr in
            return (Some expr')
        | Token.If ->
            let* () = skip in
            let _, start_loc, _ = span in
            let* _ = expect_x Token.Lparen "condition" in
            let* expr = expect_expr 0 "expression" in
            let* _ = expect_x Token.Rparen "matching )" in
            let* body = expect_expr 0 "expression" in
            let* _ = expect_x Token.Else "else" in
            let* body2 = expect_expr 0 "expression" in
            let sn, _, end_loc = body2.span in
            let* expr =
              advance min_bp
                {
                  v = Ast.If (expr, body, body2);
                  span = (sn, start_loc, end_loc);
                }
            in
            return (Some expr)
        | Token.Lbrace ->
            let* () = skip in
            let _, start_loc, _ = span in
            let* head, tail = parse_expr_seq span in
            let* sn, _, end_loc = expect_x Token.Rbrace "'}'" in
            let* expr =
              advance min_bp
                { v = Ast.Block (head, tail); span = (sn, start_loc, end_loc) }
            in
            return (Some expr)
        | v when is_prefix v -> (
            let* () = skip in
            let* inner = expect_expr prefix_bp "following expression" in
            match prefix_combine token inner with
            | None -> assert false
            | Some inner' ->
                let* expr = advance min_bp inner' in
                return (Some expr))
        | _ -> return None)
  and advance min_bp (left : Ast.expr) =
    let* front = peek in
    match front with
    | Stream.End _ -> return left
    | Stream.Head ({ v = Token.Lbrack; _ }, _) ->
        let* () = skip in
        let* inner = expect_expr 0 "following expression" in
        let* _, _, end_loc = expect_x Token.Rbrack "matching ]" in
        let sn, start_loc, _ = left.span in
        advance min_bp
          { v = Ast.At (left, inner); span = (sn, start_loc, end_loc) }
    | Stream.Head (({ v; _ } as token), _) -> (
        match bp v with
        | Some (l, r) -> (
            if min_bp >= l then return left
            else
              let* () = skip in
              let* right = expect_expr r "right expression" in
              match combine left token right with
              | None -> assert false
              | Some left' -> advance min_bp left')
        | _ ->
            if min_bp < prefix_bp then
              let* expr = parse_expr prefix_bp in
              match expr with
              | None -> return left
              | Some expr ->
                  let sn, start_loc, _ = left.span in
                  let _, _, end_loc = expr.span in
                  advance min_bp
                    {
                      v = Ast.FnCall (left, expr);
                      span = (sn, start_loc, end_loc);
                    }
            else return left)
  in
  head

and parse_expr_seq span =
  let head = Queue.create () in
  let rec helper span =
    let* front = peek in
    match front with
    | Stream.Head ({ v = Token.Type; span }, _) ->
        let* () = skip in
        let* td = parse_typedef in
        let* _ = expect_x Token.Semicolon ";" in
        Queue.add (Ast.Typedef td) head;
        helper span
    | _ -> (
        let* expr = parse_expr 0 in
        match expr with
        | None ->
            let span =
              match front with
              | Stream.Head ({ span; _ }, _) -> span
              | Stream.End span -> span
            in
            raise (Errors.Expected { v = "expression"; span })
        | Some expr -> (
            let* next = peek in
            match next with
            | Stream.Head ({ v = Token.Semicolon; _ }, _) ->
                let* () = skip in
                Queue.add (Ast.Expr expr) head;
                helper span
            | _ -> return expr))
  in
  let* tail = helper span in
  return (head, tail)

let parse ts sn =
  try
    let _, (head, tail) =
      ts
      |> let* head, tail = parse_expr_seq (sn, (0, 0), (0, 0)) in
         let* front = peek in
         match front with
         | Stream.End _ -> return (head, tail)
         | Stream.Head ({ span }, _) ->
             raise (Errors.Unexpected { v = "token"; span })
    in
    (head, tail)
  with
  | Errors.Expected { v; span = sn, (a, b), (c, d) } ->
      Printf.printf "error: %s %d:%d-%d:%d - expected %s\n" sn a b c d v;
      exit 1
  | Errors.Unexpected { v; span = sn, (a, b), (c, d) } ->
      Printf.printf "error: %s %d:%d-%d:%d - unexpected %s\n" sn a b c d v;
      exit 1
