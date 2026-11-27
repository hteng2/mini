type t =
  (* values *)
  | Int of int
  | Float of float
  | Str of string
  | Char of char
  | Name of string
  | True
  | False
  (* structures *)
  | Lparen
  | Rparen
  | Lbrack
  | Rbrack
  | Lbrace
  | Rbrace
  | Comma
  | Semicolon
  | Colon
  (* types *)
  | To
  (* ordered comparison *)
  | Eq
  | Neq
  | Gt
  | Ge
  | Lt
  | Le
  (* arithmetic *)
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  (* logic *)
  | And
  | Or
  | Not
  | Xor
  (* keywords *)
  | Let
  | Fun
  | If
  | Else
  | Fn
  | Type

type token = t Loc.spanned

let t2s t =
  match t with
  | Int n -> Printf.sprintf "Int %d\t" n
  | Float n -> Printf.sprintf "Float %f\t" n
  | Char c -> Printf.sprintf "Char %c\t" c
  | Str s -> Printf.sprintf "Str %s\t" s
  | Name n -> Printf.sprintf "Name %s\t" n
  | True -> "True\t"
  | False -> "False\t"
  | Lparen -> "Lparen\t"
  | Rparen -> "Rparen\t"
  | Lbrack -> "Lbrack\t"
  | Rbrack -> "Rbrack\t"
  | Lbrace -> "Lbrace\t"
  | Rbrace -> "Rbrace\t"
  | Comma -> "Comma\t"
  | Semicolon -> "Semicolon\t"
  | Colon -> "Colon\t"
  | To -> "To\t"
  | Eq -> "Eq\t"
  | Neq -> "Neq\t"
  | Gt -> "Gt\t"
  | Ge -> "Ge\t"
  | Lt -> "Lt\t"
  | Le -> "Le\t"
  | Add -> "Add\t"
  | Sub -> "Sub\t"
  | Mul -> "Mul\t"
  | Div -> "Div\t"
  | Mod -> "Mod\t"
  | And -> "And\t"
  | Or -> "Or\t"
  | Not -> "Not\t"
  | Xor -> "Xor\t"
  | Let -> "Let\t"
  | If -> "If\t"
  | Else -> "Else\t"
  | Fn -> "Fn\t"
  | Fun -> "Fun\t"
  | Type -> "Type\t"

let rec print (ts : (token, Loc.range) Stream.t) =
  match ts () with
  | Stream.End e -> fun () -> Stream.End e
  | Stream.Head (({ v; span = _, (sr, sc), (er, ec) } as token : token), ts') ->
      Printf.printf "%s %d:%d-%d:%d\n" (t2s v) sr sc er ec;
      let ts'' = print ts' in
      fun () -> Stream.Head (token, ts'')
