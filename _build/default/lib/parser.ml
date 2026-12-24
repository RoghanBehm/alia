open Token

exception ParseError of string

type binop = Add | Sub | Div | Mul | Gt | Gte | Lt | Lte

type uop = Not | Neg

type expr =
  | EInt of int
  | EVar of string
  | ELet of string * expr * expr
  | EFun of func * expr
  | EBinOp of binop * expr * expr
  | EUOp of uop * expr
  | EIf of {cond: expr; then_: expr; else_: expr}
  | EUnit

and func = {name: string; (*params: string list;*) body: expr}

let expect tok = function
  | t :: xs when t = tok ->
      xs
  | t :: _ ->
      raise
        (ParseError
           ("Expected " ^ string_of_token tok ^ ", got " ^ string_of_token t) )
  | [] ->
      raise (ParseError ("Expected " ^ string_of_token tok ^ ", got EOF"))

let rec parse_atom = function
  | INT i :: xs ->
      (EInt i, xs)
  | IDENT s :: xs ->
      (EVar s, xs)
  | LPAREN :: xs -> (
      let e, rest = parse_expr xs in
      match rest with
      | RPAREN :: rest' ->
          (e, rest')
      | _ ->
          raise (ParseError "Expected ')'") )
  | FUN :: r ->
      let name, r = parse_ident r in
      let body, r = parse_expr r in
      let rest, r = parse_expr r in
      (EFun ({name; body}, rest), r)
  | _ ->
      raise (ParseError "Expected expression")

and parse_unary = function
  | BANG :: xs ->
      let e, rest = parse_unary xs in
      (EUOp (Not, e), rest)
  | MINUS :: xs ->
      let e, rest = parse_unary xs in
      (EUOp (Neg, e), rest)
  | xs ->
      parse_atom xs

and parse_mul xs =
  let l, rest = parse_unary xs in
  let rec repeat acc = function
    | STAR :: r ->
        let right, r' = parse_unary r in
        repeat (EBinOp (Mul, acc, right)) r'
    | SLASH :: r ->
        let right, r' = parse_unary r in
        repeat (EBinOp (Div, acc, right)) r'
    | r ->
        (acc, r)
  in
  repeat l rest

and parse_add xs =
  let l, rest = parse_mul xs in
  let rec repeat acc = function
    | PLUS :: r ->
        let right, r' = parse_mul r in
        repeat (EBinOp (Add, acc, right)) r'
    | MINUS :: r ->
        let right, r' = parse_mul r in
        repeat (EBinOp (Sub, acc, right)) r'
    | r ->
        (acc, r)
  in
  repeat l rest

and parse_relop xs =
  let l, rest = parse_add xs in
  match rest with
  | LT :: r ->
      let right, r' = parse_add r in
      (EBinOp (Lt, l, right), r')
  | LTE :: r ->
      let right, r' = parse_add r in
      (EBinOp (Lte, l, right), r')
  | GT :: r ->
      let right, r' = parse_add r in
      (EBinOp (Gt, l, right), r')
  | GTE :: r ->
      let right, r' = parse_add r in
      (EBinOp (Gte, l, right), r')
  | _ ->
      (l, rest)

and parse_if = function
  | IF :: r ->
      let cond, r = parse_expr r in
      let r = expect THEN r in
      let then_, r = parse_expr r in
      let r = expect ELSE r in
      let else_, r = parse_expr r in
      (EIf {cond; then_; else_}, r)
  | _ ->
      raise (ParseError "Expected 'if'")

and parse_ident = function
  | IDENT name :: r ->
      (name, r)
  | t :: _ ->
      raise (ParseError ("Expected ident, got " ^ string_of_token t))
  | _ ->
      raise (ParseError "idk")

and parse_expr xs =
  match xs with
  | LET :: r ->
      let name, r = parse_ident r in
      let r = expect EQUALS r in
      let rhs, r = parse_expr r in
      let r = expect IN r in
      let body, r = parse_expr r in
      (ELet (name, rhs, body), r)
  | _ ->
      parse_relop xs

let parse tokens =
  match parse_expr tokens with
  | ast, [EOF] ->
      ast
  | _ ->
      raise (ParseError "Unexpected trailing tokens")
