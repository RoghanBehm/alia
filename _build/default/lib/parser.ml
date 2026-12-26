open Token

exception ParseError of string

type binop = Add | Sub | Div | Mul | Gt | Gte | Lt | Lte

type uop = Not | Neg

type expr =
  | EInt of int
  | EBool of bool
  | EVar of string
  | ELet of string * expr * expr
  | EFun of func * expr
  | EApp of expr * expr
  | EBinOp of binop * expr * expr
  | EUOp of uop * expr
  | EIf of {cond: expr; then_: expr; else_: expr}
  | EUnit

and func = {name: string; params: string list; body: expr}

let string_of_binop = function
  | Add ->
      "+"
  | Sub ->
      "-"
  | Mul ->
      "*"
  | Div ->
      "/"
  | Gt ->
      ">"
  | Gte ->
      ">="
  | Lt ->
      "<"
  | Lte ->
      "<="

let string_of_uop = function Not -> "not " | Neg -> "-"

let rec string_of_expr = function
  | EInt x ->
      string_of_int x
  | EBool b ->
      string_of_bool b
  | EVar x ->
      x
  | EUnit ->
      "()"
  | ELet (n, e, body) ->
      Printf.sprintf "(let %s = %s in %s)" n (string_of_expr e)
        (string_of_expr body)
  | EFun (f, r) ->
      Printf.sprintf "(%s %s)" (string_of_func f) (string_of_expr r)
  | EBinOp (op, l, r) ->
      Printf.sprintf "(%s %s %s)" (string_of_expr l) (string_of_binop op)
        (string_of_expr r)
  | EUOp (op, e) ->
      Printf.sprintf "(%s%s)" (string_of_uop op) (string_of_expr e)
  | EIf {cond; then_; else_} ->
      Printf.sprintf "(if %s then %s else %s)" (string_of_expr cond)
        (string_of_expr then_) (string_of_expr else_)
  | EApp (f, arg) ->
      Printf.sprintf "(%s %s)" (string_of_expr f) (string_of_expr arg)

and string_of_func {name; params; body} =
  Printf.sprintf "fun %s = %s end"
    (String.concat " " (name :: params))
    (string_of_expr body)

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
  | BOOL b :: xs ->
      (EBool b, xs)
  | IDENT s :: xs ->
      (EVar s, xs)
  | LPAREN :: RPAREN :: xs ->
      (EUnit, xs)
  | LPAREN :: xs ->
      let e, r = parse_expr xs in
      let r = expect RPAREN r in
      (e, r)
  | FUN :: r ->
      let name, r = parse_ident r in
      let rec parse_params = function
        | IDENT x :: r ->
            let xs, r = parse_params r in
            (x :: xs, r)
        | EQUALS :: r ->
            ([], r)
        | _ ->
            raise (ParseError "Expected parameter or '='")
      in
      let params, r = parse_params r in
      let body, r = parse_expr r in
      let r = expect END r in
      let rest, r = parse_expr r in
      (EFun ({name; params; body}, rest), r)
  | _ ->
      raise (ParseError "Expected expression")

and parse_app r =
  let f, r = parse_atom r in
  let rec loop f = function
    | (INT _ | BOOL _ | IDENT _ | LPAREN) :: _ as r ->
        let arg, r = parse_atom r in
        loop (EApp (f, arg)) r
    | r ->
        (f, r)
  in
  loop f r

and parse_unary = function
  | BANG :: xs ->
      let e, rest = parse_unary xs in
      (EUOp (Not, e), rest)
  | MINUS :: xs ->
      let e, rest = parse_unary xs in
      (EUOp (Neg, e), rest)
  | xs ->
      parse_app xs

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
  | IF :: _ ->
      parse_if xs
  | _ ->
      parse_relop xs

let parse tokens =
  match parse_expr tokens with
  | ast, [EOF] ->
      ast
  | _ ->
      raise (ParseError "Unexpected trailing tokens")
