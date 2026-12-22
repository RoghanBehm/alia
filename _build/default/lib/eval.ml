open Parser

exception RuntimeError of string

module StringMap = Map.Make (String)

type value = VInt of int | VBool of bool

type env = value StringMap.t

let eval_binop op l r =
  match (op, l, r) with
  | Add, VInt a, VInt b ->
      VInt (a + b)
  | Sub, VInt a, VInt b ->
      VInt (a - b)
  | Div, _, VInt 0 ->
      raise (RuntimeError "div by zero")
  | Div, VInt a, VInt b ->
      VInt (a / b)
  | Mul, VInt a, VInt b ->
      VInt (a * b)
  | _ ->
      raise (RuntimeError "bad binop")

let rec eval env = function
  | EInt i ->
      VInt i
  | EVar e -> (
    match StringMap.find_opt e env with
    | Some v ->
        v
    | None ->
        raise (RuntimeError "unbound var lookup") )
  | EBinOp (op, l, r) ->
      eval_binop op (eval env l) (eval env r)
  | _ ->
      raise (RuntimeError "bad eval")
