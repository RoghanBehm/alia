open Parser

(* This file is not used, it was just a sanity check that I'm holding onto
   for now in case of a fresh crisis of the mind *)

exception RuntimeError of string

module StringMap = Map.Make (String)

type value = VInt of int | VBool of bool

type env = value StringMap.t

let eval_binop = function
  | Add, VInt a, VInt b ->
      VInt (a + b)
  | Sub, VInt a, VInt b ->
      VInt (a - b)
  | Div, VInt _, VInt 0 ->
      raise (RuntimeError "div by zero")
  | Div, VInt a, VInt b ->
      VInt (a / b)
  | Mul, VInt a, VInt b ->
      VInt (a * b)
  | Lt, VInt a, VInt b ->
      VBool (a < b)
  | Lte, VInt a, VInt b ->
      VBool (a <= b)
  | Gt, VInt a, VInt b ->
      VBool (a > b)
  | Gte, VInt a, VInt b ->
      VBool (a >= b)
  | _ ->
      raise (RuntimeError "bad binop")

let eval_uop = function
  | Not, VBool b ->
      VBool (not b)
  | Neg, VInt n ->
      VInt (-n)
  | _ ->
      raise (RuntimeError "bad uop")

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
      eval_binop (op, eval env l, eval env r)
  | EUOp (op, e) ->
      eval_uop (op, eval env e)
  | _ ->
      raise (RuntimeError "bad eval")
