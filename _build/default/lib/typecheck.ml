open Eval

exception TypeError of string

(* https://bernsteinbear.com/blog/type-inference/ *)

type idx = int

type monotype = TVar of idx | TCon of string * monotype list

type polytype = Forall of idx list * monotype

let int_t = TCon ("int", [])

let bool_t = TCon ("bool", [])

let func_t arg ret = TCon ("->", [arg; ret])

let infer env = function VInt x -> int_t | _ -> raise (TypeError "idk")
