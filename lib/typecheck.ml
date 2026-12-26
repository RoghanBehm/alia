open Parser
open Resolver

exception TypeError of string

(* https://bernsteinbear.com/blog/type-inference/ *)

(* algorithm W, but we thread a substition through isntead of doing the silly map composition thing *)

type idx = int

module Sub = Map.Make (Int)

type monotype = TVar of idx | TCon of string * monotype list

type polytype = Forall of idx list * monotype

let int_t = TCon ("int", [])

let unit_t = TCon ("unit", [])

let bool_t = TCon ("bool", [])

let func_t arg ret = TCon ("->", [arg; ret])

let rec find sub t =
  match t with
  | TVar id -> (
    match Sub.find_opt id sub with Some t' -> find sub t' | None -> t )
  | TCon _ ->
      t

let rec occurs sub id t =
  match find sub t with
  | TVar id' ->
      id = id'
  | TCon (_, args) ->
      List.exists (occurs sub id) args

let rec unify sub t1 t2 =
  match (find sub t1, find sub t2) with
  | TVar x, TVar y when x = y ->
      sub
  | TVar x, t | t, TVar x ->
      if occurs sub x t then raise (TypeError "infinite type") ;
      Sub.add x t sub
  | TCon (n, args), TCon (n', args') ->
      if n <> n' || List.length args <> List.length args' then
        raise (TypeError "un-unifiable")
      else List.fold_left2 unify sub args args'

let infer sub env = function
  | EInt x ->
      (sub, int_t)
  | EBool b ->
      (sub, bool_t)
  | EVar v ->
      (*match Env.find_opt v env with
    | Some (Forall (_, m)) -> (sub, instantiate m)
    | None -> TypeError (Printf.sprintf "unbound var '%s'" v)
    *)
      failwith "todo"
  | ELet _ ->
      failwith "todo"
  | EFun _ ->
      failwith "todo"
  | EApp _ ->
      failwith "todo"
  | EBinOp _ ->
      failwith "todo"
  | EUOp _ ->
      failwith "todo"
  | EIf _ ->
      failwith "todo"
  | EUnit ->
      (sub, unit_t)
