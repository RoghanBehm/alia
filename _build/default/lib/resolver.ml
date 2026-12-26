open Parser

exception ResolutionError of string

module Env = Map.Make (String)

let counter = ref 0

let fresh x =
  incr counter ;
  Printf.sprintf "%s_%d" x !counter

let rec resolve env e =
  match e with
  | EInt _ | EBool _ ->
      e
  | EVar v -> (
    match Env.find_opt v env with
    | Some v' ->
        EVar v'
    | None ->
        raise (ResolutionError (Printf.sprintf "unbound variable '%s'" v)) )
  | ELet (n, e1, e2) ->
      let e1' = resolve env e1 in
      let n' = fresh n in
      ELet (n', e1', resolve (Env.add n n' env) e2)
  | EFun ({name; params; body}, e) ->
      let name' = fresh name in
      let params' = List.map fresh params in
      let env' = Env.add name name' env in
      let env'' = List.fold_right2 Env.add params params' env' in
      let body' = resolve env'' body in
      let e' = resolve env' e in
      EFun ({name= name'; params= params'; body= body'}, e')
  | EApp (f, arg) ->
      EApp (resolve env f, resolve env arg)
  | EBinOp (op, e1, e2) ->
      EBinOp (op, resolve env e1, resolve env e2)
  | EUOp (op, e) ->
      EUOp (op, resolve env e)
  | EIf {cond; then_; else_} ->
      EIf
        { cond= resolve env cond
        ; then_= resolve env then_
        ; else_= resolve env else_ }
  | EUnit ->
      EUnit
