open Parser
open Resolver

exception TypeError of string

(* https://bernsteinbear.com/blog/type-inference/ *)
(* https://dl.acm.org/doi/epdf/10.1145/582153.582176 *)

(* algorithm W, but we thread a substition through isntead of doing the silly map composition thing *)

type idx = int

module Sub = Map.Make (Int)

type monotype = TVar of idx | TCon of string * monotype list

type polytype = Forall of idx list * monotype

let int_t = TCon ("int", [])

let unit_t = TCon ("unit", [])

let bool_t = TCon ("bool", [])

let func_t arg ret = TCon ("->", [arg; ret])

let binop_type = function
  | Add | Sub | Mul | Div ->
      func_t int_t (func_t int_t int_t)
  | Lt | Lte | Gt | Gte ->
      func_t int_t (func_t int_t bool_t)

let uop_type = function
  | Not ->
      func_t bool_t bool_t
  | Neg ->
      func_t int_t int_t

let tvar = ref 0

let fresh () = incr tvar ; TVar !tvar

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

let rec instantiate sub (Forall (ids, t)) =
  let fresh_ts =
    List.fold_left (fun acc id -> Sub.add id (fresh ()) acc) Sub.empty ids
  in
  let rec go t =
    match find sub t with
    | TVar id -> (
      match Sub.find_opt id fresh_ts with Some t' -> t' | None -> TVar id )
    | TCon (n, args) ->
        TCon (n, List.map go args)
  in
  go t

let generalise sub env t =
  let diff xs ys = List.filter (fun x -> not (List.mem x ys)) xs in
  (* collect free vars into list *)
  let rec frees t =
    match find sub t with
    | TVar id ->
        [id]
    | TCon (_, args) ->
        List.concat_map frees args
  in
  let frees_scheme (Forall (ids, m)) = diff (frees m) ids in
  let in_env =
    Env.bindings env |> List.map snd |> List.concat_map frees_scheme
  in
  Forall (List.sort_uniq compare (diff (frees t) in_env), t)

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

let rec infer sub env = function
  | EInt x ->
      (sub, int_t)
  | EBool b ->
      (sub, bool_t)
  | EVar v -> (
    match Env.find_opt v env with
    | Some m ->
        (sub, instantiate sub m)
    | None ->
        raise (TypeError (Printf.sprintf "unbound var '%s'" v)) )
  | ELet (n, e1, e2) ->
      let sub, e1_t = infer sub env e1 in
      let env' = Env.add n (generalise sub env e1_t) env in
      infer sub env' e2
  | EFun ({name; params; body}, e) ->
      let param_ts = List.map (fun _ -> fresh ()) params in
      let fresh_t = fresh () in
      (* sort of mimicking subtyping here by making monotypes emptylist polytypes *)
      let env' = Env.add name (Forall ([], fresh_t)) env in
      let env'' =
        List.fold_right2 Env.add params
          (List.map (fun x -> Forall ([], x)) param_ts)
          env'
      in
      let sub, body_t = infer sub env'' body in
      let sub = unify sub fresh_t (List.fold_right func_t param_ts body_t) in
      infer sub (Env.add name (generalise sub env fresh_t) env) e
  | EApp (f, arg) ->
      let sub, f_t = infer sub env f in
      let sub, arg_t = infer sub env arg in
      let r = fresh () in
      let sub = unify sub f_t (func_t arg_t r) in
      (sub, r)
  | EBinOp (op, e1, e2) ->
      let sub, e1_t = infer sub env e1 in
      let sub, e2_t = infer sub env e2 in
      let r = fresh () in
      let sub = unify sub (binop_type op) (func_t e1_t (func_t e2_t r)) in
      (sub, r)
  | EUOp (op, e) ->
      let sub, e_t = infer sub env e in
      let r = fresh () in
      let sub = unify sub (uop_type op) (func_t e_t r) in
      (sub, r)
  | EIf {cond; then_; else_} ->
      let sub, then_t = infer sub env then_ in
      let sub, else_t = infer sub env else_ in
      let sub, cond_t = infer sub env cond in
      let sub = unify sub cond_t bool_t in
      let sub = unify sub then_t else_t in
      (sub, else_t)
  | EUnit ->
      (sub, unit_t)

let rec string_of_type sub t =
  match find sub t with
  | TVar id ->
      Printf.sprintf "'%d" id
  | TCon ("->", [a; b]) ->
      let left = string_of_type sub a in
      let left =
        match find sub a with TCon ("->", _) -> "(" ^ left ^ ")" | _ -> left
      in
      left ^ " -> " ^ string_of_type sub b
  | TCon (name, _) ->
      name

let type_of e =
  let sub, t = infer Sub.empty Env.empty e in
  string_of_type sub t
