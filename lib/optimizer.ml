open Ast

module StringMap = Map.Make(String)

let bool_int b = if b then 1 else 0

let apply_binop op v1 v2 =
  match op with
  | Add -> Some (v1 + v2)
  | Sub -> Some (v1 - v2)
  | Mul -> Some (v1 * v2)
  | Div -> if v2 = 0 then None else Some (v1 / v2)
  | Mod -> if v2 = 0 then None else Some (v1 mod v2)
  | Eq -> Some (bool_int (v1 = v2))
  | Neq -> Some (bool_int (v1 <> v2))
  | Lt -> Some (bool_int (v1 < v2))
  | Le -> Some (bool_int (v1 <= v2))
  | Gt -> Some (bool_int (v1 > v2))
  | Ge -> Some (bool_int (v1 >= v2))
  | And -> Some (bool_int (v1 <> 0 && v2 <> 0))
  | Or -> Some (bool_int (v1 <> 0 || v2 <> 0))

let const_value = function
  | EInt n -> Some n
  | _ -> None

let rec has_side_effect = function
  | ECall _ -> true
  | EUnOp (_, e) -> has_side_effect e
  | EBinOp (_, e1, e2) -> has_side_effect e1 || has_side_effect e2
  | EInt _ | EId _ -> false

let rec optimize_expr env = function
  | EInt n -> EInt n
  | EId id ->
      begin match StringMap.find_opt id env with
      | Some n -> EInt n
      | None -> EId id
      end
  | ECall (id, args) ->
      ECall (id, List.map (optimize_expr env) args)
  | EUnOp (Neg, e) ->
      let e = optimize_expr env e in
      begin match const_value e with
      | Some n -> EInt (-n)
      | None -> EUnOp (Neg, e)
      end
  | EUnOp (Not, e) ->
      let e = optimize_expr env e in
      begin match const_value e with
      | Some n -> EInt (bool_int (n = 0))
      | None -> EUnOp (Not, e)
      end
  | EBinOp (op, e1, e2) ->
      let e1 = optimize_expr env e1 in
      let e2 = optimize_expr env e2 in
      begin match const_value e1, const_value e2 with
      | Some v1, Some v2 ->
          begin match apply_binop op v1 v2 with
          | Some v -> EInt v
          | None -> EBinOp (op, e1, e2)
          end
      | _ -> simplify_binop op e1 e2
      end

and simplify_binop op e1 e2 =
  match op, e1, e2 with
  | Add, EInt 0, e | Add, e, EInt 0 -> e
  | Sub, e, EInt 0 -> e
  | Mul, EInt 0, e when not (has_side_effect e) -> EInt 0
  | Mul, e, EInt 0 when not (has_side_effect e) -> EInt 0
  | Mul, EInt 1, e | Mul, e, EInt 1 -> e
  | Div, e, EInt 1 -> e
  | Mod, e, EInt 1 when not (has_side_effect e) -> EInt 0
  | And, EInt 0, _ -> EInt 0
  | And, e, EInt 0 when not (has_side_effect e) -> EInt 0
  | And, EInt 1, e | And, e, EInt 1 -> EBinOp (Neq, e, EInt 0)
  | Or, EInt 0, e | Or, e, EInt 0 -> EBinOp (Neq, e, EInt 0)
  | Or, EInt _, _ -> EInt 1
  | Or, e, EInt _ when not (has_side_effect e) -> EInt 1
  | _ -> EBinOp (op, e1, e2)

let env_of_const_expr env id expr =
  match const_value expr with
  | Some n -> StringMap.add id n env
  | None -> StringMap.remove id env

let rec assigned_names = function
  | SEmpty | SExpr _ | SReturn _ | SBreak | SContinue | SDecl _ -> StringMap.empty
  | SAssign (id, _) -> StringMap.singleton id ()
  | SBlock stmts ->
      List.fold_left
        (fun acc stmt -> StringMap.union (fun _ _ _ -> Some ()) acc (assigned_names stmt))
        StringMap.empty stmts
  | SIf (_, s1, s2) ->
      let right = match s2 with Some stmt -> assigned_names stmt | None -> StringMap.empty in
      StringMap.union (fun _ _ _ -> Some ()) (assigned_names s1) right
  | SWhile (_, body) -> assigned_names body

let remove_assigned env names =
  StringMap.fold (fun id () acc -> StringMap.remove id acc) names env

let rec optimize_stmt env stmt =
  match stmt with
  | SEmpty -> (env, SEmpty, false)
  | SExpr e -> (env, SExpr (optimize_expr env e), false)
  | SReturn None -> (env, SReturn None, true)
  | SReturn (Some e) -> (env, SReturn (Some (optimize_expr env e)), true)
  | SBreak -> (env, SBreak, true)
  | SContinue -> (env, SContinue, true)
  | SDecl decl ->
      let init = optimize_expr env decl.init in
      let decl = { decl with init } in
      let env = env_of_const_expr env decl.name init in
      (env, SDecl decl, false)
  | SAssign (id, e) ->
      let e = optimize_expr env e in
      (env_of_const_expr env id e, SAssign (id, e), false)
  | SIf (cond, then_stmt, else_stmt) ->
      let cond = optimize_expr env cond in
      begin match const_value cond with
      | Some 0 ->
          begin match else_stmt with
          | Some stmt -> optimize_stmt env stmt
          | None -> (env, SEmpty, false)
          end
      | Some _ -> optimize_stmt env then_stmt
      | None ->
          let _, then_stmt, then_term = optimize_stmt env then_stmt in
          let else_stmt, else_term =
            match else_stmt with
            | Some stmt ->
                let _, stmt, term = optimize_stmt env stmt in
                (Some stmt, term)
            | None -> (None, false)
          in
          let env = remove_assigned env (assigned_names stmt) in
          (env, SIf (cond, then_stmt, else_stmt), then_term && else_term)
      end
  | SWhile (cond, body) ->
      let env_for_loop = remove_assigned env (assigned_names body) in
      let cond = optimize_expr env_for_loop cond in
      begin match const_value cond with
      | Some 0 -> (env, SEmpty, false)
      | _ ->
          let _, body, _ = optimize_stmt env_for_loop body in
          (env_for_loop, SWhile (cond, body), false)
      end
  | SBlock stmts ->
      let _, stmts = optimize_stmt_list env stmts in
      (env, SBlock stmts, block_terminates stmts)

and optimize_stmt_list env = function
  | [] -> (env, [])
  | stmt :: rest ->
      let env, stmt, terminates = optimize_stmt env stmt in
      if terminates then (env, [stmt])
      else
        let env, rest = optimize_stmt_list env rest in
        (env, stmt :: rest)

and block_terminates stmts =
  List.exists (function SReturn _ | SBreak | SContinue -> true | _ -> false) stmts

let optimize_decl env decl =
  let init = optimize_expr env decl.init in
  let decl = { decl with init } in
  (env_of_const_expr env decl.name init, decl)

let optimize_top_decl env decl =
  let init = optimize_expr env decl.init in
  let decl = { decl with init } in
  match decl.kind with
  | Const -> (env_of_const_expr env decl.name init, decl)
  | Var -> (StringMap.remove decl.name env, decl)

let optimize_func env f =
  let _, body, _ = optimize_stmt env f.body in
  { f with body }

let optimize_comp_unit (CUnit items) =
  let _, items =
    List.fold_left
      (fun (env, acc) item ->
        match item with
        | TopDecl decl ->
            let env, decl = optimize_top_decl env decl in
            (env, TopDecl decl :: acc)
        | TopFunc f ->
            (env, TopFunc (optimize_func env f) :: acc))
      (StringMap.empty, []) items
  in
  CUnit (List.rev items)
