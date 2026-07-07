open Ast

type ty = IntTy | VoidTy

type symbol =
  | VarSym of { is_const: bool; const_value: int option }
  | FuncSym of { ret: ty; params: ty list }

type env = {
  scopes: (string * symbol) list list;
  loop_depth: int;
}

exception Semantic_error of string

let convert_func_type = function
  | Ast.TInt -> IntTy
  | Ast.TVoid -> VoidTy

let empty_env = { scopes = [[]]; loop_depth = 0 }

let current_scope = function
  | scope :: _ -> scope
  | [] -> []

let enter_scope env = { env with scopes = [] :: env.scopes }

let exit_scope env =
  match env.scopes with
  | [] -> raise (Semantic_error "internal error: empty scope stack")
  | _ :: rest -> { env with scopes = rest }

let add_symbol env id sym =
  match env.scopes with
  | [] -> { env with scopes = [[id, sym]] }
  | scope :: rest ->
      if List.exists (fun (name, _) -> name = id) scope then
        raise (Semantic_error ("duplicate definition: " ^ id))
      else
        { env with scopes = ((id, sym) :: scope) :: rest }

let lookup env id =
  let rec loop = function
    | [] -> raise (Semantic_error ("undeclared identifier: " ^ id))
    | scope :: rest ->
        match List.assoc_opt id scope with
        | Some sym -> sym
        | None -> loop rest
  in
  loop env.scopes

let rec const_eval env = function
  | EInt n -> Some n
  | EId id ->
      begin match lookup env id with
      | VarSym { is_const = true; const_value } -> const_value
      | _ -> None
      end
  | EUnOp (Neg, e) ->
      Option.map (fun v -> -v) (const_eval env e)
  | EUnOp (Not, e) ->
      Option.map (fun v -> if v = 0 then 1 else 0) (const_eval env e)
  | EBinOp (op, e1, e2) ->
      begin match const_eval env e1, const_eval env e2 with
      | Some v1, Some v2 ->
          begin match op with
          | Add -> Some (v1 + v2)
          | Sub -> Some (v1 - v2)
          | Mul -> Some (v1 * v2)
          | Div -> if v2 = 0 then None else Some (v1 / v2)
          | Mod -> if v2 = 0 then None else Some (v1 mod v2)
          | Eq -> Some (if v1 = v2 then 1 else 0)
          | Neq -> Some (if v1 <> v2 then 1 else 0)
          | Lt -> Some (if v1 < v2 then 1 else 0)
          | Le -> Some (if v1 <= v2 then 1 else 0)
          | Gt -> Some (if v1 > v2 then 1 else 0)
          | Ge -> Some (if v1 >= v2 then 1 else 0)
          | And -> Some (if v1 <> 0 && v2 <> 0 then 1 else 0)
          | Or -> Some (if v1 <> 0 || v2 <> 0 then 1 else 0)
          end
      | _ -> None
      end
  | ECall _ -> None

let rec check_expr env = function
  | EInt _ -> IntTy
  | EId id ->
      begin match lookup env id with
      | VarSym _ -> IntTy
      | FuncSym _ -> raise (Semantic_error ("function is not a value: " ^ id))
      end
  | EUnOp (_, e) ->
      begin match check_expr env e with
      | IntTy -> IntTy
      | VoidTy -> raise (Semantic_error "unary operator requires int")
      end
  | EBinOp (_, e1, e2) ->
      let t1 = check_expr env e1 in
      let t2 = check_expr env e2 in
      if t1 = IntTy && t2 = IntTy then IntTy
      else raise (Semantic_error "binary operator requires int operands")
  | ECall (id, args) ->
      begin match lookup env id with
      | FuncSym { ret; params } ->
          if List.length args <> List.length params then
            raise (Semantic_error ("wrong argument count for function: " ^ id));
          List.iter2
            (fun arg expected ->
              let actual = check_expr env arg in
              if actual <> expected then
                raise (Semantic_error ("wrong argument type for function: " ^ id)))
            args params;
          ret
      | VarSym _ -> raise (Semantic_error (id ^ " is not a function"))
      end

let check_value_expr env expr =
  match check_expr env expr with
  | IntTy -> ()
  | VoidTy -> raise (Semantic_error "void expression used where int value is required")

let check_decl env decl =
  check_value_expr env decl.init;
  let const_value =
    match decl.kind with
    | Var -> None
    | Const ->
        begin match const_eval env decl.init with
        | Some v -> Some v
        | None -> raise (Semantic_error ("const initializer is not constant: " ^ decl.name))
        end
  in
  add_symbol env decl.name (VarSym { is_const = decl.kind = Const; const_value })

let rec always_returns = function
  | SReturn _ -> true
  | SBlock stmts -> List.exists always_returns stmts
  | SIf (_, s1, Some s2) -> always_returns s1 && always_returns s2
  | _ -> false

let rec check_stmt env ret_ty stmt =
  match stmt with
  | SEmpty -> env
  | SExpr e ->
      ignore (check_expr env e);
      env
  | SBlock stmts ->
      let block_env = enter_scope env in
      let checked_env =
        List.fold_left (fun acc stmt -> check_stmt acc ret_ty stmt) block_env stmts
      in
      exit_scope checked_env
  | SIf (cond, s1, s2_opt) ->
      check_value_expr env cond;
      ignore (check_stmt env ret_ty s1);
      Option.iter (fun s2 -> ignore (check_stmt env ret_ty s2)) s2_opt;
      env
  | SWhile (cond, body) ->
      check_value_expr env cond;
      let loop_env = { env with loop_depth = env.loop_depth + 1 } in
      ignore (check_stmt loop_env ret_ty body);
      env
  | SBreak | SContinue ->
      if env.loop_depth <= 0 then
        raise (Semantic_error "break/continue outside loop");
      env
  | SReturn None ->
      if ret_ty <> VoidTy then
        raise (Semantic_error "non-void function must return a value");
      env
  | SReturn (Some e) ->
      if ret_ty <> IntTy then
        raise (Semantic_error "void function cannot return a value");
      check_value_expr env e;
      env
  | SDecl decl -> check_decl env decl
  | SAssign (id, e) ->
      begin match lookup env id with
      | VarSym { is_const = true; _ } ->
          raise (Semantic_error ("cannot assign to const: " ^ id))
      | VarSym { is_const = false; _ } ->
          check_value_expr env e;
          env
      | FuncSym _ -> raise (Semantic_error ("cannot assign to function: " ^ id))
      end

let add_function_header env f =
  let ret = convert_func_type f.return_type in
  let params = List.map (fun (PInt _) -> IntTy) f.params in
  add_symbol env f.name (FuncSym { ret; params })

let add_params env params =
  List.fold_left
    (fun acc (PInt id) -> add_symbol acc id (VarSym { is_const = false; const_value = None }))
    env params

let check_func env f =
  let func_env = enter_scope env |> fun e -> add_params e f.params in
  ignore (check_stmt func_env (convert_func_type f.return_type) f.body);
  if f.return_type = Ast.TInt && not (always_returns f.body) then
    raise (Semantic_error ("missing return in function: " ^ f.name));
  env

let add_top_function env = function
  | TopFunc f -> add_function_header env f
  | TopDecl _ -> env

let check_comp_unit (CUnit items) =
  let env_with_funcs = List.fold_left add_top_function empty_env items in
  let env =
    List.fold_left
      (fun env item ->
        match item with
        | TopDecl decl -> check_decl env decl
        | TopFunc _ -> env)
      env_with_funcs items
  in
  List.iter
    (function
      | TopFunc f -> ignore (check_func env f)
      | TopDecl _ -> ())
    items;
  match lookup env "main" with
  | FuncSym { ret = IntTy; params = [] } -> env
  | FuncSym _ -> raise (Semantic_error "main must be int main()")
  | VarSym _ -> raise (Semantic_error "main is not a function")
