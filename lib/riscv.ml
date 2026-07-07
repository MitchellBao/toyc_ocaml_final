open Ast

let sp = "sp"
let fp = "s0"
let ra = "ra"
let a0 = "a0"
let t0 = "t0"
let t1 = "t1"

let label_counter = ref 0
let new_label prefix =
  incr label_counter;
  prefix ^ string_of_int !label_counter

type storage =
  | Local of int
  | Global of string
  | ConstValue of int

type env = {
  names: (id * storage) list;
  next_offset: int;
  exit_label: string;
  break_label: string option;
  continue_label: string option;
}

let asm_label name = name

let rec const_eval globals = function
  | EInt n -> Some n
  | EId id ->
      begin match List.assoc_opt id globals with
      | Some (ConstValue n) -> Some n
      | _ -> None
      end
  | EUnOp (Neg, e) -> Option.map (fun n -> -n) (const_eval globals e)
  | EUnOp (Not, e) -> Option.map (fun n -> if n = 0 then 1 else 0) (const_eval globals e)
  | EBinOp (op, e1, e2) ->
      begin match const_eval globals e1, const_eval globals e2 with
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

let lookup env id =
  match List.assoc_opt id env.names with
  | Some storage -> storage
  | None -> failwith ("internal error: unknown symbol " ^ id)

let rec count_decls = function
  | SEmpty | SExpr _ | SReturn _ | SBreak | SContinue | SAssign _ -> 0
  | SDecl _ -> 1
  | SBlock stmts -> List.fold_left (fun acc stmt -> acc + count_decls stmt) 0 stmts
  | SIf (_, s1, s2) ->
      count_decls s1 + (match s2 with Some s -> count_decls s | None -> 0)
  | SWhile (_, body) -> count_decls body

let add_local env id =
  let offset = env.next_offset - 4 in
  ({ env with names = (id, Local offset) :: env.names; next_offset = offset }, offset)

let rec collect_local_names env = function
  | SEmpty | SExpr _ | SReturn _ | SBreak | SContinue | SAssign _ -> env
  | SDecl decl -> fst (add_local env decl.name)
  | SBlock stmts -> List.fold_left collect_local_names env stmts
  | SIf (_, s1, s2) ->
      let env = collect_local_names env s1 in
      begin match s2 with
      | Some stmt -> collect_local_names env stmt
      | None -> env
      end
  | SWhile (_, body) -> collect_local_names env body

let emit_load oc env id =
  match lookup env id with
  | ConstValue n -> Printf.fprintf oc "  li %s, %d\n" t0 n
  | Local offset -> Printf.fprintf oc "  lw %s, %d(%s)\n" t0 offset fp
  | Global label ->
      Printf.fprintf oc "  la %s, %s\n" t1 label;
      Printf.fprintf oc "  lw %s, 0(%s)\n" t0 t1

let emit_store oc env id =
  match lookup env id with
  | ConstValue _ -> failwith ("internal error: cannot store const " ^ id)
  | Local offset -> Printf.fprintf oc "  sw %s, %d(%s)\n" t0 offset fp
  | Global label ->
      Printf.fprintf oc "  la %s, %s\n" t1 label;
      Printf.fprintf oc "  sw %s, 0(%s)\n" t0 t1

let rec gen_expr oc env = function
  | EInt n -> Printf.fprintf oc "  li %s, %d\n" t0 n
  | EId id -> emit_load oc env id
  | EUnOp (op, e) ->
      gen_expr oc env e;
      begin match op with
      | Neg -> Printf.fprintf oc "  neg %s, %s\n" t0 t0
      | Not -> Printf.fprintf oc "  seqz %s, %s\n" t0 t0
      end
  | EBinOp (And, e1, e2) ->
      let false_label = new_label "L_and_false" in
      let end_label = new_label "L_and_end" in
      gen_expr oc env e1;
      Printf.fprintf oc "  beqz %s, %s\n" t0 false_label;
      gen_expr oc env e2;
      Printf.fprintf oc "  snez %s, %s\n" t0 t0;
      Printf.fprintf oc "  j %s\n" end_label;
      Printf.fprintf oc "%s:\n" false_label;
      Printf.fprintf oc "  li %s, 0\n" t0;
      Printf.fprintf oc "%s:\n" end_label
  | EBinOp (Or, e1, e2) ->
      let true_label = new_label "L_or_true" in
      let end_label = new_label "L_or_end" in
      gen_expr oc env e1;
      Printf.fprintf oc "  bnez %s, %s\n" t0 true_label;
      gen_expr oc env e2;
      Printf.fprintf oc "  snez %s, %s\n" t0 t0;
      Printf.fprintf oc "  j %s\n" end_label;
      Printf.fprintf oc "%s:\n" true_label;
      Printf.fprintf oc "  li %s, 1\n" t0;
      Printf.fprintf oc "%s:\n" end_label
  | EBinOp (op, e1, e2) ->
      gen_expr oc env e1;
      Printf.fprintf oc "  addi %s, %s, -4\n" sp sp;
      Printf.fprintf oc "  sw %s, 0(%s)\n" t0 sp;
      gen_expr oc env e2;
      Printf.fprintf oc "  mv %s, %s\n" t1 t0;
      Printf.fprintf oc "  lw %s, 0(%s)\n" t0 sp;
      Printf.fprintf oc "  addi %s, %s, 4\n" sp sp;
      begin match op with
      | Add -> Printf.fprintf oc "  add %s, %s, %s\n" t0 t0 t1
      | Sub -> Printf.fprintf oc "  sub %s, %s, %s\n" t0 t0 t1
      | Mul -> Printf.fprintf oc "  mul %s, %s, %s\n" t0 t0 t1
      | Div -> Printf.fprintf oc "  div %s, %s, %s\n" t0 t0 t1
      | Mod -> Printf.fprintf oc "  rem %s, %s, %s\n" t0 t0 t1
      | Eq -> Printf.fprintf oc "  sub %s, %s, %s\n  seqz %s, %s\n" t0 t0 t1 t0 t0
      | Neq -> Printf.fprintf oc "  sub %s, %s, %s\n  snez %s, %s\n" t0 t0 t1 t0 t0
      | Lt -> Printf.fprintf oc "  slt %s, %s, %s\n" t0 t0 t1
      | Le -> Printf.fprintf oc "  sgt %s, %s, %s\n  xori %s, %s, 1\n" t0 t0 t1 t0 t0
      | Gt -> Printf.fprintf oc "  sgt %s, %s, %s\n" t0 t0 t1
      | Ge -> Printf.fprintf oc "  slt %s, %s, %s\n  xori %s, %s, 1\n" t0 t0 t1 t0 t0
      | And | Or -> assert false
      end
  | ECall (id, args) ->
      let arg_space = 4 * List.length args in
      if arg_space > 0 then Printf.fprintf oc "  addi %s, %s, -%d\n" sp sp arg_space;
      List.iteri
        (fun i arg ->
          gen_expr oc env arg;
          Printf.fprintf oc "  sw %s, %d(%s)\n" t0 (i * 4) sp)
        args;
      Printf.fprintf oc "  call %s\n" id;
      if arg_space > 0 then Printf.fprintf oc "  addi %s, %s, %d\n" sp sp arg_space;
      Printf.fprintf oc "  mv %s, %s\n" t0 a0

let rec gen_stmt oc env = function
  | SEmpty -> env
  | SExpr e ->
      gen_expr oc env e;
      env
  | SReturn (Some e) ->
      gen_expr oc env e;
      Printf.fprintf oc "  mv %s, %s\n" a0 t0;
      Printf.fprintf oc "  j %s\n" env.exit_label;
      env
  | SReturn None ->
      Printf.fprintf oc "  j %s\n" env.exit_label;
      env
  | SDecl decl ->
      gen_expr oc env decl.init;
      let env, _ = add_local env decl.name in
      emit_store oc env decl.name;
      env
  | SAssign (id, e) ->
      gen_expr oc env e;
      emit_store oc env id;
      env
  | SIf (cond, then_stmt, else_opt) ->
      begin match else_opt with
      | Some else_stmt ->
          let else_label = new_label "L_else" in
          let end_label = new_label "L_if_end" in
          gen_expr oc env cond;
          Printf.fprintf oc "  beqz %s, %s\n" t0 else_label;
          ignore (gen_stmt oc env then_stmt);
          Printf.fprintf oc "  j %s\n" end_label;
          Printf.fprintf oc "%s:\n" else_label;
          ignore (gen_stmt oc env else_stmt);
          Printf.fprintf oc "%s:\n" end_label
      | None ->
          let end_label = new_label "L_if_end" in
          gen_expr oc env cond;
          Printf.fprintf oc "  beqz %s, %s\n" t0 end_label;
          ignore (gen_stmt oc env then_stmt);
          Printf.fprintf oc "%s:\n" end_label
      end;
      env
  | SWhile (cond, body) ->
      let start_label = new_label "L_while_start" in
      let end_label = new_label "L_while_end" in
      let loop_env = { env with break_label = Some end_label; continue_label = Some start_label } in
      Printf.fprintf oc "%s:\n" start_label;
      gen_expr oc env cond;
      Printf.fprintf oc "  beqz %s, %s\n" t0 end_label;
      ignore (gen_stmt oc loop_env body);
      Printf.fprintf oc "  j %s\n" start_label;
      Printf.fprintf oc "%s:\n" end_label;
      env
  | SBreak ->
      begin match env.break_label with
      | Some label -> Printf.fprintf oc "  j %s\n" label
      | None -> failwith "internal error: break outside loop"
      end;
      env
  | SContinue ->
      begin match env.continue_label with
      | Some label -> Printf.fprintf oc "  j %s\n" label
      | None -> failwith "internal error: continue outside loop"
      end;
      env
  | SBlock stmts ->
      let original_names = env.names in
      let block_env = List.fold_left (gen_stmt oc) env stmts in
      { block_env with names = original_names }

let gen_func_def oc globals f =
  let exit_label = new_label ("L_exit_" ^ f.name) in
  let param_env, _ =
    List.fold_left
      (fun (env, i) (PInt id) ->
        let param_offset = 8 + i * 4 in
        ({ env with names = (id, Local param_offset) :: env.names }, i + 1))
      ({ names = globals; next_offset = 0; exit_label; break_label = None; continue_label = None }, 0)
      f.params
  in
  let locals_space = count_decls f.body * 4 in
  Printf.fprintf oc ".global %s\n" f.name;
  Printf.fprintf oc "%s:\n" f.name;
  Printf.fprintf oc "  addi %s, %s, -8\n" sp sp;
  Printf.fprintf oc "  sw %s, 4(%s)\n" ra sp;
  Printf.fprintf oc "  sw %s, 0(%s)\n" fp sp;
  Printf.fprintf oc "  mv %s, %s\n" fp sp;
  if locals_space > 0 then Printf.fprintf oc "  addi %s, %s, -%d\n" sp sp locals_space;
  ignore (gen_stmt oc param_env f.body);
  Printf.fprintf oc "%s:\n" exit_label;
  Printf.fprintf oc "  mv %s, %s\n" sp fp;
  Printf.fprintf oc "  lw %s, 4(%s)\n" ra sp;
  Printf.fprintf oc "  lw %s, 0(%s)\n" fp sp;
  Printf.fprintf oc "  addi %s, %s, 8\n" sp sp;
  Printf.fprintf oc "  ret\n\n"

let global_init globals decl =
  match const_eval globals decl.init with
  | Some value -> value
  | None -> 0

let collect_globals items =
  let rec loop globals data = function
    | [] -> (List.rev globals, List.rev data)
    | TopDecl decl :: rest ->
        let value = global_init globals decl in
        begin match decl.kind with
        | Const ->
            loop ((decl.name, ConstValue value) :: globals) data rest
        | Var ->
            let label = asm_label decl.name in
            loop ((decl.name, Global label) :: globals) ((label, value) :: data) rest
        end
    | TopFunc _ :: rest -> loop globals data rest
  in
  loop [] [] items

let funcs_of_items items =
  List.filter_map (function TopFunc f -> Some f | TopDecl _ -> None) items

let gen_comp_unit oc (CUnit items) =
  let globals, data = collect_globals items in
  if data <> [] then begin
    Printf.fprintf oc ".data\n";
    List.iter
      (fun (label, value) ->
        Printf.fprintf oc ".global %s\n" label;
        Printf.fprintf oc "%s:\n  .word %d\n" label value)
      data
  end;
  Printf.fprintf oc ".text\n";
  List.iter (gen_func_def oc globals) (funcs_of_items items)
