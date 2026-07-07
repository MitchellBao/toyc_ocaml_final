open Ast

let sp = "sp"
let fp = "s0"
let ra = "ra"
let a0 = "a0"
let t0 = "t0"
let t1 = "t1"
let temp_regs = [| "t0"; "t1"; "t2"; "t3"; "t4"; "t5" |]
let saved_regs = [| "s1"; "s2"; "s3"; "s4"; "s5"; "s6"; "s7"; "s8"; "s9"; "s10"; "s11" |]

let label_counter = ref 0
let new_label prefix =
  incr label_counter;
  prefix ^ string_of_int !label_counter

let fits_imm12 n =
  n >= -2048 && n <= 2047

let emit_addi oc dst src imm =
  if imm = 0 then begin
    if dst <> src then Printf.fprintf oc "  mv %s, %s\n" dst src
  end else if fits_imm12 imm then
    Printf.fprintf oc "  addi %s, %s, %d\n" dst src imm
  else begin
    Printf.fprintf oc "  li t6, %d\n" imm;
    Printf.fprintf oc "  add %s, %s, t6\n" dst src
  end

let emit_mem oc op reg offset base =
  if fits_imm12 offset then
    Printf.fprintf oc "  %s %s, %d(%s)\n" op reg offset base
  else begin
    Printf.fprintf oc "  li t6, %d\n" offset;
    Printf.fprintf oc "  add t6, %s, t6\n" base;
    Printf.fprintf oc "  %s %s, 0(t6)\n" op reg
  end

let emit_lw oc reg offset base =
  emit_mem oc "lw" reg offset base

let emit_sw oc reg offset base =
  emit_mem oc "sw" reg offset base

type storage =
  | Stack of int
  | Reg of string
  | Global of string
  | ConstValue of int

type env = {
  names: (id * storage) list;
  next_offset: int;
  next_saved_reg: int;
  exit_label: string;
  break_label: string option;
  continue_label: string option;
}

let asm_label name = name

let rec expr_has_call = function
  | ECall _ -> true
  | EUnOp (_, e) -> expr_has_call e
  | EBinOp (_, e1, e2) -> expr_has_call e1 || expr_has_call e2
  | EInt _ | EId _ -> false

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
  if env.next_saved_reg < Array.length saved_regs then
    let reg = saved_regs.(env.next_saved_reg) in
    ({ env with names = (id, Reg reg) :: env.names; next_saved_reg = env.next_saved_reg + 1 }, Reg reg)
  else
    let offset = env.next_offset - 4 in
    ({ env with names = (id, Stack offset) :: env.names; next_offset = offset }, Stack offset)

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

let emit_load_into oc env dst id =
  match lookup env id with
  | ConstValue n -> Printf.fprintf oc "  li %s, %d\n" dst n
  | Reg reg ->
      if dst <> reg then Printf.fprintf oc "  mv %s, %s\n" dst reg
  | Stack offset -> emit_lw oc dst offset fp
  | Global label ->
      Printf.fprintf oc "  la %s, %s\n" t1 label;
      emit_lw oc dst 0 t1

let emit_load oc env id =
  emit_load_into oc env t0 id

let emit_store oc env id =
  match lookup env id with
  | ConstValue _ -> failwith ("internal error: cannot store const " ^ id)
  | Reg reg ->
      if reg <> t0 then Printf.fprintf oc "  mv %s, %s\n" reg t0
  | Stack offset -> emit_sw oc t0 offset fp
  | Global label ->
      Printf.fprintf oc "  la %s, %s\n" t1 label;
      emit_sw oc t0 0 t1

let emit_binop oc op dst rhs =
  match op with
  | Add -> Printf.fprintf oc "  add %s, %s, %s\n" dst dst rhs
  | Sub -> Printf.fprintf oc "  sub %s, %s, %s\n" dst dst rhs
  | Mul -> Printf.fprintf oc "  mul %s, %s, %s\n" dst dst rhs
  | Div -> Printf.fprintf oc "  div %s, %s, %s\n" dst dst rhs
  | Mod -> Printf.fprintf oc "  rem %s, %s, %s\n" dst dst rhs
  | Eq -> Printf.fprintf oc "  sub %s, %s, %s\n  seqz %s, %s\n" dst dst rhs dst dst
  | Neq -> Printf.fprintf oc "  sub %s, %s, %s\n  snez %s, %s\n" dst dst rhs dst dst
  | Lt -> Printf.fprintf oc "  slt %s, %s, %s\n" dst dst rhs
  | Le -> Printf.fprintf oc "  sgt %s, %s, %s\n  xori %s, %s, 1\n" dst dst rhs dst dst
  | Gt -> Printf.fprintf oc "  sgt %s, %s, %s\n" dst dst rhs
  | Ge -> Printf.fprintf oc "  slt %s, %s, %s\n  xori %s, %s, 1\n" dst dst rhs dst dst
  | And | Or -> assert false

let rec gen_expr_into oc env reg_index expr =
  let dst = temp_regs.(reg_index) in
  match expr with
  | EInt n -> Printf.fprintf oc "  li %s, %d\n" dst n
  | EId id -> emit_load_into oc env dst id
  | EUnOp (op, e) ->
      gen_expr_into oc env reg_index e;
      begin match op with
      | Neg -> Printf.fprintf oc "  neg %s, %s\n" dst dst
      | Not -> Printf.fprintf oc "  seqz %s, %s\n" dst dst
      end
  | EBinOp (And, e1, e2) ->
      let false_label = new_label "L_and_false" in
      let end_label = new_label "L_and_end" in
      gen_expr_into oc env reg_index e1;
      Printf.fprintf oc "  beqz %s, %s\n" dst false_label;
      gen_expr_into oc env reg_index e2;
      Printf.fprintf oc "  snez %s, %s\n" dst dst;
      Printf.fprintf oc "  j %s\n" end_label;
      Printf.fprintf oc "%s:\n" false_label;
      Printf.fprintf oc "  li %s, 0\n" dst;
      Printf.fprintf oc "%s:\n" end_label
  | EBinOp (Or, e1, e2) ->
      let true_label = new_label "L_or_true" in
      let end_label = new_label "L_or_end" in
      gen_expr_into oc env reg_index e1;
      Printf.fprintf oc "  bnez %s, %s\n" dst true_label;
      gen_expr_into oc env reg_index e2;
      Printf.fprintf oc "  snez %s, %s\n" dst dst;
      Printf.fprintf oc "  j %s\n" end_label;
      Printf.fprintf oc "%s:\n" true_label;
      Printf.fprintf oc "  li %s, 1\n" dst;
      Printf.fprintf oc "%s:\n" end_label
  | EBinOp (Add, e, EInt n) | EBinOp (Add, EInt n, e) ->
      gen_expr_into oc env reg_index e;
      emit_addi oc dst dst n
  | EBinOp (Sub, e, EInt n) ->
      gen_expr_into oc env reg_index e;
      emit_addi oc dst dst (-n)
  | EBinOp (op, e1, e2) ->
      if reg_index + 1 < Array.length temp_regs && not (expr_has_call e2) then begin
        gen_expr_into oc env reg_index e1;
        gen_expr_into oc env (reg_index + 1) e2;
        emit_binop oc op dst temp_regs.(reg_index + 1)
      end else begin
        gen_expr_into oc env reg_index e1;
        let rhs_reg = if dst = t1 then "t6" else t1 in
        emit_addi oc sp sp (-4);
        emit_sw oc dst 0 sp;
        gen_expr oc env e2;
        Printf.fprintf oc "  mv %s, %s\n" rhs_reg t0;
        emit_lw oc dst 0 sp;
        emit_addi oc sp sp 4;
        emit_binop oc op dst rhs_reg
      end
  | ECall (id, args) ->
      let arg_space = 4 * List.length args in
      if arg_space > 0 then emit_addi oc sp sp (-arg_space);
      List.iteri
        (fun i arg ->
          gen_expr oc env arg;
          emit_sw oc t0 (i * 4) sp)
        args;
      Printf.fprintf oc "  call %s\n" id;
      if arg_space > 0 then emit_addi oc sp sp arg_space;
      if dst <> a0 then Printf.fprintf oc "  mv %s, %s\n" dst a0

and gen_expr oc env expr =
  gen_expr_into oc env 0 expr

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
        let env, _storage = add_local env id in
        (env, i + 1))
      ({ names = globals; next_offset = 0; next_saved_reg = 0; exit_label; break_label = None; continue_label = None }, 0)
      f.params
  in
  let env_for_locals = collect_local_names param_env f.body in
  let used_saved_regs = env_for_locals.next_saved_reg in
  let saved_space = used_saved_regs * 4 in
  let locals_space = -env_for_locals.next_offset in
  let frame_extra = saved_space + locals_space in
  Printf.fprintf oc ".global %s\n" f.name;
  Printf.fprintf oc "%s:\n" f.name;
  Printf.fprintf oc "  addi %s, %s, -8\n" sp sp;
  Printf.fprintf oc "  sw %s, 4(%s)\n" ra sp;
  Printf.fprintf oc "  sw %s, 0(%s)\n" fp sp;
  Printf.fprintf oc "  mv %s, %s\n" fp sp;
  if frame_extra > 0 then emit_addi oc sp sp (-frame_extra);
  for i = 0 to used_saved_regs - 1 do
    emit_sw oc saved_regs.(i) (-(locals_space + ((i + 1) * 4))) fp
  done;
  List.iteri
    (fun i (PInt id) ->
      match lookup param_env id with
      | Reg reg -> emit_lw oc reg (8 + i * 4) fp
      | Stack offset ->
          emit_lw oc t0 (8 + i * 4) fp;
          emit_sw oc t0 offset fp
      | Global _ | ConstValue _ -> assert false)
    f.params;
  ignore (gen_stmt oc param_env f.body);
  Printf.fprintf oc "%s:\n" exit_label;
  for i = 0 to used_saved_regs - 1 do
    emit_lw oc saved_regs.(i) (-(locals_space + ((i + 1) * 4))) fp
  done;
  Printf.fprintf oc "  mv %s, %s\n" sp fp;
  emit_lw oc ra 4 sp;
  emit_lw oc fp 0 sp;
  emit_addi oc sp sp 8;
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
