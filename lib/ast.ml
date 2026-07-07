type id = string

type unop = Not | Neg

type binop =
  | Add | Sub | Mul | Div | Mod
  | Eq | Neq | Lt | Le | Gt | Ge
  | And | Or

type expr =
  | EInt of int
  | EId of id
  | EUnOp of unop * expr
  | EBinOp of binop * expr * expr
  | ECall of id * expr list

type decl_kind = Var | Const

type decl = {
  kind: decl_kind;
  name: id;
  init: expr;
}

type stmt =
  | SEmpty
  | SExpr of expr
  | SBlock of stmt list
  | SIf of expr * stmt * stmt option
  | SWhile of expr * stmt
  | SReturn of expr option
  | SBreak
  | SContinue
  | SDecl of decl
  | SAssign of id * expr

type param = PInt of id
type func_type = TInt | TVoid

type func_def = {
  return_type: func_type;
  name: id;
  params: param list;
  body: stmt;
}

type top_item =
  | TopDecl of decl
  | TopFunc of func_def

type comp_unit = CUnit of top_item list

let string_of_unop = function
  | Not -> "Not"
  | Neg -> "Neg"

let string_of_binop = function
  | Add -> "Add"
  | Sub -> "Sub"
  | Mul -> "Mul"
  | Div -> "Div"
  | Mod -> "Mod"
  | Eq -> "Eq"
  | Neq -> "Neq"
  | Lt -> "Lt"
  | Le -> "Le"
  | Gt -> "Gt"
  | Ge -> "Ge"
  | And -> "And"
  | Or -> "Or"

let string_of_decl_kind = function
  | Var -> "var"
  | Const -> "const"

let rec print_expr = function
  | EInt i -> Printf.printf "EInt %d" i
  | EId id -> Printf.printf "EId %s" id
  | EUnOp (op, e) ->
      Printf.printf "EUnOp (%s, " (string_of_unop op);
      print_expr e;
      Printf.printf ")"
  | EBinOp (op, e1, e2) ->
      Printf.printf "EBinOp (%s, " (string_of_binop op);
      print_expr e1;
      Printf.printf ", ";
      print_expr e2;
      Printf.printf ")"
  | ECall (id, args) ->
      Printf.printf "ECall (%s, [" id;
      List.iter (fun e -> print_expr e; Printf.printf "; ") args;
      Printf.printf "])"

let print_expr_option = function
  | Some e -> print_expr e
  | None -> Printf.printf "None"

let print_decl decl =
  Printf.printf "Decl (%s %s = " (string_of_decl_kind decl.kind) decl.name;
  print_expr decl.init;
  Printf.printf ")"

let rec print_stmt = function
  | SEmpty -> Printf.printf "SEmpty\n"
  | SExpr e ->
      Printf.printf "SExpr (";
      print_expr e;
      Printf.printf ")\n"
  | SReturn e_opt ->
      Printf.printf "SReturn (";
      print_expr_option e_opt;
      Printf.printf ")\n"
  | SBlock stmts ->
      Printf.printf "SBlock [\n";
      List.iter print_stmt stmts;
      Printf.printf "]\n"
  | SIf (cond, then_stmt, else_stmt_opt) ->
      Printf.printf "SIf (";
      print_expr cond;
      Printf.printf ", ";
      print_stmt then_stmt;
      (match else_stmt_opt with
       | Some else_stmt ->
           Printf.printf ", ";
           print_stmt else_stmt
       | None -> ());
      Printf.printf ")\n"
  | SWhile (cond, body) ->
      Printf.printf "SWhile (";
      print_expr cond;
      Printf.printf ", ";
      print_stmt body;
      Printf.printf ")\n"
  | SBreak -> Printf.printf "SBreak\n"
  | SContinue -> Printf.printf "SContinue\n"
  | SDecl decl ->
      Printf.printf "SDecl (";
      print_decl decl;
      Printf.printf ")\n"
  | SAssign(id, expr) ->
      Printf.printf "SAssign (%s, " id;
      print_expr expr;
      Printf.printf ")\n"

let print_func_def func =
  Printf.printf "FuncDef (%s, [" func.name;
  List.iter (fun p -> match p with PInt id -> Printf.printf "%s; " id) func.params;
  Printf.printf "],\n";
  print_stmt func.body;
  Printf.printf ")\n"

let print_top_item = function
  | TopDecl decl ->
      Printf.printf "Top";
      print_decl decl;
      Printf.printf "\n"
  | TopFunc func -> print_func_def func

let print_comp_unit (CUnit items) =
  Printf.printf "CompUnit [\n";
  List.iter print_top_item items;
  Printf.printf "]\n"
