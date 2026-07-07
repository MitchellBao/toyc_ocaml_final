%{
  open Ast
%}

%token <int> NUMBER
%token <string> ID
%token CONST INT VOID IF ELSE WHILE BREAK CONTINUE RETURN
%token LPAREN RPAREN LBRACE RBRACE SEMI COMMA
%token ASSIGN EQ NEQ LT LE GT GE AND OR
%token NOT PLUS MINUS TIMES DIV MOD
%token EOF

%left OR
%left AND
%left EQ NEQ
%left LT LE GT GE
%left PLUS MINUS
%left TIMES DIV MOD
%right NOT

%start <Ast.comp_unit> comp_unit

%%

comp_unit:
  | items=nonempty_list(top_item); EOF { CUnit items }

top_item:
  | CONST; INT; n=ID; ASSIGN; e=expr; SEMI { TopDecl { kind = Const; name = n; init = e } }
  | INT; n=ID; ASSIGN; e=expr; SEMI { TopDecl { kind = Var; name = n; init = e } }
  | INT; n=ID; LPAREN; p=separated_list(COMMA, param); RPAREN; b=block {
      TopFunc { return_type = TInt; name = n; params = p; body = b }
    }
  | VOID; n=ID; LPAREN; p=separated_list(COMMA, param); RPAREN; b=block {
      TopFunc { return_type = TVoid; name = n; params = p; body = b }
    }

decl:
  | CONST; INT; n=ID; ASSIGN; e=expr; SEMI { { kind = Const; name = n; init = e } }
  | INT; n=ID; ASSIGN; e=expr; SEMI        { { kind = Var; name = n; init = e } }

param:
  | INT; i=ID { PInt i }

block:
  | LBRACE; stmts=list(stmt); RBRACE { SBlock stmts }

stmt:
  | SEMI                                     { SEmpty }
  | expr=expr; SEMI                          { SExpr expr }
  | ID; ASSIGN; expr=expr; SEMI              { SAssign($1, expr) }
  | d=decl                                   { SDecl d }
  | IF; LPAREN; cond=expr; RPAREN; s1=stmt; ELSE; s2=stmt { SIf(cond, s1, Some s2) }
  | IF; LPAREN; cond=expr; RPAREN; s=stmt    { SIf(cond, s, None) }
  | WHILE; LPAREN; cond=expr; RPAREN; s=stmt { SWhile(cond, s) }
  | BREAK; SEMI                              { SBreak }
  | CONTINUE; SEMI                           { SContinue }
  | RETURN; expr=expr; SEMI                  { SReturn (Some expr) }
  | RETURN; SEMI                             { SReturn None }
  | b=block                                  { b }

expr:
  | or_expr                                  { $1 }

or_expr:
  | and_expr                                 { $1 }
  | e1=or_expr; OR; e2=and_expr              { EBinOp(Or, e1, e2) }

and_expr:
  | eq_expr                                  { $1 }
  | e1=and_expr; AND; e2=eq_expr             { EBinOp(And, e1, e2) }

eq_expr:
  | rel_expr                                 { $1 }
  | e1=eq_expr; op=eq_op; e2=rel_expr        { EBinOp(op, e1, e2) }

rel_expr:
  | add_expr                                 { $1 }
  | e1=rel_expr; op=rel_op; e2=add_expr      { EBinOp(op, e1, e2) }

add_expr:
  | mul_expr                                 { $1 }
  | e1=add_expr; op=add_op; e2=mul_expr      { EBinOp(op, e1, e2) }

mul_expr:
  | unary_expr                               { $1 }
  | e1=mul_expr; op=mul_op; e2=unary_expr    { EBinOp(op, e1, e2) }

unary_expr:
  | primary_expr                             { $1 }
  | MINUS; e=unary_expr %prec NOT            { EUnOp(Neg, e) }
  | PLUS; e=unary_expr %prec NOT             { e }
  | NOT; e=unary_expr                        { EUnOp(Not, e) }

primary_expr:
  | i=NUMBER                                 { EInt i }
  | i=ID                                     { EId i }
  | LPAREN; e=expr; RPAREN                   { e }
  | ID; LPAREN; args=separated_list(COMMA, expr); RPAREN { ECall($1, args) }

add_op:
  | PLUS  { Add }
  | MINUS { Sub }

mul_op:
  | TIMES { Mul }
  | DIV   { Div }
  | MOD   { Mod }

eq_op:
  | EQ    { Eq }
  | NEQ   { Neq }

rel_op:
  | LT    { Lt }
  | LE    { Le }
  | GT    { Gt }
  | GE    { Ge }
