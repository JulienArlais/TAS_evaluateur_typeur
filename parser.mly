%{
open Ast
%}

%token NAT
%token <int> INT
%token <string> IDENT
%token LPAR RPAR 
%token LBRA RBRA
%token VIR FLECH
%token FUN PLUS MOINS EQ LET
%token LET IN EQ
%token IFZ IFE THEN ELSE
%token HEAD TAIL CONS
%token PTFIX
%token EOF

%right CONS
%left PLUS MOINS

%type <Ast.pterm> pterm
%start pterm

%%

pterm:
  expr EOF                { $1 }

expr:
  if_expr                 { $1 }

if_expr:
    IFZ expr THEN expr ELSE expr        { IfZ($2, $4, $6) }
  | IFE expr THEN expr ELSE expr        { IfE($2, $4, $6) }
  | let_expr                            { $1 }

let_expr:
    LET IDENT EQ expr IN expr         { Let($2, $4, $6) }
  | sum_expr                          { $1 }

sum_expr:
    sum_expr PLUS term_expr   { Add($1, $3) }
  | sum_expr MOINS term_expr  { Sub($1, $3) }
  | term_expr                 { $1 }

term_expr:
    app_expr CONS term_expr  { Cons($1, $3) }
  | app_expr                 { $1 }

app_expr:
    app_expr atom           { App($1, $2) }
  | HEAD LPAR expr RPAR     { Head $3 }
  | TAIL LPAR expr RPAR     { Tail $3 }
  | PTFIX IDENT FLECH expr  { PtFix($2, $4) }
  | atom                    { $1 }

atom:
    IDENT                  { Var $1 }
  | INT                    { N $1 }
  | LBRA list_items RBRA   { List $2 }
  | FUN IDENT FLECH expr   { Abs ($2, $4) }
  | LPAR expr RPAR         { $2 }

list_items:
                            { [] }
  | expr                    { [$1] }
  | expr VIR list_items     { $1 :: $3 }
