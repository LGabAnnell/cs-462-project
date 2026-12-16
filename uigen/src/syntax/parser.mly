%{
open Ast

let located (value : 'a) =
  { value; span = Some { start_pos = Parsing.symbol_start_pos (); end_pos = Parsing.symbol_end_pos () } }

let rhs_located (index : int) (value : 'a) =
  { value; span = Some { start_pos = Parsing.rhs_start_pos index; end_pos = Parsing.rhs_end_pos index } }

let rhs_range (first : int) (last : int) (value : 'a) =
  { value; span = Some { start_pos = Parsing.rhs_start_pos first; end_pos = Parsing.rhs_end_pos last } }
%}

%token LET EVENT RENDER IN IF THEN ELSE FN
%token INT_TYPE BOOL_TYPE STRING_TYPE UI_TYPE UNIT_TYPE LIST_TYPE BEHAVIOUR_TYPE EVENT_TYPE
%token TRUE FALSE
%token <int64> INTEGER
%token MIN_MAG
%token <Builtin.t> BUILTIN1 BUILTIN2 BUILTIN3
%token <string> IDENTIFIER STRING
%token LPAREN RPAREN LBRACKET RBRACKET COLON SEMICOLON
%token ASSIGN ARROW PLUS MINUS STAR EQUAL LESS CARET EOF

/* Greedy expression bodies must shift operators and following atoms before
   reducing an enclosing expression. The grammar levels below determine the
   actual operator precedence and associativity. */
%nonassoc EXPR_BOUNDARY
%nonassoc EQUAL LESS PLUS MINUS CARET STAR LET IF FN TRUE FALSE INTEGER MIN_MAG IDENTIFIER STRING LPAREN LBRACKET BUILTIN1 BUILTIN2 BUILTIN3

%start program
%type <Ast.program> program

%%

program:
  declarations RENDER expression EOF { { declarations = $1; render = $3 } }
;

declarations:
  /* empty */ { [] }
| declaration declarations { $1 :: $2 }
;

declaration:
  LET IDENTIFIER annotation ASSIGN expression { Let (rhs_located 2 $2, $3, $5) }
| EVENT IDENTIFIER COLON typ { Event_declaration (rhs_located 2 $2, $4) }
;

annotation:
  /* empty */ { None }
| COLON typ { Some $2 }
;

typ:
  type_prefix { $1 }
| type_prefix ARROW typ { located (Arrow ($1.value, $3.value)) }
;

type_prefix:
  INT_TYPE { located Int }
| BOOL_TYPE { located Bool }
| STRING_TYPE { located String }
| UI_TYPE { located UI }
| UNIT_TYPE { located Unit }
| LIST_TYPE type_prefix { located (List $2.value) }
| BEHAVIOUR_TYPE type_prefix { located (Behaviour $2.value) }
| EVENT_TYPE type_prefix { located (Event $2.value) }
| LPAREN typ RPAREN { located $2.value }
;

expression:
  comparison %prec EXPR_BOUNDARY { $1 }
;

comparison:
  concatenation { $1 }
| comparison EQUAL concatenation { located (Binary (Equal, $1, $3)) }
| comparison LESS concatenation { located (Binary (Less_than, $1, $3)) }
;

concatenation:
  addition %prec EXPR_BOUNDARY { $1 }
| addition CARET concatenation { located (Binary (Concat, $1, $3)) }
;

addition:
  multiplication %prec EXPR_BOUNDARY { $1 }
| addition PLUS multiplication %prec EXPR_BOUNDARY { located (Binary (Add, $1, $3)) }
| addition MINUS multiplication %prec EXPR_BOUNDARY { located (Binary (Subtract, $1, $3)) }
;

multiplication:
  application %prec EXPR_BOUNDARY { $1 }
| MINUS INTEGER { located (Literal (Integer (Int64.neg $2))) }
| MINUS MIN_MAG { located (Literal (Integer (Int64.neg (Int64.shift_left 1L 62)))) }
| multiplication STAR application %prec EXPR_BOUNDARY { located (Binary (Multiply, $1, $3)) }
| multiplication STAR MINUS INTEGER { located (Binary (Multiply, $1, rhs_range 3 4 (Literal (Integer (Int64.neg $4))))) }
| multiplication STAR MINUS MIN_MAG { located (Binary (Multiply, $1, rhs_range 3 4 (Literal (Integer (Int64.neg (Int64.shift_left 1L 62)))))) }
;

application:
  atom { $1 }
| application atom { located (Apply ($1, $2)) }
;

atom:
  INTEGER { located (Literal (Integer $1)) }
| MIN_MAG { raise (Integer_out_of_range "4611686018427387904") }
| BUILTIN1 atom { located (Builtin ($1, [$2])) }
| BUILTIN2 atom atom { located (Builtin ($1, [$2; $3])) }
| BUILTIN3 atom atom atom { located (Builtin ($1, [$2; $3; $4])) }
| LPAREN expression RPAREN { $2 }
| TRUE { located (Literal (Boolean true)) }
| FALSE { located (Literal (Boolean false)) }
| STRING { located (Literal (String_literal $1)) }
| LPAREN RPAREN { located (Literal Unit_literal) }
| IDENTIFIER { located (Identifier $1) }
| FN LPAREN IDENTIFIER COLON typ RPAREN ARROW expression { located (Lambda (rhs_located 3 $3, $5, $8)) }
| LET IDENTIFIER annotation ASSIGN expression IN expression { located (Let_in (rhs_located 2 $2, $3, $5, $7)) }
| IF expression THEN expression ELSE expression { located (If ($2, $4, $6)) }
| LBRACKET RBRACKET { located (List_literal []) }
| LBRACKET expressions RBRACKET { located (List_literal $2) }
;

expressions:
  expression { [$1] }
| expression SEMICOLON expressions { $1 :: $3 }
;
