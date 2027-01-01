%{

#include <stdio.h>
#include "grammar.tab.h"
#include "lex.yy.h"
#define YYERROR_VERBOSE
void yyerror(YYLTYPE * yylloc_param , yyscan_t yyscanner, const char *yymsgp);
%}
%locations
%pure-parser
%lex-param {void  *scanner}
%parse-param {void *scanner}

%token IDENT HASH_IDENT CT_IDENT CONST_IDENT CT_CONST_IDENT AT_IDENT
%token TYPE_IDENT CT_TYPE_IDENT AT_TYPE_IDENT
%token STRING_LITERAL CHAR_LITERAL INTEGER REAL BYTES TRUE FALSE NUL
%token INC_OP DEC_OP SHL_OP SHR_OP LE_OP GE_OP EQ_OP NE_OP AND_OP OR_OP
%token CT_AND_OP CT_OR_OP CT_CONCAT_OP CT_TERNARY ELVIS OPTELSE BANGBANG
%token MUL_ASSIGN DIV_ASSIGN MOD_ASSIGN ADD_ASSIGN SUB_ASSIGN SHL_ASSIGN
%token SHR_ASSIGN AND_ASSIGN XOR_ASSIGN OR_ASSIGN CT_CONCAT_ASSIGN
%token SCOPE ELLIPSIS DOTDOT IMPLIES LVEC RVEC BUILTIN

%token VOID BOOL CHAR ICHAR SHORT USHORT INT UINT LONG ULONG INT128 UINT128
%token FLOAT DOUBLE FLOAT16 BFLOAT IPTR UPTR SZ USZ FAULT ANY TYPEID UNTYPEDLIST

%token MODULE IMPORT ALIAS ATTRDEF ATTRMACRO TYPEDEF STRUCT UNION BITSTRUCT ENUM
%token CONSTDEF CONSTSET FAULTDEF INTERFACE FN MACRO
%token EXTERN CONST STATIC TLOCAL VAR INLINE
%token IF ELSE SWITCH CASE DEFAULT NEXTCASE WHILE DO FOR FOREACH FOREACH_R
%token BREAK CONTINUE RETURN DEFER TRY CATCH ASSERT ASM LENGTHOF

%token CT_ASSERT CT_ERROR CT_ECHO CT_INCLUDE CT_EXPAND CT_EXEC CT_FEATDEF
%token CT_IF CT_ELSE CT_ENDIF CT_SWITCH CT_CASE CT_DEFAULT CT_ENDSWITCH
%token CT_FOR CT_ENDFOR CT_FOREACH CT_ENDFOREACH
%token CT_DEFINED CT_EMBED CT_EVAL CT_FEAT CT_FEATURE CT_REFLECT CT_STRINGIFY
%token CT_TYPEFROM CT_TYPEOF CT_VAARG

/*
 * Conflict resolution, lowest level first. Tokens on a higher level than a
 * rule are shifted, tokens on a lower level make the rule reduce.
 * PREFER_SHIFT   - greedy: lambda bodies, macro body blocks, etc.
 * '{', TYPE_END  - "(Type) {" is always a compound literal, never a cast.
 * BLOCK_START    - a statement starting with '{' is always a block.
 */
%nonassoc PREFER_SHIFT
%nonassoc '{'
%nonassoc TYPE_END BLOCK_START
%nonassoc '.' '[' '*' '?' INC_OP DEC_OP BANGBANG '(' '~' '!' '/' '%'
%nonassoc SHL_OP SHR_OP ELVIS OPTELSE '&' '^' '|' CT_CONCAT_OP '+' '-'
%nonassoc LE_OP GE_OP EQ_OP NE_OP '<' '>' AND_OP CT_AND_OP OR_OP CT_OR_OP
%nonassoc CT_TERNARY MUL_ASSIGN DIV_ASSIGN MOD_ASSIGN ADD_ASSIGN
%nonassoc SUB_ASSIGN SHL_ASSIGN SHR_ASSIGN AND_ASSIGN XOR_ASSIGN OR_ASSIGN
%nonassoc CT_CONCAT_ASSIGN '=' ')' CONST_IDENT IDENT AT_IDENT

%start translation_unit
%%

/* Contracts and doc comments, <* ... *>, are skipped by the lexer. */

translation_unit
	: top_level_decls
	| module_sections
	;

module_sections
	: module top_level_decls
	| module_sections module top_level_decls
	;

module
	: MODULE module_path opt_generic_decl opt_attributes ';'
	;

module_path
	: IDENT
	| module_path SCOPE IDENT
	;

empty
	: /* empty */ %prec PREFER_SHIFT
	;

opt_comma
	: ','
	| empty
	;

top_level_decls
	: top_level_decls top_level_decl
	| empty
	;

top_level_decl
	: import_decl
	| alias_declaration
	| attrdef_declaration
	| typedef_declaration
	| struct_declaration
	| bitstruct_declaration
	| enum_declaration
	| constset_declaration
	| fault_declaration
	| interface_declaration
	| macro_declaration
	| func_definition
	| const_declaration
	| global_declaration
	| TLOCAL global_declaration
	| EXTERN func_signature ';'
	| EXTERN const_name ';'
	| EXTERN global_declaration
	| EXTERN TLOCAL global_declaration
	| ct_assert_stmt
	| ct_error_stmt
	| ct_echo_stmt
	| ct_expand_stmt
	| ct_include_decl
	| ct_exec_decl
	| ct_featdef_decl
	;

import_decl
	: IMPORT import_paths ';'
	;

import_paths
	: module_path at_idents
	| import_paths ',' module_path at_idents
	;

at_idents
	: at_idents AT_IDENT
	| empty
	;

/* Generics */

opt_generic_decl
	: '<' generic_params '>'
	| '<' '.' generic_extension '>'
	| empty
	;

generic_params
	: generic_param
	| generic_params ',' generic_param
	;

generic_param
	: TYPE_IDENT
	| CONST_IDENT
	| type CONST_IDENT
	;

generic_extension
	: IDENT
	| AT_IDENT
	| CONST_IDENT
	| TYPE_IDENT
	;

generic_args
	: '{' '}'
	| '{' expr_list opt_comma '}'
	;

/* Attributes */

opt_attributes
	: opt_attributes attribute
	| empty
	;

attribute
	: attribute_name
	| attribute_name '(' attr_params ')'
	;

attribute_name
	: AT_IDENT
	| AT_TYPE_IDENT
	| path AT_TYPE_IDENT
	;

attr_params
	: attr_param
	| attr_params ',' attr_param
	;

attr_param
	: constant_expr
	| overload_operator
	;

overload_operator
	: '+'
	| '-'
	| '~'
	| '<'
	| EQ_OP
	| mult_op
	| shift_op
	| bit_op
	| op_assign
	| '[' ']'
	| '[' ']' '='
	| '&' '[' ']'
	;

/* Declarations */

alias_declaration
	: ALIAS alias_name opt_generic_decl opt_attributes '=' alias_target ';'
	;

alias_name
	: TYPE_IDENT
	| ident_expr
	;

alias_target
	: expr
	| func_type
	| MODULE module_path
	;

func_type
	: FN optional_type fn_parameter_list opt_attributes
	;

attrdef_declaration
	: attrdef AT_TYPE_IDENT opt_attr_params opt_generic_decl opt_attributes ';'
	| attrdef AT_TYPE_IDENT opt_attr_params opt_generic_decl opt_attributes '=' attribute_list opt_comma ';'
	;

attrdef
	: ATTRDEF
	| ATTRMACRO
	;

opt_attr_params
	: '(' parameters opt_comma ')'
	| empty
	;

attribute_list
	: attribute
	| attribute_list ',' attribute
	;

typedef_declaration
	: TYPEDEF TYPE_IDENT opt_interface_impl opt_generic_decl opt_attributes '=' opt_inline optional_type opt_attributes ';'
	;

opt_inline
	: INLINE
	| empty
	;

opt_interface_impl
	: '(' ')'
	| '(' type_list opt_comma ')'
	| empty
	;

type_list
	: type
	| type_list ',' type
	;

struct_declaration
	: struct_or_union TYPE_IDENT opt_interface_impl opt_generic_decl opt_attributes struct_body
	;

struct_or_union
	: STRUCT
	| UNION
	;

struct_body
	: '{' struct_members '}'
	;

struct_members
	: struct_members struct_member
	| empty
	;

struct_member
	: type identifier_list opt_attributes ';'
	| INLINE type IDENT opt_attributes ';'
	| struct_or_union opt_ident opt_attributes struct_body
	| BITSTRUCT opt_ident ':' type_no_generics opt_attributes bitstruct_body
	;

identifier_list
	: IDENT
	| identifier_list ',' IDENT
	;

opt_ident
	: IDENT
	| empty
	;

bitstruct_declaration
	: BITSTRUCT TYPE_IDENT opt_interface_impl ':' type_no_generics opt_generic_decl opt_attributes bitstruct_body
	;

bitstruct_body
	: '{' '}'
	| '{' bitstruct_defs '}'
	| '{' bitstruct_simple_defs '}'
	;

bitstruct_defs
	: bitstruct_def
	| bitstruct_defs bitstruct_def
	;

bitstruct_def
	: base_type IDENT ':' constant_expr opt_attributes ';'
	| base_type IDENT ':' constant_expr DOTDOT constant_expr opt_attributes ';'
	;

bitstruct_simple_defs
	: base_type IDENT opt_attributes ';'
	| bitstruct_simple_defs base_type IDENT opt_attributes ';'
	;

enum_declaration
	: ENUM TYPE_IDENT opt_interface_impl opt_enum_spec opt_generic_decl opt_attributes '{' enum_constants opt_comma '}'
	;

opt_enum_spec
	: ':' type_no_generics
	| ':' enum_params
	| ':' type_no_generics enum_params
	| empty
	;

enum_params
	: '(' ')'
	| '(' enum_param_list opt_comma ')'
	;

enum_param_list
	: type IDENT opt_attributes
	| enum_param_list ',' type IDENT opt_attributes
	;

enum_constants
	: enum_constant
	| enum_constants ',' enum_constant
	;

enum_constant
	: CONST_IDENT opt_attributes
	| CONST_IDENT opt_attributes generic_args
	;

constset_declaration
	: constset TYPE_IDENT opt_interface_impl opt_constset_type opt_generic_decl opt_attributes '{' '}'
	| constset TYPE_IDENT opt_interface_impl opt_constset_type opt_generic_decl opt_attributes '{' constset_values opt_comma '}'
	;

constset
	: CONSTDEF
	| CONSTSET
	;

opt_constset_type
	: ':' opt_inline type_no_generics
	| empty
	;

constset_values
	: constset_value
	| constset_values ',' constset_value
	;

constset_value
	: CONST_IDENT opt_attributes
	| CONST_IDENT opt_attributes '=' constant_expr
	;

/* The IDENT is the contextual keyword 'excuse' */
fault_declaration
	: FAULTDEF faults opt_comma ';'
	| IDENT faults opt_comma ';'
	| IDENT '{' faults opt_comma '}'
	;

faults
	: CONST_IDENT opt_attributes
	| faults ',' CONST_IDENT opt_attributes
	;

interface_declaration
	: INTERFACE TYPE_IDENT opt_interface_parents opt_generic_decl opt_attributes '{' interface_methods '}'
	;

opt_interface_parents
	: ':' interface_parents
	| empty
	;

interface_parents
	: type_no_generics
	| interface_parents ',' type_no_generics
	;

interface_methods
	: interface_methods func_signature ';'
	| empty
	;

const_declaration
	: const_name '=' expr ';'
	;

const_name
	: CONST CONST_IDENT opt_generic_decl opt_attributes
	| CONST optional_type CONST_IDENT opt_generic_decl opt_attributes
	;

global_declaration
	: optional_type IDENT opt_generic_decl opt_attributes opt_init ';'
	| optional_type IDENT ',' identifier_list opt_generic_decl opt_attributes ';'
	;

ct_include_decl
	: CT_INCLUDE constant_expr opt_attributes ';'
	;

ct_exec_decl
	: CT_EXEC '(' constant_expr ')' opt_attributes ';'
	| CT_EXEC '(' constant_expr ',' '{' ct_exec_args '}' ')' opt_attributes ';'
	| CT_EXEC '(' constant_expr ',' '{' ct_exec_args '}' ',' constant_expr ')' opt_attributes ';'
	;

ct_exec_args
	: constant_expr_list opt_comma
	| empty
	;

ct_featdef_decl
	: CT_FEATDEF CONST_IDENT opt_init ';'
	;

/* Functions and macros */

func_definition
	: func_signature ';'
	| func_signature func_body
	;

func_signature
	: FN func_header fn_parameter_list opt_generic_decl opt_attributes
	;

func_header
	: optional_type IDENT
	| optional_type type '.' IDENT
	;

macro_declaration
	: MACRO macro_header '(' macro_params ')' opt_generic_decl opt_attributes func_body
	;

macro_header
	: macro_name
	| type '.' macro_name
	| optional_type macro_name
	| optional_type type '.' macro_name
	;

macro_name
	: IDENT
	| AT_IDENT
	;

macro_params
	: opt_parameters
	| opt_parameters ';' AT_IDENT
	| opt_parameters ';' AT_IDENT fn_parameter_list
	;

/* A short body ending with a trailing macro body has no ';' */
func_body
	: compound_statement
	| IMPLIES expr ';'
	| IMPLIES macro_body_call
	;

fn_parameter_list
	: '(' opt_parameters ')'
	;

opt_parameters
	: parameters opt_comma
	| empty
	;

parameters
	: parameter
	| parameters ',' parameter
	;

parameter
	: ELLIPSIS
	| parameter_decl opt_attributes
	| parameter_decl opt_attributes '=' expr
	| parameter_decl opt_attributes '=' ELLIPSIS
	;

parameter_decl
	: parameter_name
	| IDENT ELLIPSIS
	| type %prec PREFER_SHIFT
	| type parameter_name
	| type ELLIPSIS %prec PREFER_SHIFT
	| type ELLIPSIS parameter_name
	;

parameter_name
	: IDENT
	| '&' IDENT
	| HASH_IDENT
	| CT_IDENT
	;

/* Types */

path
	: IDENT SCOPE
	| path IDENT SCOPE
	;

base_type
	: VOID
	| BOOL
	| CHAR
	| ICHAR
	| SHORT
	| USHORT
	| INT
	| UINT
	| LONG
	| ULONG
	| INT128
	| UINT128
	| FLOAT
	| DOUBLE
	| FLOAT16
	| BFLOAT
	| IPTR
	| UPTR
	| SZ
	| USZ
	| FAULT
	| ANY
	| TYPEID
	| UNTYPEDLIST
	| TYPE_IDENT
	| path TYPE_IDENT
	| CT_TYPE_IDENT
	| CT_TYPEOF '(' expr ')'
	| CT_TYPEFROM '(' expr ')'
	;

type_suffix
	: '*'
	| '[' ']'
	| '[' '*' ']'
	| '[' expr ']'
	| LVEC '*' RVEC
	| LVEC expr RVEC %prec PREFER_SHIFT
	| LVEC expr ':' IDENT RVEC %prec PREFER_SHIFT
	;

type_no_generics
	: base_type
	| type_no_generics type_suffix
	;

type
	: base_type
	| type type_suffix
	| type generic_args
	;

optional_type
	: type %prec PREFER_SHIFT
	| type '?'
	;

/* A statement starting with "{" is a block, see block_start. */
compound_statement
	: block_start block
	;

block_start
	: /* empty */ %prec BLOCK_START
	;

/* Used directly where no expression can start, so no block_start is needed. */
block
	: '{' '}'
	| '{' statement_list '}'
	;

/* Expressions, lowest precedence last */

/* Reduced after "(Type)" unless a cast operand follows, which cannot be '{'. */
type_end
	: /* empty */ %prec TYPE_END
	;

base_expr
	: string_expr
	| bytes_expr
	| INTEGER
	| REAL
	| CHAR_LITERAL
	| TRUE
	| FALSE
	| NUL
	| ident_expr
	| path ident_expr
	| CT_IDENT
	| CT_CONST_IDENT /* asm register */
	| HASH_IDENT
	| BUILTIN IDENT
	| BUILTIN CONST_IDENT
	| type SCOPE IDENT
	| type SCOPE TYPEID
	| type '.' access_ident
	| '(' expr ')'
	| '(' optional_type ')' type_end %prec PREFER_SHIFT
	| '(' optional_type ')' type_end initializer_list
	| initializer_list
	| lambda_decl compound_statement
	| lambda_decl IMPLIES expr
	| ct_eval
	| CT_REFLECT '(' expr ')'
	| CT_STRINGIFY '(' expr ')'
	| CT_FEATURE '(' expr ')'
	| CT_FEAT '(' expression_list ')'
	| CT_DEFINED '(' ')'
	| CT_DEFINED '(' expression_list opt_comma ')'
	| CT_EMBED '(' constant_expr ')'
	| CT_EMBED '(' constant_expr ',' constant_expr ')'
	| CT_VAARG '.' IDENT /* len */
	| CT_VAARG '[' range_loc ']'
	| LENGTHOF '(' expr ')'
	;

ident_expr
	: IDENT
	| CONST_IDENT
	| AT_IDENT
	;

string_expr
	: STRING_LITERAL
	| string_expr STRING_LITERAL
	;

bytes_expr
	: BYTES
	| bytes_expr BYTES
	;

ct_eval
	: CT_EVAL '(' expr ')'
	;

lambda_decl
	: func_type
	| FN fn_parameter_list opt_attributes
	;

initializer_list
	: '{' '}'
	| '{' initializers opt_comma '}'
	;

initializers
	: initializer
	| initializers ',' initializer
	;

initializer
	: splat_expr
	| designator
	| designator '=' expr
	;

designator
	: designator_element
	| designator designator_element
	;

designator_element
	: '.' access_ident
	| '[' expr ']'
	| '[' expr DOTDOT expr ']'
	;

access_ident
	: ident_expr
	| CT_IDENT
	| CT_TYPE_IDENT
	| HASH_IDENT
	| ct_eval
	;

splat_expr
	: expr
	| ELLIPSIS CT_VAARG
	| ELLIPSIS CT_VAARG '[' range_expr ']'
	;

arg
	: splat_expr
	| arg_name ':' expr
	;

arg_name
	: IDENT
	| CT_IDENT
	| CT_TYPE_IDENT
	| HASH_IDENT
	| ct_eval
	;

args
	: arg
	| args ',' arg
	;

opt_args
	: args opt_comma
	| empty
	;

range_loc
	: expr
	| '^' expr
	;

range_expr
	: DOTDOT
	| range_loc DOTDOT
	| DOTDOT range_loc
	| ':' range_loc
	| range_loc DOTDOT range_loc
	| range_loc ':' range_loc
	;

subscript
	: '[' range_loc ']'
	| '[' range_expr ']'
	;

/* The attributes may be @pure, @inline and @noinline */
call_invocation
	: '(' opt_args ')' at_idents %prec PREFER_SHIFT
	;

macro_body_call
	: call_expr call_invocation block
	| call_expr '(' opt_args ';' parameters opt_comma ')' block
	;

call_expr
	: base_expr
	| macro_body_call
	| call_expr call_invocation %prec PREFER_SHIFT
	| call_expr generic_args
	| call_expr subscript
	| call_expr '.' subscript
	| call_expr '.' access_ident
	| call_expr INC_OP
	| call_expr DEC_OP
	| call_expr '~'
	| call_expr '!'
	| call_expr BANGBANG
	;

unary_expr
	: call_expr %prec PREFER_SHIFT
	| optional_type %prec PREFER_SHIFT
	| '(' optional_type ')' unary_expr
	| unary_op unary_expr
	;

unary_op
	: '&'
	| AND_OP
	| '*'
	| '+'
	| '-'
	| '~'
	| '!'
	| BANGBANG
	| INC_OP
	| DEC_OP
	;

mult_expr
	: unary_expr
	| mult_expr mult_op unary_expr
	;

mult_op
	: '*'
	| '/'
	| '%'
	;

shift_expr
	: mult_expr %prec PREFER_SHIFT
	| shift_expr shift_op mult_expr %prec PREFER_SHIFT
	;

shift_op
	: SHL_OP
	| SHR_OP
	;

bit_expr
	: shift_expr %prec PREFER_SHIFT
	| bit_expr bit_op shift_expr %prec PREFER_SHIFT
	;

bit_op
	: '&'
	| '^'
	| '|'
	;

orelse_expr
	: bit_expr %prec PREFER_SHIFT
	| bit_expr OPTELSE orelse_expr
	| bit_expr ELVIS orelse_expr
	;

additive_expr
	: orelse_expr
	| additive_expr additive_op orelse_expr
	;

additive_op
	: '+'
	| '-'
	| CT_CONCAT_OP
	;

relational_expr
	: additive_expr %prec PREFER_SHIFT
	| relational_expr relational_op additive_expr %prec PREFER_SHIFT
	;

relational_op
	: '<'
	| '>'
	| LE_OP
	| GE_OP
	| EQ_OP
	| NE_OP
	;

and_expr
	: relational_expr %prec PREFER_SHIFT
	| and_expr and_op relational_expr %prec PREFER_SHIFT
	;

and_op
	: AND_OP
	| CT_AND_OP
	;

or_expr
	: and_expr %prec PREFER_SHIFT
	| or_expr or_op and_expr %prec PREFER_SHIFT
	;

or_op
	: OR_OP
	| CT_OR_OP
	;

constant_expr
	: or_expr %prec PREFER_SHIFT
	| or_expr '?' expr ':' constant_expr
	| or_expr CT_TERNARY expr ':' constant_expr
	;

expr
	: constant_expr %prec PREFER_SHIFT
	| constant_expr assignment_op expr
	| ELLIPSIS expr
	;

assignment_op
	: '='
	| CT_CONCAT_ASSIGN
	| op_assign
	;

op_assign
	: ADD_ASSIGN
	| SUB_ASSIGN
	| MUL_ASSIGN
	| DIV_ASSIGN
	| MOD_ASSIGN
	| SHL_ASSIGN
	| SHR_ASSIGN
	| AND_ASSIGN
	| XOR_ASSIGN
	| OR_ASSIGN
	;

expr_list
	: expr
	| expr_list ',' expr
	;

constant_expr_list
	: constant_expr
	| constant_expr_list ',' constant_expr
	;

/* Variable declarations and conditions */

opt_init
	: '=' expr
	| empty
	;

var_decl
	: VAR IDENT opt_attributes '=' expr
	| VAR CT_IDENT opt_init
	| VAR CT_TYPE_IDENT opt_init
	;

local_decl_after_type
	: CT_IDENT opt_init
	| IDENT opt_attributes opt_init
	;

decl_or_expr
	: var_decl
	| optional_type local_decl_after_type
	| expr
	;

expression_list
	: decl_or_expr
	| expression_list ',' decl_or_expr
	;

opt_expression_list
	: expression_list
	| empty
	;

catch_unwrap
	: CATCH relational_exprs
	| CATCH IDENT '=' relational_exprs
	| CATCH optional_type IDENT '=' relational_exprs
	;

relational_exprs
	: relational_expr
	| relational_exprs ',' relational_expr
	;

try_unwrap
	: TRY relational_expr
	| TRY IDENT '=' relational_expr
	| TRY optional_type IDENT '=' relational_expr
	;

try_unwrap_chain
	: try_unwrap
	| try_unwrap_chain AND_OP try_unwrap
	| try_unwrap_chain AND_OP relational_expr
	;

unwrap
	: try_unwrap_chain
	| catch_unwrap
	;

cond
	: expression_list
	| unwrap
	| expression_list ',' unwrap
	;

paren_cond
	: '(' cond ')'
	;

/* Statements */

opt_stmt_list
	: statement_list
	| empty
	;

statement_list
	: statement
	| statement_list statement
	;

statement
	: compound_statement
	| ';'
	| expr ';'
	| var_decl ';'
	| const_declaration
	| declaration_stmt
	| return_stmt
	| if_stmt
	| while_stmt
	| do_stmt
	| for_stmt
	| foreach_stmt
	| switch_stmt
	| continue_stmt
	| break_stmt
	| nextcase_stmt
	| defer_stmt
	| assert_stmt
	| asm_block_stmt
	| ct_assert_stmt
	| ct_error_stmt
	| ct_echo_stmt
	| ct_expand_stmt
	| ct_if_stmt
	| ct_switch_stmt
	| ct_for_stmt
	| ct_foreach_stmt
	;

declaration_stmt
	: optional_type local_decls ';'
	| STATIC optional_type local_decls ';'
	| TLOCAL optional_type local_decls ';'
	;

local_decls
	: local_decl_after_type
	| local_name ',' local_names opt_attributes
	;

local_names
	: local_name
	| local_names ',' local_name
	;

local_name
	: IDENT
	| CT_IDENT
	;

return_stmt
	: RETURN ';'
	| RETURN expr ';'
	;

opt_label
	: CONST_IDENT ':'
	| empty
	;

if_stmt
	: IF opt_label paren_cond statement
	| IF opt_label paren_cond compound_statement else_part
	;

else_part
	: ELSE if_stmt
	| ELSE compound_statement
	;

while_stmt
	: WHILE opt_label paren_cond statement
	;

do_stmt
	: DO opt_label statement ';'
	| DO opt_label statement WHILE '(' expr ')' ';'
	;

for_stmt
	: FOR opt_label '(' opt_expression_list ';' ';' opt_expression_list ')' statement
	| FOR opt_label '(' opt_expression_list ';' cond ';' opt_expression_list ')' statement
	;

foreach_stmt
	: foreach opt_label '(' foreach_var ':' expr ')' statement
	| foreach opt_label '(' foreach_var ',' foreach_var ':' expr ')' statement
	;

foreach
	: FOREACH
	| FOREACH_R
	;

foreach_var
	: IDENT
	| '&' IDENT
	| optional_type IDENT
	| optional_type '&' IDENT
	;

/* The attribute may be @jump */
switch_stmt
	: SWITCH opt_label at_idents switch_body
	| SWITCH opt_label paren_cond at_idents switch_body
	;

switch_body
	: '{' case_stmts '}'
	;

case_stmts
	: case_stmts case_stmt
	| empty
	;

case_stmt
	: CASE case_expr ':' opt_stmt_list
	| DEFAULT ':' opt_stmt_list
	;

case_expr
	: expr
	| expr DOTDOT expr
	;

continue_stmt
	: CONTINUE ';'
	| CONTINUE CONST_IDENT ';'
	;

break_stmt
	: BREAK ';'
	| BREAK CONST_IDENT ';'
	;

nextcase_stmt
	: NEXTCASE ';'
	| NEXTCASE nextcase_target ';'
	| NEXTCASE CONST_IDENT ':' nextcase_target ';'
	;

nextcase_target
	: expr
	| DEFAULT
	;

defer_stmt
	: DEFER statement
	| DEFER TRY statement
	| DEFER CATCH statement
	| DEFER '(' CATCH IDENT ')' statement
	;

assert_stmt
	: ASSERT '(' expr_list opt_comma ')' ';'
	;

/* Inline asm, the attributes may be @pure, @align and @clobber(registers), 'emit' takes a single constant expression */

asm_block_stmt
	: ASM '(' expr ')' asm_attributes ';'
	| ASM asm_attributes '{' asm_stmts '}'
	;

asm_attributes
	: asm_attributes AT_IDENT
	| asm_attributes AT_IDENT '(' asm_args ')'
	| empty
	;

asm_stmts
	: asm_stmts asm_stmt
	| empty
	;

asm_stmt
	: CONST_IDENT ':'
	| asm_instr ';'
	| asm_instr asm_args opt_comma ';'
	;

asm_instr
	: asm_mnemonic
	| asm_instr '.' IDENT
	;

asm_mnemonic
	: IDENT
	| INT
	;

asm_args
	: asm_arg
	| asm_args ',' asm_arg
	;

asm_arg
	: expr
	| '[' expr ']'
	;

/* Compile time statements */

ct_assert_stmt
	: CT_ASSERT constant_expr ';'
	| CT_ASSERT constant_expr ':' constant_expr_list ';'
	;

ct_error_stmt
	: CT_ERROR constant_expr_list ';'
	;

ct_echo_stmt
	: CT_ECHO constant_expr ';'
	;

ct_expand_stmt
	: CT_EXPAND '(' expr ')' opt_attributes ';'
	;

ct_if_stmt
	: CT_IF expr ':' opt_stmt_list CT_ENDIF
	| CT_IF expr ':' opt_stmt_list CT_ELSE opt_stmt_list CT_ENDIF
	;

ct_switch_stmt
	: CT_SWITCH ':' ct_case_stmts CT_ENDSWITCH
	| CT_SWITCH constant_expr ':' ct_case_stmts CT_ENDSWITCH
	;

ct_case_stmts
	: ct_case_stmts ct_case_stmt
	| empty
	;

ct_case_stmt
	: CT_CASE case_expr ':' opt_stmt_list
	| CT_DEFAULT ':' opt_stmt_list
	;

ct_for_stmt
	: CT_FOR opt_expression_list ';' expr ';' opt_expression_list ':' opt_stmt_list CT_ENDFOR
	;

ct_foreach_stmt
	: CT_FOREACH CT_IDENT ':' expr ':' opt_stmt_list CT_ENDFOREACH
	| CT_FOREACH CT_IDENT ',' CT_IDENT ':' expr ':' opt_stmt_list CT_ENDFOREACH
	;

%%

void yyerror(YYLTYPE * yylloc_param , yyscan_t yyscanner, const char *yymsgp)
{
	fflush(stdout);
	printf(":%d:%d:\n%*s\n%*s\n", yylloc_param->first_line,
		yylloc_param->first_column,
		yylloc_param->first_column, "^", yylloc_param->first_column, yymsgp);
}

int main(int argc, char *argv[])
{
	int rc;
	yyscan_t scanner;
	rc = yylex_init (&scanner);
	if(rc) {
		printf(" Failed to initialize the scanner: %d\n", rc);
		return rc;
	}
	rc = yyparse (scanner);
	yylex_destroy (scanner);
	printf(" -> yyparse return %d\n", rc);
	return rc;
}
