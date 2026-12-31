// Copyright (c) 2026 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.

#include "sema_internal.h"

#define MAX_TRACKED_VARIABLES 64
#define MAX_TRACKED_GLOBALS 8
#define MAX_LOOP_PASSES 8
#define MAX_FUNCTION_LOOP_PASSES 64
#define MAX_SCOPES 64
#define FUNCTION_SCOPE 0
#define BIT_SET(_x, _bit) (((_x) >> (_bit)) & 1)
#define BOOLTOVAL(_x) ((_x) ? SA_POSITIVE : SA_ZERO)

typedef uint64_t SABitSet;
typedef int SAVariableIndex;

typedef struct
{
	SABitSet known_zero;
	SABitSet known_not_zero;
	SABitSet known_not_negative;
	SABitSet known_not_positive;
	SABitSet holds_unchecked_param;
	SABitSet offset_from_null;
	SABitSet holds_local_address;
	SABitSet globals_holding_local_address;
	SABitSet holds_dropped_pointer;
	SourceLocId local_address_store_locs[MAX_TRACKED_GLOBALS];
	SABitSet exited_scopes;
	bool is_dead;
	bool optional_maybe_has_excuse;
} SAState;

typedef enum
{
	SA_NEGATIVE = 1,
	SA_ZERO = 2,
	SA_POSITIVE = 4,
	SA_UNKNOWN = 7,
} SAValue;

typedef enum
{
	SA_REPORT_ALL,
	SA_REPORT_ONLY_CERTAIN,
	SA_REPORT_NOTHING,
} SAReportLevel;

typedef struct SAJumpTarget_
{
	Ast *stmt;
	SAState state_at_break;
	SAState state_at_continue;
	SAState state_at_nextcase;
	int current_case;
	int scope;
	struct SAJumpTarget_ *outer;
} SAJumpTarget;

typedef struct SAInlinedCall_
{
	BlockExit **block_exit;
	SourceLocId call_loc;
	SAState state_at_return;
	SAState *state_if_optional_has_excuse;
	SAValue return_value;
	int scope;
	struct SAInlinedCall_ *outer;
} SAInlinedCall;

typedef struct
{
	bool skip_function;
	SAReportLevel report_level;
	int tracked_variable_count;
	int tracked_global_count;
	int loop_passes_used;
	int current_scope;
	SABitSet address_taken;
	SABitSet reported_globals;
	SourceLocId *reported_locations;
	DeclId tracked_variables[MAX_TRACKED_VARIABLES];
	int write_counts[MAX_TRACKED_VARIABLES];
	DeclId tracked_globals[MAX_TRACKED_GLOBALS];
	SAState state;
	SAState *state_if_optional_has_excuse;
	SAJumpTarget *jump_target;
	SAInlinedCall *inlined_call;
} SAContext;


static void sa_analyse_functions(Decl **functions);
static void sa_analyse_function(SAContext *c, Decl *func);
static void sa_analyse_stmt(SAContext *c, Ast *stmt);
static void sa_analyse_stmt_chain(SAContext *c, AstId ast_id);
static void sa_analyse_expr_stmt(SAContext *c, Expr *expr);
static void sa_analyse_return(SAContext *c, Ast *stmt);
static void sa_analyse_macro_return(SAContext *c, Ast *stmt);
static void sa_analyse_assert(SAContext *c, Expr *expr, Ast *stmt);
static void sa_analyse_if(SAContext *c, Ast *stmt);
static void sa_analyse_for(SAContext *c, Ast *stmt);
static void sa_analyse_switch(SAContext *c, Ast *stmt);
static SAValue sa_match_case(SAContext *c, Ast *stmt, Expr *cond, SAValue value);
static SAValue sa_compare_with_case_value(SAContext *c, BinaryOp op, Expr *cond, SAValue value, Expr *expr);
static void sa_analyse_nextcase(SAContext *c, Ast *stmt);
static void sa_analyse_break_continue(SAContext *c, Ast *stmt);
static SAValue sa_analyse_declare(SAContext *c, Decl *decl);
static void sa_analyse_loop_cond(SAContext *c, Expr *cond, SAState *state_after_loop);
static SAValue sa_compare_signs(BinaryOp op, SAValue left, SAValue right);
static SAValue sa_sign_after_arithmetic(BinaryOp op, SAValue left, SAValue right);
static bool sa_sign_compare_possible(BinaryOp op, bool truth, int left, int right);
static void sa_keep_possible_signs(BinaryOp op, bool truth, SAValue *left, SAValue *right);
static int sa_enter_scope(SAContext *c);
static void sa_leave_scope(SAContext *c, int scope);
static void sa_exit_to_scope(SAContext *c, int scope);
static bool sa_params_maybe_checked(SAContext *c);
static void sa_set_report_limit(SAContext *c, SAReportLevel level);
static bool sa_can_report_certain_errors(SAContext *c);
static bool sa_can_report_possible_errors(SAContext *c);
static void sa_set_optional_maybe_has_excuse(SAContext *c, SAState *state_if_optional_has_excuse);
static void sa_join_state_if_optional_has_excuse(SAContext *c, SAState *state_if_optional_has_excuse);

static SAValue sa_analyse_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_expr_that_maybe_has_excuse(SAContext *c, Expr *expr, SAState *state_if_optional_has_excuse);
static SAValue sa_analyse_rethrow_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_else_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_catch_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_try_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_try_chain_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_const_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_binary_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_call_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_ident_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_expr_list(SAContext *c, Expr **exprs);
static SAValue sa_analyse_unary_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_access_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_subscript_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_address_base(SAContext *c, Expr *expr);
static SAValue sa_analyse_macro_block(SAContext *c, Expr *expr);
static void sa_analyse_call_contracts(SAContext *c, Expr *expr, int *write_counts);
static SAValue sa_analyse_ternary_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_slice_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_make_slice_expr(SAContext *c, Expr *expr);
static SAState sa_analyse_loop_pass(SAContext *c, Ast *stmt, SAState state_at_loop_start, SAState *state_after_loop);
static void sa_analyse_index(SAContext *c, Expr *expr);
static void sa_check_negative_index(SAContext *c, Expr *index, SAValue value, bool is_len);

static bool sa_expr_is_null_const(Expr *expr);
static bool sa_error_at(SAContext *c, SourceLocId loc, const char *message);
static void sa_narrow_from_condition(SAContext *c, Expr *expr, bool truth);
static void sa_narrow_variable(SAContext *c, Expr *expr, SAValue value);
static void sa_narrow_from_comparison(SAContext *c, BinaryOp op, bool truth, Expr *left, Expr *right);
static bool sa_is_unchecked_param(SAContext *c, Expr *expr);
static bool sa_uses_only_unchecked_params(SAContext *c, Expr *expr, bool *has_param);
static bool sa_is_inside_local_variable(Expr *expr);
static bool sa_is_local_address(SAContext *c, Expr *expr);
static bool sa_is_null_or_offset_from_null(SAContext *c, Expr *expr);
static void sa_report_stored_local_addresses(SAContext *c);
static int sa_get_write_count(SAContext *c, Expr *expr);
static bool sa_is_dropped_pointer(SAContext *c, Expr *expr);
static void sa_set_pointer_dropped(SAContext *c, Expr *expr);
static void sa_check_dropped_pointer(SAContext *c, Expr *expr, SourceLocId loc, const char *message);
static void sa_check_dropped_argument(SAContext *c, Decl *param, Expr *arg);

INLINE bool sa_condition_can_narrow(Expr *expr);
static bool sa_is_expect_builtin(Expr *expr);
INLINE bool sa_can_report_unchecked_param(SAContext *c, Expr *expr);
static void sa_set_tested_params_checked(SAContext *c, Expr *expr);
INLINE SAValue sa_negate_bool(SAValue value);
INLINE Expr *sa_flatten_expr(Expr *expr);
static bool sa_cast_keeps_sign(Expr *expr, SAValue value);
INLINE SAValue sa_value_of_decl_address(Decl *decl);

static SAState sa_join_states(SAState a, SAState b);
static bool sa_states_are_equal(SAState a, SAState b);
static SAVariableIndex sa_find_or_add_variable(SAContext *c, Decl *decl);
static void sa_set_variable_value(SAContext *c, SAVariableIndex variable_index, SAValue value);
static SAVariableIndex sa_find_variable(SAContext *c, Decl *decl);
static SAVariableIndex sa_find_variable_unless_address_taken(SAContext *c, Decl *decl);
static SAValue sa_simplify_value_for_type(Expr *expr, SAValue value);
static SAJumpTarget *sa_find_jump_target(SAContext *c, AstId stmt);

void sema_static_analysis(void)
{
	FOREACH(Module *, module, compiler.context.module_list)
	{
		FOREACH(CompilationUnit *, unit, module->units)
		{
			sa_analyse_functions(unit->functions);
			sa_analyse_functions(unit->methods);
			sa_analyse_functions(unit->lambdas);
		}
	}
}

static void sa_analyse_functions(Decl **functions)
{
	SAContext context = { .reported_locations = NULL };
	FOREACH(Decl *, func, functions)
	{
		if (func->decl_kind != DECL_FUNC || !func->func_decl.body || !func->is_body_checked) continue;
		if (!func->is_live || func->func_decl.attr_noanalysis) continue;
		sa_analyse_function(&context, func);
	}
}

static void sa_analyse_function(SAContext *c, Decl *func)
{
	c->skip_function = false;
	c->state = (SAState) { .is_dead = false };
	c->address_taken = 0;
	c->tracked_variable_count = 0; // No slots in use
	c->report_level = SA_REPORT_ALL;
	c->jump_target = NULL;
	c->loop_passes_used = 0;
	c->current_scope = FUNCTION_SCOPE;
	c->tracked_global_count = 0;
	if (c->reported_locations) vec_resize(c->reported_locations, 0);
	c->reported_globals = 0;
	c->inlined_call = NULL;
	c->state_if_optional_has_excuse = NULL;

	FOREACH(Decl *, param, func->func_decl.signature.params)
	{
		if (!param) continue;
		SAVariableIndex variable_index = sa_find_or_add_variable(c, param);
		if (variable_index < 0) continue;
		sa_set_variable_value(c, variable_index, param->var.not_null ? SA_POSITIVE : SA_UNKNOWN);
		if (param->var.not_null) continue;
		if (func->docs)
		{
			c->state.holds_unchecked_param |= 1ULL << variable_index;
		}
	}
	Ast *body = astptr(func->func_decl.body);
	ASSERT(body->ast_kind == AST_COMPOUND_STMT);
	AstId next = body->compound_stmt.first_stmt;
	while (next)
	{
		Ast *stmt = astptr(next);
		next = stmt->next;
		sa_analyse_stmt(c, stmt);
		if (c->skip_function) break;
	}
	sa_report_stored_local_addresses(c);
}

static void sa_analyse_stmt(SAContext *c, Ast *stmt)
{
	if (!stmt || c->skip_function || c->state.is_dead) return;

	switch (stmt->ast_kind)
	{
		case AST_DEFER_STMT:
		case AST_NOP_STMT:
			return;
		case AST_CT_COMPOUND_STMT:
			sa_analyse_stmt_chain(c, stmt->ct_compound_stmt);
			return;
		case AST_COMPOUND_STMT:
			sa_analyse_stmt_chain(c, stmt->compound_stmt.first_stmt);
			return;
		case AST_EXPR_STMT:
			sa_analyse_expr_stmt(c, stmt->expr_stmt);
			return;
		case AST_DECLARE_STMT:
			sa_analyse_declare(c, stmt->declare_stmt);
			return;
		case AST_DECLS_STMT:
		{
			FOREACH(Decl *, decl, stmt->decls_stmt) sa_analyse_declare(c, decl);
			return;
		}
		case AST_RETURN_STMT:
			sa_analyse_return(c, stmt);
			return;
		case AST_BLOCK_EXIT_STMT:
			sa_analyse_macro_return(c, stmt);
			return;
		case AST_ASSERT_STMT:
			sa_analyse_assert(c, exprptr(stmt->assert_stmt.expr), stmt);
			return;
		case AST_IF_STMT:
			sa_analyse_if(c, stmt);
			return;
		case AST_FOR_STMT:
			sa_analyse_for(c, stmt);
			return;
		case AST_SWITCH_STMT:
			sa_analyse_switch(c, stmt);
			return;
		case AST_NEXTCASE_STMT:
			sa_analyse_nextcase(c, stmt);
			return;
		case AST_BREAK_STMT:
		case AST_CONTINUE_STMT:
			sa_analyse_break_continue(c, stmt);
			return;
		case AST_CT_ASSERT:
		case AST_CT_ECHO_STMT:
		case AST_CT_ELSE_STMT:
		case AST_CT_EXPAND_STMT:
		case AST_CT_FOREACH_STMT:
		case AST_CT_FOR_STMT:
		case AST_CT_IF_STMT:
		case AST_CT_SWITCH_STMT:
		case AST_CT_TYPE_ASSIGN_STMT:
		case AST_POISONED:
		case AST_FOREACH_STMT:
		case AST_CASE_STMT:
		case AST_DEFAULT_STMT:
			UNREACHABLE_VOID;
		case AST_ASM_BLOCK_STMT:
		case AST_ASM_LABEL:
		case AST_ASM_STMT:
			c->skip_function = true;
			return;
	}
	UNREACHABLE_VOID;
}

static void sa_analyse_stmt_chain(SAContext *c, AstId ast_id)
{
	SAState *outer_state_if_optional_has_excuse = c->state_if_optional_has_excuse;
	c->state_if_optional_has_excuse = NULL;
	while (ast_id)
	{
		Ast *ast = astptr(ast_id);
		sa_analyse_stmt(c, ast);
		ast_id = ast->next;
	}
	c->state_if_optional_has_excuse = outer_state_if_optional_has_excuse;
}

static void sa_analyse_expr_stmt(SAContext *c, Expr *expr)
{
	sa_analyse_expr(c, expr);
}

static SAValue sa_analyse_declare(SAContext *c, Decl *decl)
{
	if (!decl || decl->decl_kind != DECL_VAR) return SA_UNKNOWN;
	// Only handle locals and params excluding tlocal and static.
	if ((decl->var.kind != VARDECL_LOCAL && decl->var.kind != VARDECL_PARAM) || decl->var.is_static || decl->var.is_threadlocal) return SA_UNKNOWN;
	Expr *init = decl->var.init_expr;
	SAValue value;
	bool is_null_or_offset_from_null = init && sa_is_null_or_offset_from_null(c, init);
	if (init)
	{
		value = sa_analyse_expr(c, init);
	}
	else
	{
		value = decl->var.no_init ? SA_UNKNOWN : SA_ZERO;
	}
	SAVariableIndex variable_index = sa_find_or_add_variable(c, decl);
	if (variable_index >= 0)
	{
		bool is_unchecked_param = init && sa_is_unchecked_param(c, init);
		bool is_local_address = init && sa_is_local_address(c, init);
		bool is_dropped_pointer = init && sa_is_dropped_pointer(c, init);
		sa_set_variable_value(c, variable_index, value);
		if (is_unchecked_param) c->state.holds_unchecked_param |= 1ULL << variable_index;
		if (is_local_address) c->state.holds_local_address |= 1ULL << variable_index;
		if (is_null_or_offset_from_null) c->state.offset_from_null |= 1ULL << variable_index;
		if (is_dropped_pointer) c->state.holds_dropped_pointer |= 1ULL << variable_index;
	}
	return value;
}

static void sa_analyse_return(SAContext *c, Ast *stmt)
{
	Expr *expr = stmt->return_stmt.expr;
	SAState state_if_optional_has_excuse;
	sa_analyse_expr_that_maybe_has_excuse(c, expr, &state_if_optional_has_excuse);
	if (expr && sa_can_report_certain_errors(c) && sa_is_local_address(c, expr))
	{
		sa_error_at(c, expr->loc, "A pointer to a local variable will be invalid once the function returns. "
								  "Allocate the data on the heap or temp memory to return a pointer.");
	}
	int write_count = expr ? sa_get_write_count(c, expr) : 0;
	sa_analyse_stmt_chain(c, stmt->return_stmt.cleanup);
	if (expr && sa_get_write_count(c, expr) == write_count) sa_check_dropped_pointer(c, expr, expr->loc, "The returned pointer has already been dropped.");
	sa_report_stored_local_addresses(c);
	SAState state_if_optional_has_value = c->state;
	c->state = state_if_optional_has_excuse;
	sa_analyse_stmt_chain(c, stmt->return_stmt.cleanup_fail);
	sa_report_stored_local_addresses(c);
	c->state = sa_join_states(state_if_optional_has_value, c->state);
	sa_exit_to_scope(c, FUNCTION_SCOPE);
}

static SAInlinedCall *sa_find_inlined_call(SAContext *c, BlockExit **block_exit)
{
	SAInlinedCall *inlined_call = c->inlined_call;
	while (inlined_call && inlined_call->block_exit != block_exit) inlined_call = inlined_call->outer;
	return inlined_call;
}

static void sa_analyse_macro_return(SAContext *c, Ast *stmt)
{
	SAInlinedCall *inlined_call = sa_find_inlined_call(c, stmt->return_stmt.block_exit_ref);
	if (!inlined_call)
	{
		c->skip_function = true;
		return;
	}
	SAState state_if_optional_has_excuse;
	SAValue value = sa_analyse_expr_that_maybe_has_excuse(c, stmt->return_stmt.expr, &state_if_optional_has_excuse);
	sa_analyse_stmt_chain(c, stmt->return_stmt.cleanup);
	if (!c->state.is_dead)
	{
		inlined_call->return_value |= value;
		inlined_call->state_at_return = sa_join_states(inlined_call->state_at_return, c->state);
	}
	SAState state_if_optional_has_value = c->state;
	c->state = state_if_optional_has_excuse;
	sa_analyse_stmt_chain(c, stmt->return_stmt.cleanup_fail);
	sa_set_optional_maybe_has_excuse(c, inlined_call->state_if_optional_has_excuse);
	c->state = sa_join_states(state_if_optional_has_value, c->state);
	sa_exit_to_scope(c, inlined_call->scope);
}

static SAValue sa_analyse_macro_block(SAContext *c, Expr *expr)
{
	Decl *macro = expr->macro_block.macro;
	if (macro && macro->func_decl.attr_noanalysis)
	{
		c->skip_function = true;
		return SA_UNKNOWN;
	}
	int write_counts[MAX_PARAMS];
	FOREACH_IDX(i, Decl *, arg, expr->macro_block.arguments)
	{
		if (decl_is_defaulted_var(arg)) continue;
		if (arg->var.init_expr) sa_check_dropped_argument(c, arg, arg->var.init_expr);
		sa_analyse_declare(c, arg);
		if (i < MAX_PARAMS && arg->var.init_expr) write_counts[i] = sa_get_write_count(c, arg->var.init_expr);
	}
	SAInlinedCall inlined_call = { // NOLINT
		.block_exit = expr->macro_block.block_exit,
		.call_loc = expr->loc,
		.state_at_return.is_dead = true,
		.state_if_optional_has_excuse = c->state_if_optional_has_excuse,
		.scope = sa_enter_scope(c),
		.outer = c->inlined_call };
	c->inlined_call = &inlined_call;
	sa_analyse_stmt_chain(c, expr->macro_block.first_stmt);
	c->inlined_call = inlined_call.outer;
	if (!c->state.is_dead) inlined_call.return_value = SA_UNKNOWN;
	c->state = sa_join_states(inlined_call.state_at_return, c->state);
	sa_leave_scope(c, inlined_call.scope);
	FOREACH_IDX(param_index, Decl *, param, expr->macro_block.arguments)
	{
		Expr *arg = param->var.init_expr;
		if (param_index >= MAX_PARAMS || !arg || sa_get_write_count(c, arg) != write_counts[param_index]) continue;
		SAVariableIndex variable_index = sa_find_variable_unless_address_taken(c, param);
		if (variable_index < 0 || !BIT_SET(c->state.holds_unchecked_param, variable_index)) sa_narrow_variable(c, arg, SA_UNKNOWN);
		if (param->var.drop_param) sa_set_pointer_dropped(c, arg);
	}
	sa_set_tested_params_checked(c, expr);
	if (expr->macro_block.is_noreturn) sa_exit_to_scope(c, FUNCTION_SCOPE);
	return sa_simplify_value_for_type(expr, inlined_call.return_value);
}

static SAValue sa_simplify_value_for_type(Expr *expr, SAValue value)
{
	if (type_is_integer(type_flatten(expr->type))) return value ? value : SA_UNKNOWN;
	return value == SA_ZERO || value == SA_POSITIVE ? value : SA_UNKNOWN;
}

static SAValue sa_analyse_ternary_expr(SAContext *c, Expr *expr)
{
	Expr *cond = exprptr(expr->ternary_expr.cond);
	SAValue value = sa_analyse_expr(c, cond);
	bool can_narrow = sa_condition_can_narrow(cond);
	SAState state_after_cond = c->state;
	SAReportLevel old_report_level = c->report_level;
	if (value == SA_UNKNOWN) sa_set_report_limit(c, SA_REPORT_ONLY_CERTAIN);
	if (can_narrow) sa_narrow_from_condition(c, cond, true);
	if (value == SA_ZERO) c->state.is_dead = true;
	SAValue then_value = sa_analyse_expr(c, exprptr(expr->ternary_expr.then_expr));
	SAState then_state = c->state;
	c->state = state_after_cond;
	if (can_narrow) sa_narrow_from_condition(c, cond, false);
	if (value == SA_POSITIVE) c->state.is_dead = true;
	SAValue else_value = sa_analyse_expr(c, exprptr(expr->ternary_expr.else_expr));
	c->report_level = old_report_level;
	SAValue result = (then_state.is_dead ? 0 : then_value) | (c->state.is_dead ? 0 : else_value);
	bool optional_maybe_has_excuse = then_state.optional_maybe_has_excuse || c->state.optional_maybe_has_excuse;
	c->state = sa_join_states(then_state, c->state);
	c->state.optional_maybe_has_excuse = optional_maybe_has_excuse;
	return sa_simplify_value_for_type(expr, result);
}

static void sa_analyse_assert(SAContext *c, Expr *expr, Ast *stmt)
{
	if (c->skip_function) return;
	bool is_ensure = stmt->assert_stmt.is_ensure;
	SourceLocId loc = exprptr(stmt->assert_stmt.expr)->loc;
	Expr *inner = sa_flatten_expr(expr);
	if (is_ensure && inner->expr_kind == EXPR_BINARY && inner->binary_expr.operator == BINARYOP_AND)
	{
		sa_analyse_assert(c, exprptr(inner->binary_expr.left), stmt);
		sa_analyse_assert(c, exprptr(inner->binary_expr.right), stmt);
		return;
	}
	bool has_param = false;
	bool only_unchecked_params = sa_uses_only_unchecked_params(c, expr, &has_param) && has_param;
	SAValue value = sa_analyse_expr(c, expr);
	if (c->skip_function) return;
	bool was_dead = c->state.is_dead;
	if (value == SA_UNKNOWN && !is_ensure && only_unchecked_params && sa_can_report_possible_errors(c))
	{
		sa_error_at(c, loc, "This assertion may fail, check the value first or add an '@require'.");
	}
	if (sa_condition_can_narrow(expr)) sa_narrow_from_condition(c, expr, true);
	if (value == SA_ZERO) sa_exit_to_scope(c, FUNCTION_SCOPE);
	if (value == SA_UNKNOWN && !is_ensure) c->state.exited_scopes |= 1ULL << FUNCTION_SCOPE;
	if (value == SA_UNKNOWN && is_ensure && (!sa_condition_can_narrow(expr) || (sa_uses_only_unchecked_params(c, expr, &has_param) && has_param)))
	{
		c->state.exited_scopes |= 1ULL << (c->inlined_call ? c->inlined_call->scope : FUNCTION_SCOPE);
	}
	if (was_dead || c->report_level == SA_REPORT_NOTHING || !c->state.is_dead || (!is_ensure && expr_is_const(expr))) return;
	sa_error_at(c, loc, is_ensure ? exprptr(stmt->assert_stmt.message)->const_expr.bytes.ptr : "This assertion is always false.");
}

static void sa_analyse_if(SAContext *c, Ast *stmt)
{
	Expr *cond = exprptr(stmt->if_stmt.cond);
	SAValue value = sa_analyse_expr(c, cond);
	bool can_narrow = sa_condition_can_narrow(cond);
	SAState state_after_cond = c->state;
	SAReportLevel old_report_level = c->report_level;
	bool has_label = stmt->if_stmt.flow.label != 0;
	SAJumpTarget jump_target = { .stmt = stmt, .state_at_break.is_dead = true, .outer = c->jump_target };
	if (has_label) jump_target.scope = sa_enter_scope(c);
	c->jump_target = &jump_target;
	if (value == SA_UNKNOWN) sa_set_report_limit(c, SA_REPORT_ONLY_CERTAIN);
	if (can_narrow) sa_narrow_from_condition(c, cond, true);
	if (value == SA_ZERO) c->state.is_dead = true;
	sa_analyse_stmt(c, astptrzero(stmt->if_stmt.then_body));
	SAState then_state = sa_join_states(c->state, jump_target.state_at_break);
	jump_target.state_at_break = (SAState) { .is_dead = true };
	c->state = state_after_cond;
	if (can_narrow) sa_narrow_from_condition(c, cond, false);
	if (value == SA_POSITIVE) c->state.is_dead = true;
	sa_analyse_stmt(c, astptrzero(stmt->if_stmt.else_body));
	c->state = sa_join_states(c->state, jump_target.state_at_break);
	c->jump_target = jump_target.outer;
	c->report_level = old_report_level;
	c->state = sa_join_states(then_state, c->state);
	if (has_label) sa_leave_scope(c, jump_target.scope);
}

static SAState sa_analyse_loop_pass(SAContext *c, Ast *stmt, SAState state_at_loop_start, SAState *state_after_loop)
{
	Expr *cond = exprptrzero(stmt->for_stmt.cond);
	bool skip_first = stmt->for_stmt.flow.skip_first;
	SAReportLevel old_report_level = c->report_level;
	c->state = state_at_loop_start;
	c->jump_target->state_at_break = (SAState) { .is_dead = true };
	c->jump_target->state_at_continue = (SAState) { .is_dead = true };
	*state_after_loop = (SAState) { .is_dead = true };
	if (!skip_first) sa_analyse_loop_cond(c, cond, state_after_loop);
	sa_analyse_stmt(c, astptrzero(stmt->for_stmt.body));
	c->state = sa_join_states(c->state, c->jump_target->state_at_continue);
	if (stmt->for_stmt.incr) sa_analyse_expr(c, exprptr(stmt->for_stmt.incr));
	if (skip_first) sa_analyse_loop_cond(c, cond, state_after_loop);
	c->report_level = old_report_level;
	*state_after_loop = sa_join_states(*state_after_loop, c->jump_target->state_at_break);
	return c->state;
}

static void sa_analyse_loop_cond(SAContext *c, Expr *cond, SAState *state_after_loop)
{
	if (!cond) return;
	SAValue value = sa_analyse_expr(c, cond);
	bool can_narrow = sa_condition_can_narrow(cond);
	SAState state_after_cond = c->state;
	if (can_narrow) sa_narrow_from_condition(c, cond, false);
	if (value == SA_POSITIVE) c->state.is_dead = true;
	*state_after_loop = sa_join_states(*state_after_loop, c->state);
	c->state = state_after_cond;
	if (can_narrow) sa_narrow_from_condition(c, cond, true);
	if (value == SA_ZERO) c->state.is_dead = true;
	if (value == SA_UNKNOWN) sa_set_report_limit(c, SA_REPORT_ONLY_CERTAIN);
}


static void sa_analyse_for(SAContext *c, Ast *stmt)
{
	if (stmt->for_stmt.init) sa_analyse_expr(c, exprptr(stmt->for_stmt.init));
	SAJumpTarget jump_target = { .stmt = stmt, .scope = sa_enter_scope(c), .outer = c->jump_target };
	c->jump_target = &jump_target;
	SAReportLevel old_report_level = c->report_level;
	SAState state_before_loop = c->state;
	SAState state_at_loop_start = state_before_loop;
	SAState state_after_loop;
	// Don't report in loops
	c->report_level = SA_REPORT_NOTHING;
	for (int i = 0; i < MAX_LOOP_PASSES; i++)
	{
		if (++c->loop_passes_used > MAX_FUNCTION_LOOP_PASSES)
		{
			c->skip_function = true;
			break;
		}
		SABitSet address_taken = c->address_taken;
		SAState next_state_at_loop_start = sa_join_states(state_before_loop, sa_analyse_loop_pass(c, stmt, state_at_loop_start, &state_after_loop));
		next_state_at_loop_start.exited_scopes = state_before_loop.exited_scopes;
		next_state_at_loop_start.optional_maybe_has_excuse = state_before_loop.optional_maybe_has_excuse;
		// Fail or fixed point
		bool is_settled = c->address_taken == address_taken && sa_states_are_equal(next_state_at_loop_start, state_at_loop_start);
		if (c->skip_function || is_settled) break;
		state_at_loop_start = next_state_at_loop_start;
		// Fail since we reached the last
		if (i == MAX_LOOP_PASSES - 1) c->skip_function = true;
	}
	c->report_level = old_report_level;
	SAState state_after_pass = sa_analyse_loop_pass(c, stmt, state_at_loop_start, &state_after_loop);
	c->jump_target = jump_target.outer;
	c->state = state_after_loop;
	c->state.exited_scopes |= state_after_pass.exited_scopes;
	sa_leave_scope(c, jump_target.scope);
	bool loop_never_ends = c->state.is_dead && !state_before_loop.is_dead && c->state.exited_scopes == state_before_loop.exited_scopes;
	if (loop_never_ends) c->state.exited_scopes |= 1ULL << FUNCTION_SCOPE;
}

static void sa_analyse_switch(SAContext *c, Ast *stmt)
{
	Expr *cond = exprptrzero(stmt->switch_stmt.cond);
	SAValue value = cond ? sa_analyse_expr(c, cond) : SA_POSITIVE;
	if (cond) sa_set_tested_params_checked(c, VECLAST(cond->cond_expr));
	SAJumpTarget jump_target = { .stmt = stmt, .state_at_break.is_dead = true, .scope = sa_enter_scope(c), .outer = c->jump_target };
	c->jump_target = &jump_target;
	SAReportLevel old_report_level = c->report_level;
	sa_set_report_limit(c, SA_REPORT_ONLY_CERTAIN);
	SAState state_if_no_match = c->state;
	SAState state_entering_case = { .is_dead = true };
	SAState state_after_switch = { .is_dead = true };
	bool has_default = false;
	int last = vec_size(stmt->switch_stmt.cases) - 1;
	FOREACH_IDX(i, Ast *, case_stmt, stmt->switch_stmt.cases)
	{
		c->state = state_if_no_match;
		if (case_stmt->ast_kind == AST_DEFAULT_STMT)
		{
			has_default = true;
			for (int j = i + 1; j <= last; j++)
			{
				if (sa_match_case(c, stmt->switch_stmt.cases[j], cond, value) == SA_POSITIVE) c->state.is_dead = true;
			}
		}
		else
		{
			SAValue match = sa_match_case(c, case_stmt, cond, value);
			state_if_no_match = c->state;
			if (match == SA_ZERO) c->state.is_dead = true;
			if (match == SA_POSITIVE) state_if_no_match.is_dead = true;
		}
		state_entering_case = sa_join_states(state_entering_case, c->state);
		if (!case_stmt->case_stmt.body && i < last) continue;
		c->state = state_entering_case;
		jump_target.state_at_break = (SAState) { .is_dead = true };
		jump_target.state_at_nextcase = (SAState) { .is_dead = true };
		jump_target.current_case = i;
		sa_analyse_stmt(c, case_stmt->case_stmt.body);
		c->state = sa_join_states(c->state, jump_target.state_at_break);
		state_after_switch = sa_join_states(state_after_switch, c->state);
		state_entering_case = jump_target.state_at_nextcase;
	}
	c->jump_target = jump_target.outer;
	c->report_level = old_report_level;
	if (cond && !stmt->switch_stmt.flow.if_chain && type_flatten(cond->type)->type_kind == TYPE_ENUM) state_if_no_match.is_dead = true;
	c->state = has_default ? state_after_switch : sa_join_states(state_after_switch, state_if_no_match);
	sa_leave_scope(c, jump_target.scope);
}


static SAValue sa_match_case(SAContext *c, Ast *stmt, Expr *cond, SAValue value)
{
	Expr *expr = exprptr(stmt->case_stmt.expr);
	if (!cond)
	{
		SAValue match = sa_analyse_expr(c, expr);
		sa_set_tested_params_checked(c, expr);
		return match;
	}
	Expr *to_expr = exprptrzero(stmt->case_stmt.to_expr);
	if (!to_expr) return sa_compare_with_case_value(c, BINARYOP_EQ, cond, value, expr);
	SAValue above = sa_compare_with_case_value(c, BINARYOP_GE, cond, value, expr);
	SAValue below = sa_compare_with_case_value(c, BINARYOP_LE, cond, value, to_expr);
	if (above == SA_ZERO || below == SA_ZERO) return SA_ZERO;
	return above == SA_POSITIVE && below == SA_POSITIVE ? SA_POSITIVE : SA_UNKNOWN;
}

static SAValue sa_compare_with_case_value(SAContext *c, BinaryOp op, Expr *cond, SAValue value, Expr *expr)
{
	SAValue case_value = sa_analyse_expr(c, expr);
	Expr *last = VECLAST(cond->cond_expr);
	if (expr_is_const(last) && expr_is_const(expr) && last->const_expr.const_kind == expr->const_expr.const_kind)
	{
		switch (expr->const_expr.const_kind)
		{
			case CONST_BOOL:
			case CONST_INTEGER:
			case CONST_ENUM:
			case CONST_FAULT:
			case CONST_TYPEID:
			case CONST_STRING:
				return expr_const_compare(&last->const_expr, &expr->const_expr, op) ? SA_POSITIVE : SA_ZERO;
			default:
				break;
		}
	}
	return sa_compare_signs(op, value, case_value);
}

static SAJumpTarget *sa_find_jump_target(SAContext *c, AstId stmt)
{
	SAJumpTarget *jump_target = c->jump_target;
	while (jump_target && astid(jump_target->stmt) != stmt) jump_target = jump_target->outer;
	return jump_target;
}

static void sa_analyse_nextcase(SAContext *c, Ast *stmt)
{
	SAJumpTarget *jump_target = sa_find_jump_target(c, stmt->nextcase_stmt.switch_stmt);
	if (!jump_target || stmt->nextcase_stmt.is_expr)
	{
		c->skip_function = true;
		return;
	}
	Ast **cases = jump_target->stmt->switch_stmt.cases;
	int target_case = stmt->nextcase_stmt.case_number;
	int next = jump_target->current_case + 1;
	while (next < target_case && !cases[next]->case_stmt.body) next++;
	if (next != target_case)
	{
		c->skip_function = true;
		return;
	}
	sa_analyse_stmt_chain(c, stmt->nextcase_stmt.defer_id);
	jump_target->state_at_nextcase = sa_join_states(jump_target->state_at_nextcase, c->state);
	sa_exit_to_scope(c, jump_target->scope);
}

static void sa_analyse_break_continue(SAContext *c, Ast *stmt)
{
	SAJumpTarget *jump_target = sa_find_jump_target(c, stmt->contbreak_stmt.ast);
	if (!jump_target)
	{
		c->skip_function = true;
		return;
	}
	sa_analyse_stmt_chain(c, stmt->contbreak_stmt.defers);
	if (stmt->ast_kind == AST_BREAK_STMT)
	{
		jump_target->state_at_break = sa_join_states(jump_target->state_at_break, c->state);
	}
	else
	{
		jump_target->state_at_continue = sa_join_states(jump_target->state_at_continue, c->state);
	}
	sa_exit_to_scope(c, jump_target->scope);
}

static void sa_assign_variable(SAContext *c, Expr *lhs, SAValue value, bool is_unchecked_param, bool is_local_address, bool is_null_or_offset_from_null, bool
                               is_dropped_pointer)
{
	if (lhs->expr_kind != EXPR_IDENTIFIER)
	{
		if (!sa_is_inside_local_variable(lhs)) c->state.globals_holding_local_address = 0;
		return;
	}
	Decl *decl = decl_raw(lhs->ident_expr);
	if (decl->decl_kind == DECL_VAR && (decl->var.kind == VARDECL_GLOBAL || decl->var.is_static || decl->var.is_threadlocal))
	{
		DeclId id = declid(decl);
		int index = 0;
		while (index < c->tracked_global_count && c->tracked_globals[index] != id) index++;
		if (index == c->tracked_global_count)
		{
			if (!is_local_address || index == MAX_TRACKED_GLOBALS) return;
			c->tracked_globals[c->tracked_global_count++] = id;
		}
		c->state.globals_holding_local_address &= ~(1ULL << index);
		if (!is_local_address) return;
		c->state.globals_holding_local_address |= 1ULL << index;
		c->state.local_address_store_locs[index] = lhs->loc;
		return;
	}
	SAVariableIndex variable_index = sa_find_or_add_variable(c, decl);
	if (variable_index < 0 || BIT_SET(c->address_taken, variable_index)) return;
	c->write_counts[variable_index]++;
	sa_set_variable_value(c, variable_index, value);
	if (is_unchecked_param) c->state.holds_unchecked_param |= 1ULL << variable_index;
	if (is_local_address) c->state.holds_local_address |= 1ULL << variable_index;
	if (is_null_or_offset_from_null) c->state.offset_from_null |= 1ULL << variable_index;
	if (is_dropped_pointer) c->state.holds_dropped_pointer |= 1ULL << variable_index;
}

static void sa_set_variable_value(SAContext *c, SAVariableIndex variable_index, SAValue value)
{
	ASSERT(variable_index >= 0 && variable_index < MAX_TRACKED_VARIABLES);
	SABitSet bit = 1ULL << variable_index;
	c->state.holds_unchecked_param &= ~bit;
	c->state.holds_local_address &= ~bit;
	c->state.offset_from_null &= ~bit;
	c->state.holds_dropped_pointer &= ~bit;
	c->state.known_zero &= ~bit;
	c->state.known_not_zero &= ~bit;
	c->state.known_not_negative &= ~bit;
	c->state.known_not_positive &= ~bit;
	if (value == SA_ZERO) c->state.known_zero |= bit;
	if (!(value & SA_ZERO)) c->state.known_not_zero |= bit;
	if (!(value & SA_NEGATIVE)) c->state.known_not_negative |= bit;
	if (!(value & SA_POSITIVE)) c->state.known_not_positive |= bit;
}

static bool sa_is_unchecked_param(SAContext *c, Expr *expr)
{
	expr = sa_flatten_expr(expr);
	if (expr->expr_kind != EXPR_IDENTIFIER) return false;
	SAVariableIndex variable_index = sa_find_variable_unless_address_taken(c, expr->ident_expr);
	return variable_index >= 0 && BIT_SET(c->state.holds_unchecked_param, variable_index) && !BIT_SET(c->state.known_zero, variable_index);
}

INLINE bool sa_can_report_unchecked_param(SAContext *c, Expr *expr)
{
	return sa_can_report_possible_errors(c) && sa_is_unchecked_param(c, expr);
}

static SAVariableIndex sa_find_variable(SAContext *c, Decl *decl)
{
	DeclId id = declid(decl);
	for (int i = 0; i < c->tracked_variable_count; i++)
	{
		if (c->tracked_variables[i] == id) return i;
	}
	return -1;
}

static SAVariableIndex sa_find_variable_unless_address_taken(SAContext *c, Decl *decl)
{
	SAVariableIndex variable_index = sa_find_variable(c, decl);
	if (variable_index < 0 || BIT_SET(c->address_taken, variable_index)) return -1;
	return variable_index;
}

static SAVariableIndex sa_find_or_add_variable(SAContext *c, Decl *decl)
{
	ASSERT(decl);
	if (!decl || decl->decl_kind != DECL_VAR) return -1;
	if ((decl->var.kind != VARDECL_LOCAL && decl->var.kind != VARDECL_PARAM) || decl->var.is_static || decl->var.is_threadlocal) return -1;
	Type *type = decl->type;
	if (!type || type_is_optional(type)) return -1;
	TypeKind kind = type_flatten(type)->type_kind;
	if (kind != TYPE_POINTER && kind != TYPE_BOOL && kind != TYPE_SLICE && !type_kind_is_any_integer(kind)) return -1;
	DeclId id = declid(decl);
	for (int i = 0; i < c->tracked_variable_count; i++)
	{
		if (c->tracked_variables[i] == id) return i;
	}
	if (c->tracked_variable_count == MAX_TRACKED_VARIABLES) return -1;
	c->tracked_variables[c->tracked_variable_count] = id;
	c->write_counts[c->tracked_variable_count] = 0;
	return c->tracked_variable_count++;
}

static bool sa_states_are_equal(SAState a, SAState b)
{
	return a.known_zero == b.known_zero && a.known_not_zero == b.known_not_zero
		&& a.known_not_negative == b.known_not_negative && a.known_not_positive == b.known_not_positive
		&& a.holds_unchecked_param == b.holds_unchecked_param
		&& a.offset_from_null == b.offset_from_null
		&& a.holds_dropped_pointer == b.holds_dropped_pointer
		&& a.holds_local_address == b.holds_local_address && a.globals_holding_local_address == b.globals_holding_local_address
		&& a.optional_maybe_has_excuse == b.optional_maybe_has_excuse
		&& a.exited_scopes == b.exited_scopes && a.is_dead == b.is_dead;
}
static SAState sa_join_states(SAState a, SAState b)
{
	a.exited_scopes = b.exited_scopes = a.exited_scopes | b.exited_scopes;
	if (a.is_dead) return b;
	if (b.is_dead) return a;
	a.known_zero &= b.known_zero;
	a.known_not_zero &= b.known_not_zero;
	a.known_not_negative &= b.known_not_negative;
	a.known_not_positive &= b.known_not_positive;
	a.holds_unchecked_param |= b.holds_unchecked_param;
	a.holds_local_address &= b.holds_local_address;
	a.offset_from_null &= b.offset_from_null;
	a.holds_dropped_pointer &= b.holds_dropped_pointer;
	a.globals_holding_local_address &= b.globals_holding_local_address;
	a.optional_maybe_has_excuse |= b.optional_maybe_has_excuse;
	return a;
}

static SAValue sa_analyse_expr(SAContext *c, Expr *expr)
{
	if (!expr) return SA_UNKNOWN;
RETRY:;
	if (IS_OPTIONAL(expr) && !c->state_if_optional_has_excuse)
	{
		SAState state_if_optional_has_excuse;
		SAValue value = sa_analyse_expr_that_maybe_has_excuse(c, expr, &state_if_optional_has_excuse);
		sa_join_state_if_optional_has_excuse(c, &state_if_optional_has_excuse);
		return value;
	}
	switch (expr->expr_kind)
	{
		case EXPR_NOP:
			return SA_UNKNOWN;
		case NON_RUNTIME_EXPR:
		case UNRESOLVED_EXPRS:
		case EXPR_SUBSCRIPT_ASSIGN:
		case EXPR_OPERATOR_CHARS:
			UNREACHABLE
		case EXPR_CONST:
			return sa_analyse_const_expr(c, expr);
		case EXPR_CALL:
			return sa_analyse_call_expr(c, expr);
		case EXPR_SUBSCRIPT:
		case EXPR_SUBSCRIPT_ADDR:
			return sa_analyse_subscript_expr(c, expr);
		case EXPR_POINTER_OFFSET:
			sa_analyse_expr(c, exprptr(expr->pointer_offset_expr.ptr));
			sa_analyse_expr(c, exprptr(expr->pointer_offset_expr.offset));
			return SA_UNKNOWN;
		case EXPR_BINARY:
		case EXPR_BITASSIGN:
			return sa_analyse_binary_expr(c, expr);
		case EXPR_IDENTIFIER:
			return sa_analyse_ident_expr(c, expr);
		case EXPR_COND:
			return sa_analyse_expr_list(c, expr->cond_expr);
		case EXPR_EXPRESSION_LIST:
			return sa_analyse_expr_list(c, expr->expression_list);
		case EXPR_UNARY:
		case EXPR_POST_UNARY:
			return sa_analyse_unary_expr(c, expr);
		case EXPR_RECAST:
			if (type_flatten(expr->type)->type_kind != type_flatten(expr->inner_expr->type)->type_kind)
			{
				SAValue value = sa_analyse_expr(c, expr->inner_expr);
				bool is_int = type_is_integer(type_flatten(expr->type)) && type_is_integer(type_flatten(expr->inner_expr->type));
				return is_int && value == SA_ZERO ? SA_ZERO : SA_UNKNOWN;
			}
			FALLTHROUGH;
		case EXPR_RVALUE:
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_DISCARD:
		{
			SAState *outer_state_if_optional_has_excuse = c->state_if_optional_has_excuse;
			c->state_if_optional_has_excuse = NULL;
			sa_analyse_expr(c, expr->inner_expr);
			c->state_if_optional_has_excuse = outer_state_if_optional_has_excuse;
			return SA_UNKNOWN;
		}
		case EXPR_TWO:
			sa_analyse_expr(c, expr->two_expr.first);
			expr = expr->two_expr.last;
			goto RETRY;
		case EXPR_INT_TO_BOOL:
		{
			SAValue inner = sa_analyse_expr(c, expr->int_to_bool_expr.inner);
			sa_set_tested_params_checked(c, expr);
			SAValue value = inner == SA_ZERO ? SA_ZERO : (inner & SA_ZERO ? SA_UNKNOWN : SA_POSITIVE);
			return expr->int_to_bool_expr.negate ? sa_negate_bool(value) : value;
		}
		case EXPR_ACCESS_RESOLVED:
		case EXPR_BITACCESS:
			return sa_analyse_access_expr(c, expr);
		case EXPR_DECL:
			return sa_analyse_declare(c, expr->decl_expr);
		case EXPR_MAKE_ANY:
			sa_analyse_expr(c, expr->make_any_expr.inner);
			sa_analyse_expr(c, expr->make_any_expr.typeid);
			return SA_UNKNOWN;
		case EXPR_EXT_TRUNC:
		{
			SAValue value = sa_analyse_expr(c, expr->ext_trunc_expr.inner);
			return sa_cast_keeps_sign(expr, value) ? value : SA_UNKNOWN;
		}
		case EXPR_MACRO_BLOCK:
			return sa_analyse_macro_block(c, expr);
		case EXPR_SLICE_LEN:
			return sa_analyse_expr(c, expr->inner_expr) & (SA_ZERO | SA_POSITIVE);
		case EXPR_PTR_ACCESS:
		{
			SAValue len = sa_analyse_expr(c, expr->inner_expr);
			if (type_flatten(expr->inner_expr->type)->type_kind != TYPE_SLICE || (len & SA_ZERO)) return SA_UNKNOWN;
			return SA_POSITIVE;
		}
		case EXPR_SLICE:
			return sa_analyse_slice_expr(c, expr);
		case EXPR_DEFAULT_ARG:
			expr = expr->default_arg_expr.inner;
			goto RETRY;
		case EXPR_ADDR_CONVERSION:
		case EXPR_ENUM_FROM_ORD:
		case EXPR_FLOAT_TO_INT:
		case EXPR_INT_TO_FLOAT:
		case EXPR_INT_TO_PTR:
		case EXPR_PTR_TO_INT:
		case EXPR_SCALAR_TO_VECTOR:
		case EXPR_SLICE_TO_VEC_ARRAY:
		case EXPR_VECTOR_FROM_ARRAY:
		case EXPR_VECTOR_TO_ARRAY:
			sa_analyse_expr(c, expr->inner_expr);
			return SA_UNKNOWN;
		case EXPR_INITIALIZER_LIST:
			sa_analyse_expr_list(c, expr->initializer_list);
			return SA_UNKNOWN;
		case EXPR_DESIGNATED_INITIALIZER_LIST:
			sa_analyse_expr(c, expr->designated_init.splat);
			sa_analyse_expr_list(c, expr->designated_init.list);
			return SA_UNKNOWN;
		case EXPR_DESIGNATOR:
			sa_analyse_expr(c, expr->designator_expr.value);
			return SA_UNKNOWN;
		case EXPR_SLICE_ASSIGN:
		case EXPR_SLICE_COPY:
			sa_analyse_expr(c, exprptr(expr->slice_assign_expr.right));
			sa_analyse_expr(c, exprptr(expr->slice_assign_expr.left));
			c->state.globals_holding_local_address = 0;
			return SA_UNKNOWN;
		case EXPR_TERNARY:
			return sa_analyse_ternary_expr(c, expr);
		case EXPR_SWIZZLE:
			sa_analyse_expr(c, exprptr(expr->swizzle_expr.parent));
			return SA_UNKNOWN;
		case EXPR_BUILTIN_ACCESS:
			sa_analyse_expr(c, exprptr(expr->builtin_access_expr.inner));
			return SA_UNKNOWN;
		case EXPR_TYPEID_INFO:
			sa_analyse_expr(c, exprptr(expr->typeid_info_expr.parent));
			return SA_UNKNOWN;
		case EXPR_MAKE_SLICE:
			return sa_analyse_make_slice_expr(c, expr);
		case EXPR_OPTIONAL:
			sa_analyse_expr(c, expr->inner_expr);
			sa_set_optional_maybe_has_excuse(c, c->state_if_optional_has_excuse);
			c->state.is_dead = true;
			return SA_UNKNOWN;
		case EXPR_RETVAL:
			if (IS_OPTIONAL(expr)) sa_set_optional_maybe_has_excuse(c, c->state_if_optional_has_excuse);
			return SA_UNKNOWN;
		case EXPR_LAST_FAULT:
			return SA_UNKNOWN;
		case EXPR_FORCE_UNWRAP:
		{
			SAState state_if_optional_has_excuse;
			SAValue value = sa_analyse_expr_that_maybe_has_excuse(c, expr->inner_expr, &state_if_optional_has_excuse);
			SAState state_if_optional_has_value = c->state;
			c->state = state_if_optional_has_excuse;
			sa_exit_to_scope(c, FUNCTION_SCOPE);
			c->state = sa_join_states(state_if_optional_has_value, c->state);
			c->state.optional_maybe_has_excuse = state_if_optional_has_excuse.optional_maybe_has_excuse;
			return value;
		}
		case EXPR_RETHROW:
			return sa_analyse_rethrow_expr(c, expr);
		case EXPR_CATCH:
			return sa_analyse_catch_expr(c, expr);
		case EXPR_TRY:
			return sa_analyse_try_expr(c, expr);
		case EXPR_TRY_UNWRAP_CHAIN:
			return sa_analyse_try_chain_expr(c, expr);
		case EXPR_MACRO_BODY_EXPANSION:
		{
			sa_analyse_expr_list(c, expr->body_expansion_expr.values);
			FOREACH(Decl *, decl, expr->body_expansion_expr.declarations)
			{
				SAVariableIndex variable_index = sa_find_or_add_variable(c, decl);
				if (variable_index >= 0) sa_set_variable_value(c, variable_index, SA_UNKNOWN);
			}
			sa_analyse_stmt(c, astptrzero(expr->body_expansion_expr.first_stmt));
			return SA_UNKNOWN;
		}
		case EXPR_ASM:
		case EXPR_BENCHMARK_HOOK:
		case EXPR_BUILTIN:
		case EXPR_LAMBDA:
		case EXPR_MEMBER_GET:
		case EXPR_MEMBER_SET:
		case EXPR_NAMED_ARGUMENT:
		case EXPR_NAMED_EVAL_ARGUMENT:
		case EXPR_TEST_HOOK:
			c->skip_function = true;
			return SA_UNKNOWN;
	}
	UNREACHABLE
}

static int sa_enter_scope(SAContext *c)
{
	if (c->current_scope < MAX_SCOPES - 1) return ++c->current_scope;
	c->skip_function = true;
	return c->current_scope;
}

static void sa_leave_scope(SAContext *c, int scope)
{
	SABitSet outer_scopes = (1ULL << scope) - 1;
	c->state.exited_scopes &= outer_scopes;
	if (c->state_if_optional_has_excuse) c->state_if_optional_has_excuse->exited_scopes &= outer_scopes;
	c->current_scope = scope - 1;
}

static void sa_exit_to_scope(SAContext *c, int scope)
{
	if (!c->state.is_dead) c->state.exited_scopes |= 1ULL << scope;
	c->state.is_dead = true;
}

static bool sa_params_maybe_checked(SAContext *c)
{
	return c->state.exited_scopes || c->state.optional_maybe_has_excuse;
}

static void sa_set_report_limit(SAContext *c, SAReportLevel level)
{
	if (level > c->report_level) c->report_level = level;
}

static bool sa_can_report_certain_errors(SAContext *c)
{
	return !c->skip_function && !c->state.is_dead && c->report_level != SA_REPORT_NOTHING;
}

static bool sa_can_report_possible_errors(SAContext *c)
{
	return sa_can_report_certain_errors(c) && c->report_level == SA_REPORT_ALL && !sa_params_maybe_checked(c);
}

static void sa_set_optional_maybe_has_excuse(SAContext *c, SAState *state_if_optional_has_excuse)
{
	if (c->state.is_dead) return;
	ASSERT(state_if_optional_has_excuse);
	SAState state_with_excuse = c->state;
	state_with_excuse.optional_maybe_has_excuse = state_if_optional_has_excuse->optional_maybe_has_excuse;
	*state_if_optional_has_excuse = sa_join_states(*state_if_optional_has_excuse, state_with_excuse);
	state_if_optional_has_excuse->optional_maybe_has_excuse = state_with_excuse.optional_maybe_has_excuse;
	c->state.optional_maybe_has_excuse = true;
}

static void sa_join_state_if_optional_has_excuse(SAContext *c, SAState *state_if_optional_has_excuse)
{
	bool optional_maybe_has_excuse = state_if_optional_has_excuse->optional_maybe_has_excuse;
	c->state = sa_join_states(c->state, *state_if_optional_has_excuse);
	c->state.optional_maybe_has_excuse = optional_maybe_has_excuse;
}

static SAValue sa_analyse_expr_that_maybe_has_excuse(SAContext *c, Expr *expr, SAState *state_if_optional_has_excuse)
{
	SAState *outer_state_if_optional_has_excuse = c->state_if_optional_has_excuse;
	*state_if_optional_has_excuse = (SAState) { .is_dead = true, .optional_maybe_has_excuse = c->state.optional_maybe_has_excuse };
	c->state_if_optional_has_excuse = state_if_optional_has_excuse;
	SAValue value = sa_analyse_expr(c, expr);
	c->state_if_optional_has_excuse = outer_state_if_optional_has_excuse;
	return value;
}

static SAValue sa_analyse_rethrow_expr(SAContext *c, Expr *expr)
{
	SAState state_if_optional_has_excuse;
	SAValue value = sa_analyse_expr_that_maybe_has_excuse(c, expr->rethrow_expr.inner, &state_if_optional_has_excuse);
	SAState state_if_optional_has_value = c->state;
	c->state = state_if_optional_has_excuse;
	sa_analyse_stmt_chain(c, expr->rethrow_expr.cleanup);
	int scope = FUNCTION_SCOPE;
	if (expr->rethrow_expr.in_block)
	{
		SAInlinedCall *inlined_call = sa_find_inlined_call(c, expr->rethrow_expr.in_block);
		if (!inlined_call)
		{
			c->skip_function = true;
			return value;
		}
		sa_set_optional_maybe_has_excuse(c, inlined_call->state_if_optional_has_excuse);
		scope = inlined_call->scope;
	}
	else
	{
		sa_report_stored_local_addresses(c);
	}
	sa_exit_to_scope(c, scope);
	c->state = sa_join_states(state_if_optional_has_value, c->state);
	c->state.optional_maybe_has_excuse = state_if_optional_has_excuse.optional_maybe_has_excuse;
	return value;
}

static SAValue sa_analyse_else_expr(SAContext *c, Expr *expr)
{
	SAState state_if_optional_has_excuse;
	SAValue value = sa_analyse_expr_that_maybe_has_excuse(c, exprptr(expr->binary_expr.left), &state_if_optional_has_excuse);
	SAState state_if_optional_has_value = c->state;
	SAReportLevel old_report_level = c->report_level;
	if (!state_if_optional_has_value.is_dead) sa_set_report_limit(c, SA_REPORT_ONLY_CERTAIN);
	c->state = state_if_optional_has_excuse;
	SAValue else_value = sa_analyse_expr(c, exprptr(expr->binary_expr.right));
	c->report_level = old_report_level;
	SAValue result = (state_if_optional_has_value.is_dead ? 0 : value) | (c->state.is_dead ? 0 : else_value);
	SAState state_after_else = c->state;
	c->state = state_if_optional_has_value;
	state_after_else.optional_maybe_has_excuse |= state_if_optional_has_excuse.optional_maybe_has_excuse;
	sa_join_state_if_optional_has_excuse(c, &state_after_else);
	return sa_simplify_value_for_type(expr, result);
}

static SAValue sa_analyse_catch_expr(SAContext *c, Expr *expr)
{
	SAState state_if_optional_has_excuse = { .is_dead = true, .optional_maybe_has_excuse = c->state.optional_maybe_has_excuse };
	SAState *outer_state_if_optional_has_excuse = c->state_if_optional_has_excuse;
	c->state_if_optional_has_excuse = &state_if_optional_has_excuse;
	sa_analyse_expr_list(c, expr->catch_expr.exprs);
	c->state_if_optional_has_excuse = outer_state_if_optional_has_excuse;
	SAValue value = c->state.is_dead ? SA_POSITIVE : SA_UNKNOWN;
	sa_join_state_if_optional_has_excuse(c, &state_if_optional_has_excuse);
	return value;
}

static SAValue sa_analyse_try_expr(SAContext *c, Expr *expr)
{
	if (!expr->try_expr.optional) return SA_UNKNOWN;
	SAState state_if_optional_has_excuse;
	SAValue value = sa_analyse_expr_that_maybe_has_excuse(c, expr->try_expr.optional, &state_if_optional_has_excuse);
	SAVariableIndex variable_index = expr->try_expr.assign_existing ? -1 : sa_find_or_add_variable(c, expr->try_expr.decl);
	if (variable_index >= 0) sa_set_variable_value(c, variable_index, value);
	SAValue result = c->state.is_dead ? SA_ZERO : SA_UNKNOWN;
	sa_join_state_if_optional_has_excuse(c, &state_if_optional_has_excuse);
	return result;
}

static SAValue sa_analyse_try_chain_expr(SAContext *c, Expr *expr)
{
	SAState state_if_false = { .is_dead = true };
	SAReportLevel old_report_level = c->report_level;
	FOREACH(Expr *, link, expr->try_unwrap_chain_expr)
	{
		SAValue value = sa_analyse_expr(c, link);
		bool can_narrow = sa_condition_can_narrow(link);
		SAState state_after_cond = c->state;
		if (can_narrow) sa_narrow_from_condition(c, link, false);
		if (value == SA_POSITIVE) c->state.is_dead = true;
		state_if_false = sa_join_states(state_if_false, c->state);
		c->state = state_after_cond;
		if (can_narrow) sa_narrow_from_condition(c, link, true);
		if (value == SA_ZERO) c->state.is_dead = true;
		if (value == SA_UNKNOWN) sa_set_report_limit(c, SA_REPORT_ONLY_CERTAIN);
	}
	c->report_level = old_report_level;
	SAValue result = c->state.is_dead ? SA_ZERO : (state_if_false.is_dead ? SA_POSITIVE : SA_UNKNOWN);
	c->state = sa_join_states(c->state, state_if_false);
	FOREACH(Expr *, link, expr->try_unwrap_chain_expr)
	{
		sa_set_tested_params_checked(c, link);
	}
	return result;
}

static SAValue sa_analyse_const_expr(SAContext *c UNUSED, Expr *expr)
{
	switch (expr->const_expr.const_kind)
	{
		case CONST_POINTER:
			return BOOLTOVAL(expr->const_expr.ptr);
		case CONST_REF:
			return SA_POSITIVE;
		case CONST_BOOL:
			return BOOLTOVAL(expr->const_expr.b);
		case CONST_INTEGER:
			if (int_is_zero(expr->const_expr.ixx)) return SA_ZERO;
			return int_is_neg(expr->const_expr.ixx) ? SA_NEGATIVE : SA_POSITIVE;
		default:
			return SA_UNKNOWN;
	}
	UNREACHABLE
}

static SAValue sa_analyse_binary_expr(SAContext *c, Expr *expr)
{
	Expr *left = exprptr(expr->binary_expr.left);
	Expr *right = exprptr(expr->binary_expr.right);
	BinaryOp op = expr->binary_expr.operator;
	switch (op)
	{
		case BINARYOP_ASSIGN:
		{
			bool is_null_or_offset_from_null = sa_is_null_or_offset_from_null(c, right);
			if (IS_OPTIONAL(right)) sa_assign_variable(c, left, SA_UNKNOWN, false, false, false, false);
			SAValue value = sa_analyse_expr(c, right);
			bool is_unchecked_param = sa_is_unchecked_param(c, right);
			bool is_local_address = sa_is_local_address(c, right);
			bool is_dropped_pointer = sa_is_dropped_pointer(c, right);
			sa_analyse_expr(c, left);
			sa_assign_variable(c, left, value, is_unchecked_param, is_local_address, is_null_or_offset_from_null, is_dropped_pointer);
			return value;
		}
		case BINARYOP_AND:
		case BINARYOP_OR:
		{
			SAValue lhs = sa_analyse_expr(c, left);
			SAState state_after_left = c->state;
			bool can_narrow = sa_condition_can_narrow(left);
			bool right_runs_if_left_is = op == BINARYOP_AND;
			SAValue value_if_right_skipped = BOOLTOVAL(!right_runs_if_left_is);
			if (can_narrow) sa_narrow_from_condition(c, left, right_runs_if_left_is);
			if (lhs == value_if_right_skipped) c->state.is_dead = true;
			SAReportLevel old_report_level = c->report_level;
			if (lhs == SA_UNKNOWN) sa_set_report_limit(c, SA_REPORT_ONLY_CERTAIN);
			SAValue rhs = sa_analyse_expr(c, right);
			c->report_level = old_report_level;
			SAState state_after_right = c->state;
			c->state = state_after_left;
			if (can_narrow) sa_narrow_from_condition(c, left, !right_runs_if_left_is);
			if (lhs == sa_negate_bool(value_if_right_skipped)) c->state.is_dead = true;
			c->state = sa_join_states(state_after_right, c->state);
			if (lhs != value_if_right_skipped) sa_set_tested_params_checked(c, right);
			if (lhs == value_if_right_skipped || rhs == value_if_right_skipped) return value_if_right_skipped;
			if (lhs == SA_UNKNOWN || rhs == SA_UNKNOWN) return SA_UNKNOWN;
			return BOOLTOVAL(right_runs_if_left_is);
		}
		case BINARYOP_ELSE:
			return sa_analyse_else_expr(c, expr);
		default:
		{
			SAValue lhs = sa_analyse_expr(c, left);
			SAValue rhs = sa_analyse_expr(c, right);
			if (op >= BINARYOP_GT && op <= BINARYOP_EQ) sa_set_tested_params_checked(c, expr);
			SAValue value = SA_UNKNOWN;
			Type *flat = type_flatten(left->type);
			if (flat->type_kind == TYPE_BOOL)
			{
				bool l = lhs == SA_POSITIVE;
				bool r = rhs == SA_POSITIVE;
				bool known = lhs != SA_UNKNOWN && rhs != SA_UNKNOWN;
				switch (op)
				{
					case BINARYOP_BIT_OR:
					case BINARYOP_BIT_OR_ASSIGN:
						if (l || r)
						{
							value = SA_POSITIVE;
							break;
						}
						if (known) value = SA_ZERO;
						break;
					case BINARYOP_BIT_AND:
					case BINARYOP_BIT_AND_ASSIGN:
						if (lhs == SA_ZERO || rhs == SA_ZERO)
						{
							value = SA_ZERO;
							break;
						}
						if (known) value = SA_POSITIVE;
						break;
					case BINARYOP_BIT_XOR:
					case BINARYOP_BIT_XOR_ASSIGN:
					case BINARYOP_NE:
						if (known) value = BOOLTOVAL(l != r);
						break;
					case BINARYOP_EQ:
						if (known) value = BOOLTOVAL(l == r);
						break;
					default:
						break;
				}
			}
			else if (type_is_integer(flat) && op >= BINARYOP_GT && op <= BINARYOP_EQ)
			{
				value = sa_compare_signs(op, lhs, rhs);
			}
			else if (type_is_integer(flat) && (op < BINARYOP_AND || op > BINARYOP_ASSIGN))
			{
				value = sa_sign_after_arithmetic(op > BINARYOP_ASSIGN ? binaryop_assign_base_op(op) : op, lhs, rhs);
			}
			else if ((op == BINARYOP_EQ || op == BINARYOP_NE) && (lhs == SA_ZERO || rhs == SA_ZERO)
				&& lhs != SA_UNKNOWN && rhs != SA_UNKNOWN)
			{
				value = BOOLTOVAL((lhs == rhs) == (op == BINARYOP_EQ));
			}
			if (op > BINARYOP_ASSIGN) sa_assign_variable(c, left, value, false, false, false, false);
			return value;
		}
	}
}

static void sa_analyse_varargs(SAContext *c, Expr *expr)
{
	if (expr->call_expr.va_is_splat)
	{
		sa_analyse_expr(c, expr->call_expr.vasplat);
		return;
	}
	sa_analyse_expr_list(c, expr->call_expr.varargs);
}

static SAValue sa_analyse_call_expr(SAContext *c, Expr *expr)
{
	bool no_return = expr->call_expr.no_return;
	if (expr->call_expr.is_builtin)
	{
		if (sa_is_expect_builtin(expr)) return sa_analyse_expr(c, expr->call_expr.arguments[0]);
		if (exprptr(expr->call_expr.function)->builtin_expr.builtin == BUILTIN_TRAP) no_return = true;
	}
	else if (!expr->call_expr.is_func_ref)
	{
		sa_analyse_expr(c, exprptr(expr->call_expr.function));
	}
	Decl *callee = expr->call_expr.is_func_ref ? declptr(expr->call_expr.func_ref) : NULL;
	Decl **params = callee && callee->decl_kind == DECL_FUNC ? callee->func_decl.signature.params : NULL;
	int param_count = vec_size(params);
	SAValue values[MAX_PARAMS];
	bool is_unchecked_param[MAX_PARAMS];
	int write_counts[MAX_PARAMS];
	bool varargs_done = !expr->call_expr.varargs;
	FOREACH_IDX(i, Expr *, arg, expr->call_expr.arguments)
	{
		if (!arg && !varargs_done)
		{
			sa_analyse_varargs(c, expr);
			varargs_done = true;
		}
		if (arg && i < param_count && params[i]) sa_check_dropped_argument(c, params[i], arg);
		SAValue v = sa_analyse_expr(c, arg);
		if (arg && arg->expr_kind == EXPR_DECL) arg = arg->decl_expr->var.init_expr;
		if (i >= MAX_PARAMS) continue;
		values[i] = v;
		write_counts[i] = arg ? sa_get_write_count(c, arg) : 0;
		is_unchecked_param[i] = arg && sa_can_report_unchecked_param(c, arg);
		if (i < param_count && params[i] && params[i]->var.not_null && v != SA_ZERO) sa_narrow_variable(c, arg, SA_POSITIVE);
	}
	if (!varargs_done) sa_analyse_varargs(c, expr);
	if (c->skip_function) return SA_UNKNOWN;
	bool has_null_argument_error = false;
	FOREACH_IDX(j, Expr *, arg, expr->call_expr.arguments)
	{
		if (j >= param_count || j >= MAX_PARAMS || !params[j] || !params[j]->var.not_null) continue;
		if (c->state.is_dead || c->report_level == SA_REPORT_NOTHING) continue;
		if (arg->expr_kind == EXPR_DECL) arg = arg->decl_expr->var.init_expr;
		if (values[j] == SA_ZERO)
		{
			has_null_argument_error = true;
			bool shown = sa_error_at(c, arg->loc, params[j]->var.self_addr
				? "This method may not be called on a value known to be null."
				: "This value is null, but the parameter must be non-null.");
			if (shown) sema_note_prev_at(params[j]->loc, "The definition is here.");
			continue;
		}
		if (!is_unchecked_param[j] || sa_params_maybe_checked(c)) continue;
		has_null_argument_error = true;
		bool shown = sa_error_at(c, arg->loc, params[j]->var.self_addr
			? "This method may be called on a null value, check it first or mark the parameter non-null with '&'."
			: "This value may be null, but the parameter must be non-null; check it first or mark it non-null with '&'.");
		if (shown) sema_note_prev_at(params[j]->loc, "The definition is here.");
	}
	if (!has_null_argument_error) sa_analyse_call_contracts(c, expr, write_counts);
	c->state.globals_holding_local_address = 0;
	if (expr->call_expr.is_optional_return) sa_set_optional_maybe_has_excuse(c, c->state_if_optional_has_excuse);
	sa_set_tested_params_checked(c, expr);
	FOREACH_IDX(param_index, Decl *, param, params)
	{
		if (param_index >= MAX_PARAMS || !param || !param->var.drop_param) continue;
		Expr *arg = expr->call_expr.arguments[param_index];
		if (!arg) continue;
		if (arg->expr_kind == EXPR_DECL) arg = arg->decl_expr->var.init_expr;
		if (sa_get_write_count(c, arg) == write_counts[param_index]) sa_set_pointer_dropped(c, arg);
	}
	if (no_return) sa_exit_to_scope(c, FUNCTION_SCOPE);
	return SA_UNKNOWN;
}

static int sa_get_write_count(SAContext *c, Expr *expr)
{
	expr = sa_flatten_expr(expr);
	if (expr->expr_kind == EXPR_PTR_ACCESS) expr = sa_flatten_expr(expr->inner_expr);
	SAVariableIndex variable_index = expr->expr_kind == EXPR_IDENTIFIER ? sa_find_variable_unless_address_taken(c, expr->ident_expr) : -1;
	return variable_index < 0 ? 0 : c->write_counts[variable_index];
}

static void sa_analyse_call_contracts(SAContext *c, Expr *expr, int *write_counts)
{
	if (!expr->call_expr.function_contracts) return;
	int scope = c->inlined_call ? c->inlined_call->scope : FUNCTION_SCOPE;
	SAInlinedCall inlined_call = { .call_loc = expr->loc, .scope = scope, .outer = c->inlined_call };
	c->inlined_call = &inlined_call;
	sa_analyse_stmt_chain(c, expr->call_expr.function_contracts);
	c->inlined_call = inlined_call.outer;
	FOREACH_IDX(i, Expr *, arg, expr->call_expr.arguments)
	{
		if (!arg || arg->expr_kind != EXPR_DECL) continue;
		Decl *decl = arg->decl_expr;
		if (sa_get_write_count(c, decl->var.init_expr) != write_counts[i]) continue;
		SAVariableIndex variable_index = sa_find_variable_unless_address_taken(c, decl);
		if (variable_index < 0) continue;
		SAValue value = (BIT_SET(c->state.known_not_negative, variable_index) ? 0 : SA_NEGATIVE)
			| (BIT_SET(c->state.known_not_zero, variable_index) ? 0 : SA_ZERO)
			| (BIT_SET(c->state.known_not_positive, variable_index) ? 0 : SA_POSITIVE);
		if (!BIT_SET(c->state.holds_unchecked_param, variable_index)) sa_narrow_variable(c, decl->var.init_expr, value);
	}
}

static SAValue sa_analyse_ident_expr(SAContext *c, Expr *expr)
{
	if (IS_OPTIONAL(expr)) sa_set_optional_maybe_has_excuse(c, c->state_if_optional_has_excuse);
	SAVariableIndex variable_index = sa_find_variable_unless_address_taken(c, expr->ident_expr);
	Type *flat = type_flatten(expr->type);
	if (type_is_integer(flat))
	{
		SAValue value = type_is_integer_unsigned(flat) ? SA_ZERO | SA_POSITIVE : SA_UNKNOWN;
		if (variable_index < 0) return value;
		if (BIT_SET(c->state.known_not_negative, variable_index)) value &= ~SA_NEGATIVE;
		if (BIT_SET(c->state.known_not_zero, variable_index)) value &= ~SA_ZERO;
		if (BIT_SET(c->state.known_not_positive, variable_index)) value &= ~SA_POSITIVE;
		return value;
	}
	if (variable_index < 0) return SA_UNKNOWN;
	if (BIT_SET(c->state.known_zero, variable_index)) return SA_ZERO;
	if (BIT_SET(c->state.known_not_zero, variable_index)) return SA_POSITIVE;
	return SA_UNKNOWN;
}

static SAValue sa_analyse_expr_list(SAContext *c, Expr **exprs)
{
	SAValue value = SA_UNKNOWN;
	FOREACH(Expr *, arg, exprs) value = sa_analyse_expr(c, arg);
	return value;
}

static SAValue sa_analyse_unary_expr(SAContext *c, Expr *expr)
{
	Expr *inner = expr->unary_expr.expr;
	switch (expr->unary_expr.operator)
	{
		case UNARYOP_ERROR:
			UNREACHABLE;
		case UNARYOP_NOT:
			return sa_negate_bool(sa_analyse_expr(c, inner));
		case UNARYOP_NEG:
		case UNARYOP_BITNEG:
		case UNARYOP_PLUS:
			sa_analyse_expr(c, inner);
			return SA_UNKNOWN;
		case UNARYOP_INC:
		case UNARYOP_DEC:
		{
			SAValue old = sa_analyse_expr(c, inner);
			SAValue value = SA_UNKNOWN;
			if (expr->unary_expr.no_wrap && type_is_integer(type_flatten(inner->type)))
			{
				// foreach sets nowrap so we know more about the inc
				if (expr->unary_expr.operator == UNARYOP_INC)
				{
					value = (old & SA_NEGATIVE ? SA_NEGATIVE | SA_ZERO : 0) | (old & (SA_ZERO | SA_POSITIVE) ? SA_POSITIVE : 0);
				}
				else
				{
					value = (old & SA_POSITIVE ? SA_ZERO | SA_POSITIVE : 0) | (old & (SA_ZERO | SA_NEGATIVE) ? SA_NEGATIVE : 0);
				}
			}
			sa_assign_variable(c, inner, value, false, false, false, false);
			return expr->expr_kind == EXPR_POST_UNARY ? old : value;
		}
		case UNARYOP_ADDR:
			if (inner->expr_kind == EXPR_ACCESS_RESOLVED) return sa_analyse_address_base(c, inner);
			if (inner->expr_kind == EXPR_UNARY && inner->unary_expr.operator == UNARYOP_DEREF)
			{
				return sa_analyse_expr(c, inner->unary_expr.expr);
			}
			if (inner->expr_kind == EXPR_IDENTIFIER)
			{
				sa_analyse_ident_expr(c, inner);
				SAVariableIndex variable_index = sa_find_or_add_variable(c, inner->ident_expr);
				if (variable_index >= 0) c->address_taken |= 1ULL << variable_index;
				return sa_value_of_decl_address(inner->ident_expr);
			}
			FALLTHROUGH;
		case UNARYOP_TADDR:
			sa_analyse_expr(c, inner);
			return SA_POSITIVE;
		case UNARYOP_DEREF:
		{
			bool is_null_or_offset_from_null = sa_is_null_or_offset_from_null(c, inner);
			if ((sa_analyse_expr(c, inner) == SA_ZERO || is_null_or_offset_from_null) && !c->skip_function && !c->state.is_dead)
			{
				if (c->report_level != SA_REPORT_NOTHING) sa_error_at(c, expr->loc, "This would dereference a null pointer.");
				return SA_UNKNOWN;
			}
			sa_check_dropped_pointer(c, inner, expr->loc, "This would dereference a dropped pointer.");
			if (sa_can_report_unchecked_param(c, inner))
			{
				sa_error_at(c, expr->loc, "This may dereference a null pointer, check it first or mark the parameter non-null with '&'.");
			}
			sa_narrow_variable(c, inner, SA_POSITIVE);
			return SA_UNKNOWN;
		}
	}
	UNREACHABLE
}

static SAValue sa_analyse_access_expr(SAContext *c, Expr *expr)
{
	Expr *parent = expr->access_resolved_expr.parent;
	if (parent->expr_kind == EXPR_UNARY && parent->unary_expr.operator == UNARYOP_DEREF)
	{
		Expr *pointer = parent->unary_expr.expr;
		bool is_null_or_offset_from_null = sa_is_null_or_offset_from_null(c, pointer);
		if ((sa_analyse_expr(c, pointer) == SA_ZERO || is_null_or_offset_from_null) && !c->skip_function && !c->state.is_dead)
		{
			if (c->report_level != SA_REPORT_NOTHING) sa_error_at(c, expr->loc, "This access would dereference a null pointer.");
			return SA_UNKNOWN;
		}
		sa_check_dropped_pointer(c, pointer, expr->loc, "This access would dereference a dropped pointer.");
		if (sa_can_report_unchecked_param(c, pointer))
		{
			sa_error_at(c, expr->loc, "This access may dereference a null pointer, check it first or mark the parameter non-null with '&'.");
		}
		sa_narrow_variable(c, pointer, SA_POSITIVE);
		return SA_UNKNOWN;
	}
	sa_analyse_expr(c, parent);
	return SA_UNKNOWN;
}

static SAValue sa_analyse_subscript_expr(SAContext *c, Expr *expr)
{
	if (expr->expr_kind == EXPR_SUBSCRIPT_ADDR) return sa_analyse_address_base(c, expr);
	Expr *base = exprptr(expr->subscript_expr.expr);
	bool is_null_or_offset_from_null = sa_is_null_or_offset_from_null(c, base);
	SAValue value = sa_analyse_expr(c, base);
	if (!c->skip_function && type_flatten(base->type)->type_kind == TYPE_POINTER)
	{
		if ((value == SA_ZERO || is_null_or_offset_from_null) && !c->state.is_dead)
		{
			if (c->report_level != SA_REPORT_NOTHING) sa_error_at(c, expr->loc, "This would dereference a null pointer.");
		}
		else
		{
			if (sa_can_report_unchecked_param(c, base))
			{
				sa_error_at(c, expr->loc, "This may dereference a null pointer, check it first or mark the parameter non-null with '&'.");
			}
			sa_narrow_variable(c, base, SA_POSITIVE);
		}
	}
	sa_check_dropped_pointer(c, base, expr->loc, "This would dereference a dropped pointer.");
	sa_analyse_index(c, expr);
	return SA_UNKNOWN;
}

static SAValue sa_analyse_slice_expr(SAContext *c, Expr *expr)
{
	Expr *base = exprptr(expr->slice_expr.expr);
	bool is_null_or_offset_from_null = sa_is_null_or_offset_from_null(c, base);
	SAValue base_value = sa_analyse_expr(c, base);
	Range *range = &expr->slice_expr.range;
	Expr *start_expr = range->range_type == RANGE_CONST_RANGE ? NULL : exprptr(range->start);
	SAValue start = start_expr ? sa_analyse_expr(c, start_expr) : SA_UNKNOWN;
	Expr *end_expr = range->range_type == RANGE_DYNAMIC ? exprptrzero(range->end) : NULL;
	SAValue end = end_expr ? sa_analyse_expr(c, end_expr) : SA_UNKNOWN;
	if (!sa_can_report_certain_errors(c)) return SA_UNKNOWN;
	bool is_pointer = type_flatten(base->type)->type_kind == TYPE_POINTER;
	if (is_pointer && (base_value == SA_ZERO || is_null_or_offset_from_null))
	{
		bool empty;
		switch (range->range_type)
		{
			case RANGE_CONST_RANGE:
				empty = range->len_index == 0;
				break;
			case RANGE_CONST_LEN:
				empty = range->const_end == 0;
				break;
			case RANGE_DYNAMIC:
				empty = range->is_len && end == SA_ZERO;
				break;
			default:
				empty = false;
				break;
		}
		if (!empty) sa_error_at(c, expr->loc, "This would slice a null pointer with a length that may be non-zero.");
	}
	if (!start_expr) return SA_UNKNOWN;
	if ((start & SA_NEGATIVE) && !is_pointer) sa_check_negative_index(c, start_expr, start, false);
	if (range->end_from_end)
	{
		if (end == SA_NEGATIVE || (end == SA_ZERO && !range->is_len))
		{
			sa_error_at(c, end_expr->loc, "This end index is always out of bounds.");
		}
		return SA_UNKNOWN;
	}
	if (range->is_len)
	{
		if (end_expr && (end & SA_NEGATIVE)) sa_check_negative_index(c, end_expr, end, true);
		return SA_UNKNOWN;
	}
	if (end == SA_NEGATIVE && start == SA_POSITIVE && !range->start_from_end)
	{
		sa_error_at(c, end_expr->loc, "This end index is always out of bounds.");
	}
	return SA_UNKNOWN;
}

static SAValue sa_analyse_make_slice_expr(SAContext *c, Expr *expr)
{
	if (!expr->make_slice_expr.len) return SA_ZERO;
	Expr *ptr = expr->make_slice_expr.ptr;
	bool is_null_or_offset_from_null = sa_is_null_or_offset_from_null(c, ptr);
	SAValue value = sa_analyse_expr(c, ptr);
	if ((value == SA_ZERO || is_null_or_offset_from_null) && sa_can_report_certain_errors(c))
	{
		sa_error_at(c, expr->loc, "This would slice a null pointer with a length that may be non-zero.");
		return SA_UNKNOWN;
	}
	return SA_POSITIVE;
}

static void sa_analyse_index(SAContext *c, Expr *expr)
{
	Expr *index = exprptr(expr->subscript_expr.index.expr);
	SAValue value = sa_analyse_expr(c, index);
	if (!(value & SA_NEGATIVE) || !sa_can_report_certain_errors(c)) return;
	switch (type_flatten(exprptr(expr->subscript_expr.expr)->type)->type_kind)
	{
		case TYPE_ARRAY:
		case TYPE_SLICE:
		case VECTORS:
			sa_check_negative_index(c, index, value, false);
			return;
		default:
			return;
	}
}

static void sa_check_negative_index(SAContext *c, Expr *index, SAValue value, bool is_len)
{
	bool has_param = false;
	if (value == SA_NEGATIVE)
	{
		sa_error_at(c, index->loc, is_len ? "This length is always negative." : "This index is always negative, which is only allowed for pointers.");
		return;
	}
	if (!sa_can_report_possible_errors(c) || !sa_uses_only_unchecked_params(c, index, &has_param) || !has_param) return;
	sa_error_at(c, index->loc, is_len ? "This length may be negative, check it first or add an '@require'." : "This index may be negative, check it first or add an '@require'.");
}

static SAValue sa_analyse_address_base(SAContext *c, Expr *expr)
{
	RETRY:;
	switch (expr->expr_kind)
	{
		case EXPR_ACCESS_RESOLVED:
			if (expr->access_resolved_expr.ref->decl_kind == DECL_FUNC)
			{
				sa_analyse_expr(c, expr->access_resolved_expr.parent);
				return SA_UNKNOWN;
			}
			expr = expr->access_resolved_expr.parent;
			goto RETRY;
		case EXPR_SUBSCRIPT:
		case EXPR_SUBSCRIPT_ADDR:
		{
			Expr *base = exprptr(expr->subscript_expr.expr);
			SAValue value = SA_UNKNOWN;
			TypeKind kind = type_flatten(base->type)->type_kind;
			if (kind == TYPE_POINTER || kind == TYPE_SLICE)
			{
				sa_analyse_expr(c, base);
			}
			else
			{
				value = sa_analyse_address_base(c, base);
			}
			sa_analyse_index(c, expr);
			return value;
		}
		case EXPR_UNARY:
			if (expr->unary_expr.operator == UNARYOP_DEREF)
			{
				sa_analyse_expr(c, expr->unary_expr.expr);
				return SA_UNKNOWN;
			}
			FALLTHROUGH;
		default:
			sa_analyse_expr(c, expr);
			return expr->expr_kind == EXPR_IDENTIFIER ? sa_value_of_decl_address(expr->ident_expr) : SA_POSITIVE;
	}
}

INLINE SAValue sa_value_of_decl_address(Decl *decl)
{
	return decl_may_be_missing(decl) ? SA_UNKNOWN : SA_POSITIVE;
}

INLINE Expr *sa_flatten_expr(Expr *expr)
{
	RETRY:;
	switch (expr->expr_kind)
	{
		case EXPR_RVALUE:
		case EXPR_SLICE_LEN:
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_RECAST:
			if (type_flatten(expr->type)->type_kind != type_flatten(expr->inner_expr->type)->type_kind) return expr;
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_EXT_TRUNC:
		{
			Expr *inner = expr->ext_trunc_expr.inner;
			if (!sa_cast_keeps_sign(expr, inner->expr_kind == EXPR_SLICE_LEN ? SA_ZERO | SA_POSITIVE : SA_UNKNOWN)) return expr;
			expr = inner;
			goto RETRY;
		}
		default:
			return expr;
	}
}


static bool sa_cast_keeps_sign(Expr *expr, SAValue value)
{
	Type *to = type_flatten(expr->type);
	Type *from = type_flatten(expr->ext_trunc_expr.inner->type);
	if (!type_is_integer(to) || !type_is_integer(from)) return false;
	if (value == SA_ZERO) return true;
	if (type_size(to) < type_size(from)) return false;
	if (type_is_signed(from) == type_is_signed(to)) return true;
	if (type_is_signed(from)) return !(value & SA_NEGATIVE);
	return type_size(to) > type_size(from);
}

static bool sa_expr_is_null_const(Expr *expr)
{
	expr = sa_flatten_expr(expr);
	return expr_is_const_pointer(expr) && !expr->const_expr.ptr;
}

static bool sa_is_expect_builtin(Expr *expr)
{
	if (!expr->call_expr.is_builtin) return false;
	BuiltinFunction builtin = exprptr(expr->call_expr.function)->builtin_expr.builtin;
	if (builtin != BUILTIN_EXPECT && builtin != BUILTIN_EXPECT_WITH_PROBABILITY) return false;
	return expr_is_const(expr->call_expr.arguments[1]);
}

static Expr *sa_get_only_returned_expr(Expr *expr)
{
	if (expr->expr_kind == EXPR_CALL) return sa_is_expect_builtin(expr) ? expr->call_expr.arguments[0] : NULL;
	ASSERT(expr->expr_kind == EXPR_MACRO_BLOCK);
	FOREACH(Decl *, arg, expr->macro_block.arguments)
	{
		if (arg && arg->var.kind == VARDECL_PARAM) return NULL;
	}
	Ast *stmt = astptrzero(expr->macro_block.first_stmt);
	while (stmt && (stmt->ast_kind == AST_NOP_STMT || stmt->ast_kind == AST_CT_COMPOUND_STMT))
	{
		stmt = astptrzero(stmt->ast_kind == AST_NOP_STMT ? stmt->next : stmt->ct_compound_stmt);
	}
	if (!stmt || stmt->ast_kind != AST_BLOCK_EXIT_STMT || stmt->return_stmt.cleanup) return NULL;
	return stmt->return_stmt.expr;
}

static bool sa_condition_can_narrow_recursive(Expr *expr, int *remaining_exprs)
{
	if (--*remaining_exprs < 0) return false;
RETRY:;
	switch (expr->expr_kind)
	{
		case EXPR_IDENTIFIER:
		case EXPR_CONST:
			return true;
		case EXPR_RVALUE:
		case EXPR_RECAST:
		case EXPR_SLICE_LEN:
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_EXT_TRUNC:
			expr = expr->ext_trunc_expr.inner;
			goto RETRY;
		case EXPR_INT_TO_BOOL:
			expr = expr->int_to_bool_expr.inner;
			goto RETRY;
		case EXPR_CALL:
		case EXPR_MACRO_BLOCK:
			expr = sa_get_only_returned_expr(expr);
			if (!expr) return false;
			goto RETRY;
		case EXPR_UNARY:
			if (expr->unary_expr.operator != UNARYOP_NOT) return false;
			expr = expr->unary_expr.expr;
			goto RETRY;
		case EXPR_BINARY:
			switch (expr->binary_expr.operator)
			{
				case BINARYOP_AND:
				case BINARYOP_OR:
				case BINARYOP_EQ:
				case BINARYOP_NE:
				case BINARYOP_LT:
				case BINARYOP_LE:
				case BINARYOP_GT:
				case BINARYOP_GE:
					return sa_condition_can_narrow_recursive(exprptr(expr->binary_expr.left), remaining_exprs)
						&& sa_condition_can_narrow_recursive(exprptr(expr->binary_expr.right), remaining_exprs);
				default:
					return false;
			}
		default:
			return false;
	}
}

INLINE SAValue sa_negate_bool(SAValue value)
{
	switch (value)
	{
		case SA_ZERO: return SA_POSITIVE;
		case SA_POSITIVE: return SA_ZERO;
		default: return SA_UNKNOWN;
	}
	UNREACHABLE
}


INLINE bool sa_condition_can_narrow(Expr *expr)
{
RETRY:;
	switch (expr->expr_kind)
	{
		case EXPR_COND:
			expr = VECLAST(expr->cond_expr);
			goto RETRY;
		case EXPR_TWO:
			expr = expr->two_expr.last;
			goto RETRY;
		default:
			break;
	}
	int remaining_exprs = 16;
	return sa_condition_can_narrow_recursive(expr, &remaining_exprs);
}

static void sa_narrow_from_condition(SAContext *c, Expr *expr, bool truth)
{
	if (c->state.is_dead) return;
RETRY:;
	switch (expr->expr_kind)
	{
		case EXPR_CONST:
			if (expr->const_expr.const_kind == CONST_BOOL && expr->const_expr.b != truth) c->state.is_dead = true;
			return;
		case EXPR_IDENTIFIER:
			if (type_flatten(expr->type)->type_kind != TYPE_BOOL) return;
			sa_narrow_variable(c, expr, BOOLTOVAL(truth));
			return;
		case EXPR_RVALUE:
		case EXPR_RECAST:
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_COND:
			expr = VECLAST(expr->cond_expr);
			goto RETRY;
		case EXPR_TWO:
			expr = expr->two_expr.last;
			goto RETRY;
		case EXPR_CALL:
		case EXPR_MACRO_BLOCK:
			expr = sa_get_only_returned_expr(expr);
			if (!expr) return;
			goto RETRY;
		case EXPR_INT_TO_BOOL:
		{
			Expr *inner = expr->int_to_bool_expr.inner;
			bool non_null = truth != expr->int_to_bool_expr.negate;
			sa_narrow_variable(c, inner, non_null ? SA_NEGATIVE | SA_POSITIVE : SA_ZERO);
			return;
		}
		case EXPR_UNARY:
			if (expr->unary_expr.operator == UNARYOP_NOT)
			{
				expr = expr->unary_expr.expr;
				truth = !truth;
				goto RETRY;
			}
			return;
		case EXPR_BINARY:
		{
			Expr *left = exprptr(expr->binary_expr.left);
			Expr *right = exprptr(expr->binary_expr.right);
			switch (expr->binary_expr.operator)
			{
				case BINARYOP_AND:
					if (!truth) return;
					sa_narrow_from_condition(c, left, true);
					sa_narrow_from_condition(c, right, true);
					return;
				case BINARYOP_OR:
					if (truth) return;
					sa_narrow_from_condition(c, left, false);
					sa_narrow_from_condition(c, right, false);
					return;
				case BINARYOP_LT:
				case BINARYOP_LE:
				case BINARYOP_GT:
				case BINARYOP_GE:
					if (type_is_integer(type_flatten(left->type))) sa_narrow_from_comparison(c, expr->binary_expr.operator, truth, left, right);
					return;
				case BINARYOP_EQ:
				case BINARYOP_NE:
				{
					Type *flat = type_flatten(left->type);
					if (type_is_integer(flat))
					{
						sa_narrow_from_comparison(c, expr->binary_expr.operator, truth, left, right);
						return;
					}
					bool is_eq = (expr->binary_expr.operator == BINARYOP_EQ) == truth;
					if (flat->type_kind == TYPE_BOOL)
					{
						Expr *other = left;
						Expr *known_expr = sa_flatten_expr(right);
						SAValue known = SA_UNKNOWN;
						if (known_expr->expr_kind == EXPR_CONST || known_expr->expr_kind == EXPR_IDENTIFIER) known = sa_analyse_expr(c, known_expr);
						if (known == SA_UNKNOWN)
						{
							other = right;
							known_expr = sa_flatten_expr(left);
							if (known_expr->expr_kind != EXPR_CONST && known_expr->expr_kind != EXPR_IDENTIFIER) return;
							known = sa_analyse_expr(c, known_expr);
							if (known == SA_UNKNOWN) return;
						}
						sa_narrow_from_condition(c, other, (known == SA_POSITIVE) == is_eq);
						return;
					}
					SAValue value = BOOLTOVAL(!is_eq);
					if (sa_expr_is_null_const(right))
					{
						sa_narrow_variable(c, left, value);
						return;
					}
					if (sa_expr_is_null_const(left)) sa_narrow_variable(c, right, value);
					return;
				}
				default:
					return;
			}
		}
		default:
			return;
	}
	UNREACHABLE_VOID
}

static void sa_narrow_variable(SAContext *c, Expr *expr, SAValue value)
{
	expr = sa_flatten_expr(expr);
	if (expr->expr_kind != EXPR_IDENTIFIER) return;
	SAVariableIndex variable_index = sa_find_variable_unless_address_taken(c, expr->ident_expr);
	if (variable_index < 0) return;
	SAValue current = sa_analyse_ident_expr(c, expr);
	SAValue narrowed = current & value;
	c->state.holds_unchecked_param &= ~(1ULL << variable_index);
	if (narrowed == current) return;
	// Path is dead if there are no valid states.
	if (!narrowed)
	{
		c->state.is_dead = true;
		return;
	}
	SABitSet holds_dropped_pointer = c->state.holds_dropped_pointer;
	sa_set_variable_value(c, variable_index, narrowed);
	c->state.holds_dropped_pointer = holds_dropped_pointer;
}

static bool sa_sign_compare_possible(BinaryOp op, bool truth, int left, int right)
{
	bool same_nonzero = left == right && left != SA_ZERO;
	switch (op)
	{
		case BINARYOP_LT: return truth ? left < right || same_nonzero : left >= right;
		case BINARYOP_LE: return truth ? left <= right : left > right || same_nonzero;
		case BINARYOP_GT: return truth ? left > right || same_nonzero : left <= right;
		case BINARYOP_GE: return truth ? left >= right : left < right || same_nonzero;
		case BINARYOP_EQ: return truth ? left == right : left != right || same_nonzero;
		case BINARYOP_NE: return truth ? left != right || same_nonzero : left == right;
		default: UNREACHABLE
	}
}

static void sa_keep_possible_signs(BinaryOp op, bool truth, SAValue *left, SAValue *right)
{
	int left_ok = 0;
	int right_ok = 0;
	for (int l = SA_NEGATIVE; l <= SA_POSITIVE; l <<= 1)
	{
		if (!(*left & l)) continue;
		for (int r = SA_NEGATIVE; r <= SA_POSITIVE; r <<= 1)
		{
			if (!(*right & r) || !sa_sign_compare_possible(op, truth, l, r)) continue;
			left_ok |= l;
			right_ok |= r;
		}
	}
	*left = (SAValue)left_ok;
	*right = (SAValue)right_ok;
}

static SAValue sa_compare_signs(BinaryOp op, SAValue left, SAValue right)
{
	SAValue l = left;
	SAValue r = right;
	sa_keep_possible_signs(op, true, &l, &r);
	if (!l) return SA_ZERO;
	sa_keep_possible_signs(op, false, &left, &right);
	if (!left) return SA_POSITIVE;
	return SA_UNKNOWN;
}

static void sa_narrow_from_comparison(SAContext *c, BinaryOp op, bool truth, Expr *left, Expr *right)
{
	SAValue l = sa_analyse_expr(c, left);
	SAValue r = sa_analyse_expr(c, right);
	sa_keep_possible_signs(op, truth, &l, &r);
	sa_narrow_variable(c, left, l);
	sa_narrow_variable(c, right, r);
}

static void sa_set_tested_params_checked(SAContext *c, Expr *expr)
{
RETRY:;
	switch (expr->expr_kind)
	{
		case EXPR_IDENTIFIER:
		{
			SAVariableIndex variable_index = sa_find_variable_unless_address_taken(c, expr->ident_expr);
			if (variable_index >= 0) c->state.holds_unchecked_param &= ~(1ULL << variable_index);
			return;
		}
		case EXPR_RVALUE:
		case EXPR_RECAST:
		case EXPR_SLICE_LEN:
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_EXT_TRUNC:
			expr = expr->ext_trunc_expr.inner;
			goto RETRY;
		case EXPR_INT_TO_BOOL:
			expr = expr->int_to_bool_expr.inner;
			goto RETRY;
		case EXPR_DECL:
			expr = expr->decl_expr->var.init_expr;
			goto RETRY;
		case EXPR_UNARY:
			if (expr->unary_expr.operator != UNARYOP_NOT) return;
			expr = expr->unary_expr.expr;
			goto RETRY;
		case EXPR_BINARY:
		{
			BinaryOp op = expr->binary_expr.operator;
			if (op != BINARYOP_ASSIGN && op != BINARYOP_AND && op != BINARYOP_OR && (op < BINARYOP_GT || op > BINARYOP_EQ)) return;
			sa_set_tested_params_checked(c, exprptr(expr->binary_expr.left));
			expr = exprptr(expr->binary_expr.right);
			goto RETRY;
		}
		case EXPR_CALL:
		case EXPR_MACRO_BLOCK:
		{
			if (type_flatten(expr->type)->type_kind != TYPE_BOOL) return;
			Expr *returned = sa_get_only_returned_expr(expr);
			if (returned)
			{
				expr = returned;
				goto RETRY;
			}
			if (expr->expr_kind == EXPR_CALL)
			{
				FOREACH(Expr *, arg, expr->call_expr.arguments)
				{
					if (arg) sa_set_tested_params_checked(c, arg);
				}
				return;
			}
			FOREACH(Decl *, param, expr->macro_block.arguments)
			{
				if (param->var.init_expr) sa_set_tested_params_checked(c, param->var.init_expr);
			}
			return;
		}
		default:
			return;
	}
}

static bool sa_uses_only_unchecked_params(SAContext *c, Expr *expr, bool *has_param)
{
RETRY:;
	expr = sa_flatten_expr(expr);
	switch (expr->expr_kind)
	{
		case EXPR_CONST:
			return true;
		case EXPR_IDENTIFIER:
			if (!sa_is_unchecked_param(c, expr)) return false;
			*has_param = true;
			return true;
		case EXPR_CALL:
		case EXPR_MACRO_BLOCK:
			expr = sa_get_only_returned_expr(expr);
			if (!expr) return false;
			goto RETRY;
		case EXPR_INT_TO_BOOL:
			expr = expr->int_to_bool_expr.inner;
			goto RETRY;
		case EXPR_UNARY:
			if (expr->unary_expr.operator != UNARYOP_NOT) return false;
			expr = expr->unary_expr.expr;
			goto RETRY;
		case EXPR_BINARY:
			switch (expr->binary_expr.operator)
			{
				case BINARYOP_LT:
				case BINARYOP_LE:
				case BINARYOP_GT:
				case BINARYOP_GE:
				case BINARYOP_EQ:
				case BINARYOP_NE:
					return sa_uses_only_unchecked_params(c, exprptr(expr->binary_expr.left), has_param)
						&& sa_uses_only_unchecked_params(c, exprptr(expr->binary_expr.right), has_param);
				default:
					return false;
			}
		default:
			return false;
	}
}

static SAValue sa_sign_after_arithmetic(BinaryOp op, SAValue left, SAValue right)
{
	switch (op)
	{
		case BINARYOP_MULT:
			if (left == SA_ZERO || right == SA_ZERO) return SA_ZERO;
			return SA_UNKNOWN;
		case BINARYOP_ADD:
		case BINARYOP_BIT_XOR:
			if (left == SA_ZERO) return right;
			if (right == SA_ZERO) return left;
			return SA_UNKNOWN;
		case BINARYOP_SUB:
			if (right == SA_ZERO) return left;
			return SA_UNKNOWN;
		case BINARYOP_DIV:
		case BINARYOP_MOD:
			if (left == SA_ZERO) return SA_ZERO;
			return SA_UNKNOWN;
		case BINARYOP_SHL:
		case BINARYOP_SHR:
			if (left == SA_ZERO) return SA_ZERO;
			if (right == SA_ZERO) return left;
			return SA_UNKNOWN;
		case BINARYOP_BIT_AND:
			if (left == SA_ZERO || right == SA_ZERO) return SA_ZERO;
			if (left == SA_NEGATIVE && right == SA_NEGATIVE) return SA_NEGATIVE;
			if (!(left & SA_NEGATIVE) || !(right & SA_NEGATIVE)) return SA_ZERO | SA_POSITIVE;
			return SA_UNKNOWN;
		case BINARYOP_BIT_OR:
			if (left == SA_ZERO) return right;
			if (right == SA_ZERO) return left;
			if (left == SA_NEGATIVE || right == SA_NEGATIVE) return SA_NEGATIVE;
			if (!(left & SA_NEGATIVE) && !(right & SA_NEGATIVE)) return SA_ZERO | SA_POSITIVE;
			return SA_UNKNOWN;
		default:
			return SA_UNKNOWN;
	}
}

static bool sa_is_inside_local_variable(Expr *expr)
{
	while (true)
	{
		if (expr->expr_kind == EXPR_ACCESS_RESOLVED)
		{
			if (expr->access_resolved_expr.ref->decl_kind == DECL_FUNC) return false;
			expr = expr->access_resolved_expr.parent;
			continue;
		}
		if (expr->expr_kind != EXPR_SUBSCRIPT && expr->expr_kind != EXPR_SUBSCRIPT_ADDR) break;
		expr = exprptr(expr->subscript_expr.expr);
		if (type_flatten(expr->type)->type_kind != TYPE_ARRAY) return false;
	}
	if (expr->expr_kind != EXPR_IDENTIFIER) return false;
	Decl *decl = decl_raw(expr->ident_expr);
	if (decl->decl_kind != DECL_VAR) return false;
	if (decl->var.kind == VARDECL_PARAM) return true;
	return decl->var.kind == VARDECL_LOCAL && !decl->var.is_static && !decl->var.is_threadlocal;
}

static bool sa_is_local_address(SAContext *c, Expr *expr)
{
	expr = sa_flatten_expr(expr);
	if (expr->expr_kind == EXPR_IDENTIFIER)
	{
		SAVariableIndex variable_index = sa_find_variable_unless_address_taken(c, expr->ident_expr);
		return variable_index >= 0 && BIT_SET(c->state.holds_local_address, variable_index);
	}
	if (expr->expr_kind == EXPR_SUBSCRIPT_ADDR) return sa_is_inside_local_variable(expr);
	if (expr->expr_kind == EXPR_SLICE)
	{
		Expr *sliced = exprptr(expr->slice_expr.expr);
		return type_flatten(sliced->type)->type_kind == TYPE_ARRAY && sa_is_inside_local_variable(sliced);
	}
	if (expr->expr_kind != EXPR_UNARY) return false;
	if (expr->unary_expr.operator == UNARYOP_TADDR) return true;
	return expr->unary_expr.operator == UNARYOP_ADDR && sa_is_inside_local_variable(expr->unary_expr.expr);
}

static bool sa_is_null_or_offset_from_null(SAContext *c, Expr *expr)
{
	expr = sa_flatten_expr(expr);
	switch (expr->expr_kind)
	{
		case EXPR_IDENTIFIER:
		{
			if (type_flatten(expr->type)->type_kind != TYPE_POINTER) return false;
			SAVariableIndex variable_index = sa_find_variable_unless_address_taken(c, expr->ident_expr);
			return variable_index >= 0 && BIT_SET(c->state.known_zero | c->state.offset_from_null, variable_index);
		}
		case EXPR_POINTER_OFFSET:
			return sa_is_null_or_offset_from_null(c, exprptr(expr->pointer_offset_expr.ptr));
		case EXPR_UNARY:
			if (expr->unary_expr.operator != UNARYOP_ADDR) return false;
			expr = expr->unary_expr.expr;
			break;
		case EXPR_SUBSCRIPT_ADDR:
			break;
		default:
			return false;
	}
	while (true)
	{
		switch (expr->expr_kind)
		{
			case EXPR_ACCESS_RESOLVED:
				if (expr->access_resolved_expr.ref->decl_kind == DECL_FUNC) return false;
				expr = expr->access_resolved_expr.parent;
				continue;
			case EXPR_SUBSCRIPT:
			case EXPR_SUBSCRIPT_ADDR:
			{
				Expr *base = exprptr(expr->subscript_expr.expr);
				TypeKind kind = type_flatten(base->type)->type_kind;
				if (kind == TYPE_POINTER) return sa_is_null_or_offset_from_null(c, base);
				if (kind == TYPE_SLICE) return false;
				expr = base;
				continue;
			}
			case EXPR_UNARY:
				return expr->unary_expr.operator == UNARYOP_DEREF && sa_is_null_or_offset_from_null(c, expr->unary_expr.expr);
			default:
				return false;
		}
	}
}

static void sa_report_stored_local_addresses(SAContext *c)
{
	if (!sa_can_report_certain_errors(c)) return;
	SABitSet globals_holding_local_address = c->state.globals_holding_local_address & ~c->reported_globals;
	c->reported_globals |= globals_holding_local_address;
	for (int i = 0; i < c->tracked_global_count; i++)
	{
		if (!BIT_SET(globals_holding_local_address, i)) continue;
		sa_error_at(c, c->state.local_address_store_locs[i], "The address of a local variable is stored here and is still held when the function returns.");
	}
}

static bool sa_error_at(SAContext *c, SourceLocId loc, const char *message)
{
	FOREACH(SourceLocId, report, c->reported_locations)
	{
		if (report == loc) return false;
	}
	vec_add(c->reported_locations, loc);
	WarningLevel level = compiler.build.warnings.sa_bugs;
	switch (level)
	{
		case WARNING_SILENT:
			return false;
		case WARNING_WARN:
			sema_warning_at(loc, "%s", message);
			break;
		case WARNING_ERROR:
		default:
			print_error_at(loc, "%s", message);
			break;
	}
	for (SAInlinedCall *inlined_call = c->inlined_call; inlined_call; inlined_call = inlined_call->outer)
	{
		if (inlined_call->call_loc == loc) continue;
		loc = inlined_call->call_loc;
		sema_note_prev_at(loc, "Inlined from here.");
	}
	return true;
}

static SAVariableIndex sa_find_variable_holding_pointer(SAContext *c, Expr *expr)
{
	switch (type_flatten(expr->type)->type_kind)
	{
		case TYPE_POINTER:
		case TYPE_SLICE:
		case TYPE_ANY:
			break;
		default:
			return -1;
	}
	expr = sa_flatten_expr(expr);
	if (expr->expr_kind == EXPR_PTR_ACCESS) expr = sa_flatten_expr(expr->inner_expr);
	return expr->expr_kind == EXPR_IDENTIFIER ? sa_find_variable_unless_address_taken(c, expr->ident_expr) : -1;
}

static bool sa_is_dropped_pointer(SAContext *c, Expr *expr)
{
	SAVariableIndex variable_index = sa_find_variable_holding_pointer(c, expr);
	return variable_index >= 0 && BIT_SET(c->state.holds_dropped_pointer & ~c->state.known_zero, variable_index);
}

static void sa_set_pointer_dropped(SAContext *c, Expr *expr)
{
	SAVariableIndex variable_index = sa_find_variable_holding_pointer(c, expr);
	if (variable_index >= 0) c->state.holds_dropped_pointer |= 1ULL << variable_index;
}

static void sa_check_dropped_pointer(SAContext *c, Expr *expr, SourceLocId loc, const char *message)
{
	if (!sa_can_report_certain_errors(c) || !sa_is_dropped_pointer(c, expr)) return;
	sa_error_at(c, loc, message);
	c->state.holds_dropped_pointer &= ~(1ULL << sa_find_variable_holding_pointer(c, expr));
}

static void sa_check_dropped_argument(SAContext *c, Decl *param, Expr *arg)
{
	if (!param->var.in_param && !param->var.out_param && !param->var.init_param && !param->var.own_param && !param->var.drop_param) return;
	if (arg->expr_kind == EXPR_DECL) arg = arg->decl_expr->var.init_expr;
	sa_check_dropped_pointer(c, arg, arg->loc, "This pointer has already been dropped.");
}