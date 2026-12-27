// Copyright (c) 2026 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.

#include "sema_internal.h"

#define MAX_SLOTS 64
#define MAX_ESCAPES 8
#define MAX_LOOP_PASSES 8
#define MAX_FUNCTION_LOOP_PASSES 64
#define BIT_SET(_x, _bit) (((_x) >> (_bit)) & 1)
#define BOOLTOVAL(_x) ((_x) ? SA_POSITIVE : SA_ZERO)

typedef uint64_t FlagSlot;
typedef int SASlotId;

typedef struct
{
	FlagSlot is_null;
	FlagSlot not_null;
	FlagSlot not_negative;
	FlagSlot not_positive;
	FlagSlot maybe_null;
	FlagSlot invalid;
	FlagSlot local;
	FlagSlot escaped;
	SourceLocId escape_stores[MAX_ESCAPES];
	bool maybe_checked;
	bool dead;
	bool excused; // An optional that failed skipped this state, but is not yet handled.
} SAState;

typedef enum
{
	SA_NEGATIVE = 1,
	SA_ZERO = 2,
	SA_POSITIVE = 4,
	SA_UNKNOWN = 7,
} SAValue;

typedef struct SALoop_
{
	Ast *stmt;
	SAState breaks;
	SAState continues;
	bool cond_unknown;
	int case_index;
	struct SALoop_ *outer;
} SALoop;

typedef struct SABlock_
{
	BlockExit **exit;
	SourceLocId loc;
	SAState state;
	SAState *excused;
	SAValue value;
	struct SABlock_ *outer;
} SABlock;

typedef struct
{
	bool bail;
	bool guarded;
	bool in_proble_pass;
	int slot_count;
	int global_count;
	int loop_passes;
	FlagSlot untracked; // Taken address, so no tracking.
	FlagSlot reported;
	SourceLocId *reports;
	DeclId slots[MAX_SLOTS];
	int writes[MAX_SLOTS];
	DeclId globals[MAX_ESCAPES];
	SAState state;
	SAState *excused;
	SALoop *loop;
	SABlock *block;
} SAContext;


static void sa_analyse_functions(Decl **functions);
static void sa_analyse_function(SAContext *c, Decl *func);
static void sa_analyse_stmt(SAContext *c, Ast *stmt);
static void sa_analyse_stmt_chain(SAContext *c, AstId ast_id);
static void sa_analyse_expr_stmt(SAContext *c, Expr *expr);
static void sa_analyse_return(SAContext *c, Ast *stmt);
static void sa_analyse_block_exit(SAContext *c, Ast *stmt);
static void sa_analyse_assert(SAContext *c, Expr *expr, Ast *stmt);
static void sa_analyse_if(SAContext *c, Ast *stmt);
static void sa_analyse_for(SAContext *c, Ast *stmt);
static void sa_analyse_switch(SAContext *c, Ast *stmt);
static SAValue sa_analyse_case(SAContext *c, Ast *stmt, Expr *cond, SAValue value);
static SAValue sa_compare_case(SAContext *c, BinaryOp op, Expr *cond, SAValue value, Expr *expr);
static void sa_analyse_nextcase(SAContext *c, Ast *stmt);
static void sa_analyse_break_continue(SAContext *c, Ast *stmt);
static SAValue sa_analyse_declare(SAContext *c, Decl *decl);
static void sa_analyse_loop_cond(SAContext *c, Expr *cond, SAState *exit);
static SAValue sa_compare_signs(BinaryOp op, SAValue left, SAValue right);
static SAValue sa_arithmetic_signs(BinaryOp op, SAValue left, SAValue right);
static bool sa_sign_compare_possible(BinaryOp op, bool truth, int left, int right);
static void sa_filter_signs(BinaryOp op, bool truth, SAValue *left, SAValue *right);
static bool sa_is_maybe_checked(SAContext *c);
static void sa_set_excused(SAContext *c, SAState *excused);
static void sa_join_excused(SAContext *c, SAState *excused);
static void sa_exit_excused(SAContext *c, SAState *excused);

static SAValue sa_analyse_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_optional(SAContext *c, Expr *expr, SAState *excused);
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
static void sa_analyse_call_contracts(SAContext *c, Expr *expr, int *writes);
static SAValue sa_analyse_ternary_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_slice_expr(SAContext *c, Expr *expr);
static SAValue sa_analyse_make_slice_expr(SAContext *c, Expr *expr);
static SAState sa_analyse_loop_pass(SAContext *c, Ast *stmt, SAState head, SAState *exit);
static void sa_analyse_index(SAContext *c, Expr *expr);
static void sa_check_negative_index(SAContext *c, Expr *index, SAValue value, bool is_len);

static bool sa_expr_is_null_const(Expr *expr);
static bool sa_error_at(SAContext *c, SourceLocId loc, const char *message);
static void sa_narrow(SAContext *c, Expr *expr, bool truth);
static void sa_narrow_nullable(SAContext *c, Expr *expr, SAValue nullability);
static void sa_narrow_compare(SAContext *c, BinaryOp op, bool truth, Expr *left, Expr *right);
static bool sa_maybe_null(SAContext *c, Expr *expr);
static bool sa_only_params(SAContext *c, Expr *expr, bool *has_param);
static bool sa_is_stack_object(Expr *expr);
static bool sa_is_stack_address(SAContext *c, Expr *expr);
static bool sa_is_invalid_pointer(SAContext *c, Expr *expr);
static void sa_check_escapes(SAContext *c);
static int sa_write_count(SAContext *c, Expr *expr);

INLINE bool sa_expr_is_simple(Expr *expr);
static bool sa_is_expect(Expr *expr);
INLINE bool sa_report_maybe_null(SAContext *c, Expr *expr);
INLINE SAValue sa_negate(SAValue value);
INLINE Expr *sa_flatten_expr(Expr *expr);
static bool sa_ext_keeps_sign(Expr *expr, SAValue value);
INLINE SAValue sa_decl_address(Decl *decl);

static SAState sa_state_join(SAState a, SAState b);
static bool sa_state_equal(SAState a, SAState b);
static SASlotId sa_allocate_slot(SAContext *c, Decl *decl);
static void sa_set_slot_nullability(SAContext *c, SASlotId slot, SAValue nullability);
static SASlotId sa_find_slot(SAContext *c, Decl *decl);
static SASlotId sa_find_tracked_slot(SAContext *c, Decl *decl);
static SAValue sa_joined_value(Expr *expr, SAValue value);
static SALoop *sa_find_loop(SAContext *c, AstId stmt);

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
	SAContext context = { .reports = NULL };
	FOREACH(Decl *, func, functions)
	{
		if (func->decl_kind != DECL_FUNC || !func->func_decl.body || !func->is_body_checked) continue;
		if (!func->is_live) continue;
		sa_analyse_function(&context, func);
	}
}

static void sa_analyse_function(SAContext *c, Decl *func)
{
	c->bail = false;
	c->state = (SAState) { .dead = false };
	c->untracked = 0;
	c->slot_count = 0; // No slots in use
	c->guarded = false;
	c->in_proble_pass = false;
	c->loop = NULL;
	c->loop_passes = 0;
	c->global_count = 0;
	if (c->reports) vec_resize(c->reports, 0);
	c->reported = 0;
	c->block = NULL;
	c->excused = NULL;

	FOREACH(Decl *, param, func->func_decl.signature.params)
	{
		if (!param) continue;
		SASlotId slot = sa_allocate_slot(c, param);
		if (slot < 0) continue;
		sa_set_slot_nullability(c, slot, param->var.not_null ? SA_POSITIVE : SA_UNKNOWN);
		if (param->var.not_null) continue;
		if (func->docs)
		{
			c->state.maybe_null |= 1ULL << slot;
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
		if (c->bail) break;
	}
	sa_check_escapes(c);
}

static void sa_analyse_stmt(SAContext *c, Ast *stmt)
{
	if (!stmt || c->bail || c->state.dead) return;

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
			sa_analyse_block_exit(c, stmt);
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
			c->bail = true;
			return;
	}
	UNREACHABLE_VOID;
}

static void sa_analyse_stmt_chain(SAContext *c, AstId ast_id)
{
	SAState *excused_old = c->excused;
	c->excused = NULL;
	while (ast_id)
	{
		Ast *ast = astptr(ast_id);
		sa_analyse_stmt(c, ast);
		ast_id = ast->next;
	}
	c->excused = excused_old;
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
	SAValue state;
	bool invalid = init && sa_is_invalid_pointer(c, init);
	if (init)
	{
		state = sa_analyse_expr(c, init);
	}
	else
	{
		state = decl->var.no_init ? SA_UNKNOWN : SA_ZERO;
	}
	SASlotId slot = sa_allocate_slot(c, decl);
	if (slot >= 0)
	{
		bool maybe_null = init && sa_maybe_null(c, init);
		bool local = init && sa_is_stack_address(c, init);
		sa_set_slot_nullability(c, slot, state);
		if (maybe_null) c->state.maybe_null |= 1ULL << slot;
		if (local) c->state.local |= 1ULL << slot;
		if (invalid) c->state.invalid |= 1ULL << slot;
	}
	return state;
}

static void sa_analyse_return(SAContext *c, Ast *stmt)
{
	Expr *expr = stmt->return_stmt.expr;
	SAState excused_state;
	sa_analyse_optional(c, expr, &excused_state);
	if (expr && !c->bail && !c->state.dead && !c->in_proble_pass && sa_is_stack_address(c, expr))
	{
		sa_error_at(c, expr->loc, "A pointer to a local variable will be invalid once the function returns. "
								  "Allocate the data on the heap or temp memory to return a pointer.");
	}
	sa_analyse_stmt_chain(c, stmt->return_stmt.cleanup);
	sa_check_escapes(c);
	c->state = excused_state;
	sa_analyse_stmt_chain(c, stmt->return_stmt.cleanup_fail);
	sa_check_escapes(c);
	c->state.dead = true;
}

static SABlock *sa_find_block(SAContext *c, BlockExit **exit)
{
	SABlock *block = c->block;
	while (block && block->exit != exit) block = block->outer;
	return block;
}

static void sa_analyse_block_exit(SAContext *c, Ast *stmt)
{
	SABlock *block = sa_find_block(c, stmt->return_stmt.block_exit_ref);
	if (!block)
	{
		c->bail = true;
		return;
	}
	SAState excused_state;
	SAValue value = sa_analyse_optional(c, stmt->return_stmt.expr, &excused_state);
	sa_analyse_stmt_chain(c, stmt->return_stmt.cleanup);
	if (!c->state.dead)
	{
		block->value |= value;
		block->state = sa_state_join(block->state, c->state);
	}
	c->state = excused_state;
	sa_analyse_stmt_chain(c, stmt->return_stmt.cleanup_fail);
	sa_set_excused(c, block->excused);
	c->state.dead = true;
}

static SAValue sa_analyse_macro_block(SAContext *c, Expr *expr)
{
	FOREACH(Decl *, arg, expr->macro_block.arguments)
	{
		if (!decl_is_defaulted_var(arg)) sa_analyse_declare(c, arg);
	}
	SABlock block = { // NOLINT
		.exit = expr->macro_block.block_exit,
		.loc = expr->loc,
		.state.dead = true,
		.excused = c->excused,
		.outer = c->block };
	c->block = &block;
	sa_analyse_stmt_chain(c, expr->macro_block.first_stmt);
	c->block = block.outer;
	if (!c->state.dead) block.value = SA_UNKNOWN;
	c->state = sa_state_join(block.state, c->state);
	if (expr->macro_block.is_noreturn) c->state.dead = true;
	return sa_joined_value(expr, block.value);
}

static SAValue sa_joined_value(Expr *expr, SAValue value)
{
	if (type_is_integer(type_flatten(expr->type))) return value ? value : SA_UNKNOWN;
	return value == SA_ZERO || value == SA_POSITIVE ? value : SA_UNKNOWN;
}

static SAValue sa_analyse_ternary_expr(SAContext *c, Expr *expr)
{
	Expr *cond = exprptr(expr->ternary_expr.cond);
	SAValue value = sa_analyse_expr(c, cond);
	bool is_simple = sa_expr_is_simple(cond);
	SAState stored = c->state;
	bool guarded = c->guarded;
	if (value == SA_UNKNOWN) c->guarded = true;
	if (is_simple) sa_narrow(c, cond, true);
	if (value == SA_ZERO) c->state.dead = true;
	SAValue then_value = sa_analyse_expr(c, exprptr(expr->ternary_expr.then_expr));
	SAState then_state = c->state;
	c->state = stored;
	if (is_simple) sa_narrow(c, cond, false);
	if (value == SA_POSITIVE) c->state.dead = true;
	SAValue else_value = sa_analyse_expr(c, exprptr(expr->ternary_expr.else_expr));
	c->guarded = guarded;
	bool one_arm_exits = then_state.dead != c->state.dead;
	SAValue result = (then_state.dead ? 0 : then_value) | (c->state.dead ? 0 : else_value);
	c->state = sa_state_join(then_state, c->state);
	if (value == SA_UNKNOWN && one_arm_exits) c->state.maybe_checked = true;
	return sa_joined_value(expr, result);
}

static void sa_analyse_assert(SAContext *c, Expr *expr, Ast *stmt)
{
	if (c->bail) return;
	bool is_ensure = stmt->assert_stmt.is_ensure;
	SourceLocId loc = exprptr(stmt->assert_stmt.expr)->loc;
	Expr *inner = sa_flatten_expr(expr);
	if (is_ensure && inner->expr_kind == EXPR_BINARY && inner->binary_expr.operator == BINARYOP_AND)
	{
		sa_analyse_assert(c, exprptr(inner->binary_expr.left), stmt);
		sa_analyse_assert(c, exprptr(inner->binary_expr.right), stmt);
		return;
	}
	SAValue value = sa_analyse_expr(c, expr);
	if (c->bail) return;
	bool was_dead = c->state.dead;
	bool has_param = false;
	if (value == SA_UNKNOWN && !is_ensure && !was_dead && !c->in_proble_pass && !c->guarded
		&& !sa_is_maybe_checked(c) && sa_only_params(c, expr, &has_param) && has_param)
	{
		sa_error_at(c, loc, "This assertion may fail, check the value first or add an '@require'.");
	}
	if (sa_expr_is_simple(expr)) sa_narrow(c, expr, true);
	if (value == SA_ZERO) c->state.dead = true;
	if (value == SA_UNKNOWN && (!is_ensure || !sa_expr_is_simple(expr)
		|| (sa_only_params(c, expr, &has_param) && has_param))) c->state.maybe_checked = true;
	if (was_dead || c->in_proble_pass || !c->state.dead || (!is_ensure && expr_is_const(expr))) return;
	sa_error_at(c, loc, is_ensure ? exprptr(stmt->assert_stmt.message)->const_expr.bytes.ptr : "This assertion is always false.");
}

static void sa_analyse_if(SAContext *c, Ast *stmt)
{
	if (stmt->if_stmt.flow.label)
	{
		c->bail = true;
		return;
	}
	Expr *cond = exprptr(stmt->if_stmt.cond);
	SAValue value = sa_analyse_expr(c, cond);
	bool is_simple = sa_expr_is_simple(cond);
	SAState stored = c->state;
	bool guarded = c->guarded;
	if (value == SA_UNKNOWN) c->guarded = true;
	if (is_simple) sa_narrow(c, cond, true);
	if (value == SA_ZERO) c->state.dead = true;
	sa_analyse_stmt(c, astptrzero(stmt->if_stmt.then_body));
	SAState then_state = c->state;
	c->state = stored;
	if (is_simple) sa_narrow(c, cond, false);
	if (value == SA_POSITIVE) c->state.dead = true;
	sa_analyse_stmt(c, astptrzero(stmt->if_stmt.else_body));
	c->guarded = guarded;
	bool one_arm_exits = then_state.dead != c->state.dead;
	c->state = sa_state_join(then_state, c->state);
	if (value == SA_UNKNOWN && one_arm_exits) c->state.maybe_checked = true;
}

static SAState sa_analyse_loop_pass(SAContext *c, Ast *stmt, SAState head, SAState *exit)
{
	Expr *cond = exprptrzero(stmt->for_stmt.cond);
	bool skip_first = stmt->for_stmt.flow.skip_first;
	bool guarded = c->guarded;
	c->state = head;
	c->loop->breaks = (SAState) { .dead = true };
	c->loop->continues = (SAState) { .dead = true };
	*exit = (SAState) { .dead = true };
	if (!skip_first) sa_analyse_loop_cond(c, cond, exit);
	sa_analyse_stmt(c, astptrzero(stmt->for_stmt.body));
	c->state = sa_state_join(c->state, c->loop->continues);
	if (stmt->for_stmt.incr) sa_analyse_expr(c, exprptr(stmt->for_stmt.incr));
	if (skip_first) sa_analyse_loop_cond(c, cond, exit);
	c->guarded = guarded;
	*exit = sa_state_join(*exit, c->loop->breaks);
	return c->state;
}

static void sa_analyse_loop_cond(SAContext *c, Expr *cond, SAState *exit)
{
	if (!cond) return;
	SAValue value = sa_analyse_expr(c, cond);
	bool is_simple = sa_expr_is_simple(cond);
	SAState taken = c->state;
	if (is_simple) sa_narrow(c, cond, false);
	if (value == SA_POSITIVE) c->state.dead = true;
	*exit = sa_state_join(*exit, c->state);
	c->state = taken;
	if (is_simple) sa_narrow(c, cond, true);
	if (value == SA_ZERO) c->state.dead = true;
	if (value == SA_UNKNOWN) c->guarded = true;
	c->loop->cond_unknown = value == SA_UNKNOWN;
}


static void sa_analyse_for(SAContext *c, Ast *stmt)
{
	if (stmt->for_stmt.init) sa_analyse_expr(c, exprptr(stmt->for_stmt.init));
	SALoop loop = { .stmt = stmt, .outer = c->loop };
	c->loop = &loop;
	bool in_probe_pass = c->in_proble_pass;
	SAState entry = c->state;
	SAState head = entry;
	SAState exit;
	// Don't report in loops
	c->in_proble_pass = true;
	for (int i = 0; i < MAX_LOOP_PASSES; i++)
	{
		if (++c->loop_passes > MAX_FUNCTION_LOOP_PASSES)
		{
			c->bail = true;
			break;
		}
		SAState next = sa_state_join(entry, sa_analyse_loop_pass(c, stmt, head, &exit));
		next.maybe_checked = entry.maybe_checked;
		next.excused = entry.excused;
		// Fail or fixed point
		if (c->bail || sa_state_equal(next, head)) break;
		head = next;
		// Fail since we reached the last
		if (i == MAX_LOOP_PASSES - 1) c->bail = true;
	}
	c->in_proble_pass = in_probe_pass;
	SAState back = sa_analyse_loop_pass(c, stmt, head, &exit);
	c->loop = loop.outer;
	c->state = exit;
	if (back.maybe_checked || (loop.cond_unknown && back.dead && loop.breaks.dead && !exit.dead)) c->state.maybe_checked = true;
}

static void sa_analyse_switch(SAContext *c, Ast *stmt)
{
	Expr *cond = exprptrzero(stmt->switch_stmt.cond);
	SAValue value = cond ? sa_analyse_expr(c, cond) : SA_POSITIVE;
	SALoop loop = { .stmt = stmt, .breaks.dead = true, .outer = c->loop };
	c->loop = &loop;
	bool guarded = c->guarded;
	c->guarded = true;
	SAState unmatched = c->state;
	SAState matched = { .dead = true };
	SAState exit = { .dead = true };
	bool has_default = false;
	bool case_exits = false;
	int last = vec_size(stmt->switch_stmt.cases) - 1;
	FOREACH_IDX(i, Ast *, case_stmt, stmt->switch_stmt.cases)
	{
		c->state = unmatched;
		if (case_stmt->ast_kind == AST_DEFAULT_STMT)
		{
			has_default = true;
			for (int j = i + 1; j <= last; j++)
			{
				if (sa_analyse_case(c, stmt->switch_stmt.cases[j], cond, value) == SA_POSITIVE) c->state.dead = true;
			}
		}
		else
		{
			SAValue match = sa_analyse_case(c, case_stmt, cond, value);
			unmatched = c->state;
			if (match == SA_ZERO) c->state.dead = true;
			if (match == SA_POSITIVE) unmatched.dead = true;
		}
		matched = sa_state_join(matched, c->state);
		if (!case_stmt->case_stmt.body && i < last) continue;
		c->state = matched;
		loop.breaks = (SAState) { .dead = true };
		loop.continues = (SAState) { .dead = true };
		loop.case_index = i;
		sa_analyse_stmt(c, case_stmt->case_stmt.body);
		c->state = sa_state_join(c->state, loop.breaks);
		if (c->state.dead && loop.continues.dead && !matched.dead) case_exits = true;
		exit = sa_state_join(exit, c->state);
		matched = loop.continues;
	}
	c->loop = loop.outer;
	c->guarded = guarded;
	c->state = has_default ? exit : sa_state_join(exit, unmatched);
	if (case_exits) c->state.maybe_checked = true;
}


static SAValue sa_analyse_case(SAContext *c, Ast *stmt, Expr *cond, SAValue value)
{
	Expr *expr = exprptr(stmt->case_stmt.expr);
	if (!cond) return sa_analyse_expr(c, expr);
	Expr *to_expr = exprptrzero(stmt->case_stmt.to_expr);
	if (!to_expr) return sa_compare_case(c, BINARYOP_EQ, cond, value, expr);
	SAValue above = sa_compare_case(c, BINARYOP_GE, cond, value, expr);
	SAValue below = sa_compare_case(c, BINARYOP_LE, cond, value, to_expr);
	if (above == SA_ZERO || below == SA_ZERO) return SA_ZERO;
	return above == SA_POSITIVE && below == SA_POSITIVE ? SA_POSITIVE : SA_UNKNOWN;
}

static SAValue sa_compare_case(SAContext *c, BinaryOp op, Expr *cond, SAValue value, Expr *expr)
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

static SALoop *sa_find_loop(SAContext *c, AstId stmt)
{
	SALoop *loop = c->loop;
	while (loop && astid(loop->stmt) != stmt) loop = loop->outer;
	return loop;
}

static void sa_analyse_nextcase(SAContext *c, Ast *stmt)
{
	SALoop *loop = sa_find_loop(c, stmt->nextcase_stmt.switch_stmt);
	if (!loop || stmt->nextcase_stmt.is_expr)
	{
		c->bail = true;
		return;
	}
	Ast **cases = loop->stmt->switch_stmt.cases;
	int target = stmt->nextcase_stmt.case_number;
	int next = loop->case_index + 1;
	while (next < target && !cases[next]->case_stmt.body) next++;
	if (next != target)
	{
		c->bail = true;
		return;
	}
	sa_analyse_stmt_chain(c, stmt->nextcase_stmt.defer_id);
	loop->continues = sa_state_join(loop->continues, c->state);
	c->state.dead = true;
}

static void sa_analyse_break_continue(SAContext *c, Ast *stmt)
{
	SALoop *loop = sa_find_loop(c, stmt->contbreak_stmt.ast);
	if (!loop)
	{
		c->bail = true;
		return;
	}
	sa_analyse_stmt_chain(c, stmt->contbreak_stmt.defers);
	if (stmt->ast_kind == AST_BREAK_STMT)
	{
		loop->breaks = sa_state_join(loop->breaks, c->state);
	}
	else
	{
		loop->continues = sa_state_join(loop->continues, c->state);
	}
	c->state.dead = true;
}

static void sa_assign_slot(SAContext *c, Expr *lhs, SAValue value, bool maybe_null, bool local, bool invalid)
{
	if (lhs->expr_kind != EXPR_IDENTIFIER)
	{
		if (!sa_is_stack_object(lhs)) c->state.escaped = 0;
		return;
	}
	Decl *decl = decl_raw(lhs->ident_expr);
	if (decl->decl_kind == DECL_VAR && (decl->var.kind == VARDECL_GLOBAL || decl->var.is_static || decl->var.is_threadlocal))
	{
		DeclId id = declid(decl);
		int index = 0;
		while (index < c->global_count && c->globals[index] != id) index++;
		if (index == c->global_count)
		{
			if (!local || index == MAX_ESCAPES) return;
			c->globals[c->global_count++] = id;
		}
		c->state.escaped &= ~(1ULL << index);
		if (!local) return;
		c->state.escaped |= 1ULL << index;
		c->state.escape_stores[index] = lhs->loc;
		return;
	}
	SASlotId slot = sa_allocate_slot(c, decl);
	if (slot < 0 || BIT_SET(c->untracked, slot)) return;
	c->writes[slot]++;
	sa_set_slot_nullability(c, slot, value);
	if (maybe_null) c->state.maybe_null |= 1ULL << slot;
	if (local) c->state.local |= 1ULL << slot;
	if (invalid) c->state.invalid |= 1ULL << slot;
}

static void sa_set_slot_nullability(SAContext *c, SASlotId slot, SAValue nullability)
{
	ASSERT(slot >= 0 && slot < MAX_SLOTS);
	FlagSlot bit = 1ULL << slot;
	c->state.maybe_null &= ~bit;
	c->state.local &= ~bit;
	c->state.invalid &= ~bit;
	c->state.is_null &= ~bit;
	c->state.not_null &= ~bit;
	c->state.not_negative &= ~bit;
	c->state.not_positive &= ~bit;
	if (nullability == SA_ZERO) c->state.is_null |= bit;
	if (!(nullability & SA_ZERO)) c->state.not_null |= bit;
	if (!(nullability & SA_NEGATIVE)) c->state.not_negative |= bit;
	if (!(nullability & SA_POSITIVE)) c->state.not_positive |= bit;
}

static bool sa_maybe_null(SAContext *c, Expr *expr)
{
	expr = sa_flatten_expr(expr);
	if (expr->expr_kind != EXPR_IDENTIFIER) return false;
	SASlotId slot = sa_find_tracked_slot(c, expr->ident_expr);
	return slot >= 0 && BIT_SET(c->state.maybe_null, slot) && !BIT_SET(c->state.is_null, slot);
}

INLINE bool sa_report_maybe_null(SAContext *c, Expr *expr)
{
	return !c->bail && !c->state.dead && !c->in_proble_pass && !c->guarded && !sa_is_maybe_checked(c) && sa_maybe_null(c, expr);
}

static SASlotId sa_find_slot(SAContext *c, Decl *decl)
{
	DeclId id = declid(decl);
	for (int i = 0; i < c->slot_count; i++)
	{
		if (c->slots[i] == id) return i;
	}
	return -1;
}

static SASlotId sa_find_tracked_slot(SAContext *c, Decl *decl)
{
	SASlotId slot = sa_find_slot(c, decl);
	if (slot < 0 || BIT_SET(c->untracked, slot)) return -1;
	return slot;
}

static SASlotId sa_allocate_slot(SAContext *c, Decl *decl)
{
	ASSERT(decl);
	if (!decl || decl->decl_kind != DECL_VAR) return -1;
	if ((decl->var.kind != VARDECL_LOCAL && decl->var.kind != VARDECL_PARAM) || decl->var.is_static || decl->var.is_threadlocal) return -1;
	Type *type = decl->type;
	if (!type || type_is_optional(type)) return -1;
	TypeKind kind = type_flatten(type)->type_kind;
	if (kind != TYPE_POINTER && kind != TYPE_BOOL && kind != TYPE_SLICE && !type_kind_is_any_integer(kind)) return -1;
	DeclId id = declid(decl);
	for (int i = 0; i < c->slot_count; i++)
	{
		if (c->slots[i] == id) return i;
	}
	if (c->slot_count == MAX_SLOTS) return -1;
	c->slots[c->slot_count] = id;
	c->writes[c->slot_count] = 0;
	return c->slot_count++;
}

static bool sa_state_equal(SAState a, SAState b)
{
	return a.is_null == b.is_null && a.not_null == b.not_null
		&& a.not_negative == b.not_negative && a.not_positive == b.not_positive
		&& a.maybe_null == b.maybe_null
		&& a.invalid ==  b.invalid
		&& a.local == b.local && a.escaped == b.escaped
		&& a.excused == b.excused
		&& a.maybe_checked == b.maybe_checked && a.dead == b.dead;
}
static SAState sa_state_join(SAState a, SAState b)
{
	if (a.dead) return b;
	if (b.dead) return a;
	a.is_null &= b.is_null;
	a.not_null &= b.not_null;
	a.not_negative &= b.not_negative;
	a.not_positive &= b.not_positive;
	a.maybe_null |= b.maybe_null;
	a.local &= b.local;
	a.invalid &= b.invalid;
	a.escaped &= b.escaped;
	a.maybe_checked |= b.maybe_checked;
	a.excused |= b.excused;
	return a;
}

static SAValue sa_analyse_expr(SAContext *c, Expr *expr)
{
	if (!expr) return SA_UNKNOWN;
RETRY:;
	if (IS_OPTIONAL(expr) && !c->excused)
	{
		SAState excused_state;
		SAValue value = sa_analyse_optional(c, expr, &excused_state);
		sa_join_excused(c, &excused_state);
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
			SAState *old_state = c->excused;
			c->excused = NULL;
			sa_analyse_expr(c, expr->inner_expr);
			c->excused = old_state;
			return SA_UNKNOWN;
		}
		case EXPR_TWO:
			sa_analyse_expr(c, expr->two_expr.first);
			expr = expr->two_expr.last;
			goto RETRY;
		case EXPR_INT_TO_BOOL:
		{
			SAValue inner = sa_analyse_expr(c, expr->int_to_bool_expr.inner);
			SAValue value = inner == SA_ZERO ? SA_ZERO : (inner & SA_ZERO ? SA_UNKNOWN : SA_POSITIVE);
			return expr->int_to_bool_expr.negate ? sa_negate(value) : value;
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
			return sa_ext_keeps_sign(expr, value) ? value : SA_UNKNOWN;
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
			c->state.escaped = 0;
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
			sa_set_excused(c, c->excused);
			c->state.dead = true;
			return SA_UNKNOWN;
		case EXPR_RETVAL:
			if (IS_OPTIONAL(expr)) sa_set_excused(c, c->excused);
			return SA_UNKNOWN;
		case EXPR_LAST_FAULT:
			return SA_UNKNOWN;
		case EXPR_FORCE_UNWRAP:
		{
			SAState excused_state;
			SAValue value = sa_analyse_optional(c, expr->inner_expr, &excused_state);
			sa_exit_excused(c, &excused_state);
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
				SASlotId slot = sa_allocate_slot(c, decl);
				if (slot >= 0) sa_set_slot_nullability(c, slot, SA_UNKNOWN);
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
			c->bail = true;
			return SA_UNKNOWN;
	}
	UNREACHABLE
}

static bool sa_is_maybe_checked(SAContext *c)
{
	return c->state.maybe_checked || c->state.excused;
}

static void sa_set_excused(SAContext *c, SAState *excused_state)
{
	if (c->state.dead) return;
	ASSERT(excused_state);
	SAState failed = c->state;
	failed.excused = excused_state->excused;
	*excused_state = sa_state_join(*excused_state, failed);
	excused_state->excused = failed.excused;
	c->state.excused = true;
}

static void sa_join_excused(SAContext *c, SAState *excused_state)
{
	bool excused = excused_state->excused;
	c->state = sa_state_join(c->state, *excused_state);
	c->state.excused = excused;
}

static void sa_exit_excused(SAContext *c, SAState *excused_state)
{
	if (!excused_state->dead) c->state.maybe_checked = true;
	c->state.excused = excused_state->excused;
}

static SAValue sa_analyse_optional(SAContext *c, Expr *expr, SAState *excused_state)
{
	SAState *outer = c->excused;
	*excused_state = (SAState) { .dead = true, .excused = c->state.excused };
	c->excused = excused_state;
	SAValue value = sa_analyse_expr(c, expr);
	c->excused = outer;
	return value;
}

static SAValue sa_analyse_rethrow_expr(SAContext *c, Expr *expr)
{
	SAState excused_state;
	SAValue value = sa_analyse_optional(c, expr->rethrow_expr.inner, &excused_state);
	sa_exit_excused(c, &excused_state);
	SAState success = c->state;
	c->state = excused_state;
	sa_analyse_stmt_chain(c, expr->rethrow_expr.cleanup);
	if (expr->rethrow_expr.in_block)
	{
		SABlock *block = sa_find_block(c, expr->rethrow_expr.in_block);
		if (block)
		{
			sa_set_excused(c, block->excused);
		}
		else
		{
			c->bail = true;
		}
	}
	else
	{
		sa_check_escapes(c);
	}
	c->state = success;
	return value;
}

static SAValue sa_analyse_else_expr(SAContext *c, Expr *expr)
{
	SAState excused_state;
	SAValue value = sa_analyse_optional(c, exprptr(expr->binary_expr.left), &excused_state);
	SAState success = c->state;
	bool old_guarded = c->guarded;
	if (!success.dead) c->guarded = true;
	c->state = excused_state;
	SAValue else_value = sa_analyse_expr(c, exprptr(expr->binary_expr.right));
	c->guarded = old_guarded;
	SAValue result = (success.dead ? 0 : value) | (c->state.dead ? 0 : else_value);
	SAState other = c->state;
	c->state = success;
	if (other.dead)
	{
		sa_exit_excused(c, &excused_state);
	}
	else
	{
		other.excused |= excused_state.excused;
		sa_join_excused(c, &other);
	}
	return sa_joined_value(expr, result);
}

static SAValue sa_analyse_catch_expr(SAContext *c, Expr *expr)
{
	SAState excused_state = { .dead = true, .excused = c->state.excused };
	SAState *outer = c->excused;
	c->excused = &excused_state;
	sa_analyse_expr_list(c, expr->catch_expr.exprs);
	c->excused = outer;
	SAValue value = c->state.dead ? SA_POSITIVE : SA_UNKNOWN;
	sa_join_excused(c, &excused_state);
	return value;
}

static SAValue sa_analyse_try_expr(SAContext *c, Expr *expr)
{
	if (!expr->try_expr.optional) return SA_UNKNOWN;
	SAState excused_state;
	SAValue value = sa_analyse_optional(c, expr->try_expr.optional, &excused_state);
	SASlotId slot = expr->try_expr.assign_existing ? -1 : sa_allocate_slot(c, expr->try_expr.decl);
	if (slot >= 0) sa_set_slot_nullability(c, slot, value);
	SAValue result = c->state.dead ? SA_ZERO : SA_UNKNOWN;
	sa_join_excused(c, &excused_state);
	return result;
}

static SAValue sa_analyse_try_chain_expr(SAContext *c, Expr *expr)
{
	SAState failed = { .dead = true };
	bool guarded = c->guarded;
	FOREACH(Expr *, link, expr->try_unwrap_chain_expr)
	{
		SAValue value = sa_analyse_expr(c, link);
		bool is_simple = sa_expr_is_simple(link);
		SAState state = c->state;
		if (is_simple) sa_narrow(c, link, false);
		if (value == SA_POSITIVE) c->state.dead = true;
		failed = sa_state_join(failed, c->state);
		c->state = state;
		if (is_simple) sa_narrow(c, link, true);
		if (value == SA_ZERO) c->state.dead = true;
		if (value == SA_UNKNOWN) c->guarded = true;
	}
	c->guarded = guarded;
	SAValue result = c->state.dead ? SA_ZERO : (failed.dead ? SA_POSITIVE : SA_UNKNOWN);
	c->state = sa_state_join(c->state, failed);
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
			bool invalid = sa_is_invalid_pointer(c, right);
			if (IS_OPTIONAL(right)) sa_assign_slot(c, left, SA_UNKNOWN, false, false, false);
			SAValue value = sa_analyse_expr(c, right);
			bool maybe_null = sa_maybe_null(c, right);
			bool local = sa_is_stack_address(c, right);
			sa_analyse_expr(c, left);
			sa_assign_slot(c, left, value, maybe_null, local, invalid);
			return value;
		}
		case BINARYOP_AND:
		case BINARYOP_OR:
		{
			SAValue lhs = sa_analyse_expr(c, left);
			SAState after_left = c->state;
			bool simple = sa_expr_is_simple(left);
			bool right_runs_when = op == BINARYOP_AND;
			SAValue decides = BOOLTOVAL(!right_runs_when);
			if (simple) sa_narrow(c, left, right_runs_when);
			if (lhs == decides) c->state.dead = true;
			bool guarded = c->guarded;
			if (lhs == SA_UNKNOWN) c->guarded = true;
			SAValue rhs = sa_analyse_expr(c, right);
			c->guarded = guarded;
			SAState taken = c->state;
			c->state = after_left;
			if (simple) sa_narrow(c, left, !right_runs_when);
			if (lhs == sa_negate(decides)) c->state.dead = true;
			bool one_path_exits = taken.dead != c->state.dead;
			c->state = sa_state_join(taken, c->state);
			if (lhs == SA_UNKNOWN && one_path_exits) c->state.maybe_checked = true;
			if (lhs == decides || rhs == decides) return decides;
			if (lhs == SA_UNKNOWN || rhs == SA_UNKNOWN) return SA_UNKNOWN;
			return BOOLTOVAL(right_runs_when);
		}
		case BINARYOP_ELSE:
			return sa_analyse_else_expr(c, expr);
		default:
		{
			SAValue lhs = sa_analyse_expr(c, left);
			SAValue rhs = sa_analyse_expr(c, right);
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
				value = sa_arithmetic_signs(op > BINARYOP_ASSIGN ? binaryop_assign_base_op(op) : op, lhs, rhs);
			}
			else if ((op == BINARYOP_EQ || op == BINARYOP_NE) && (lhs == SA_ZERO || rhs == SA_ZERO)
				&& lhs != SA_UNKNOWN && rhs != SA_UNKNOWN)
			{
				value = BOOLTOVAL((lhs == rhs) == (op == BINARYOP_EQ));
			}
			if (op > BINARYOP_ASSIGN) sa_assign_slot(c, left, value, false, false, false);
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
		if (sa_is_expect(expr)) return sa_analyse_expr(c, expr->call_expr.arguments[0]);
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
	bool maybe_null[MAX_PARAMS];
	int writes[MAX_PARAMS];
	bool varargs_done = !expr->call_expr.varargs;
	FOREACH_IDX(i, Expr *, arg, expr->call_expr.arguments)
	{
		if (!arg && !varargs_done)
		{
			sa_analyse_varargs(c, expr);
			varargs_done = true;
		}
		SAValue v = sa_analyse_expr(c, arg);
		if (arg && arg->expr_kind == EXPR_DECL) arg = arg->decl_expr->var.init_expr;
		if (i >= MAX_PARAMS) continue;
		values[i] = v;
		writes[i] = arg ? sa_write_count(c, arg) : 0;
		maybe_null[i] = arg && sa_report_maybe_null(c, arg);
		if (i < param_count && params[i] && params[i]->var.not_null && v != SA_ZERO) sa_narrow_nullable(c, arg, SA_POSITIVE);
	}
	if (!varargs_done) sa_analyse_varargs(c, expr);
	if (c->bail) return SA_UNKNOWN;
	bool null_ref = false;
	FOREACH_IDX(j, Expr *, arg, expr->call_expr.arguments)
	{
		if (j >= param_count || j >= MAX_PARAMS || !params[j] || !params[j]->var.not_null) continue;
		if (c->state.dead || c->in_proble_pass) continue;
		if (arg->expr_kind == EXPR_DECL) arg = arg->decl_expr->var.init_expr;
		if (values[j] == SA_ZERO)
		{
			null_ref = true;
			bool shown = sa_error_at(c, arg->loc, params[j]->var.self_addr
				? "This method may not be called on a value known to be null."
				: "This value is null, but the parameter must be non-null.");
			if (shown) sema_note_prev_at(params[j]->loc, "The definition is here.");
			continue;
		}
		if (!maybe_null[j] || sa_is_maybe_checked(c)) continue;
		null_ref = true;
		bool shown = sa_error_at(c, arg->loc, params[j]->var.self_addr
			? "This method may be called on a null value, check it first or mark the parameter non-null with '&'."
			: "This value may be null, but the parameter must be non-null; check it first or mark it non-null with '&'.");
		if (shown) sema_note_prev_at(params[j]->loc, "The definition is here.");
	}
	if (!null_ref) sa_analyse_call_contracts(c, expr, writes);
	c->state.escaped = 0;
	if (expr->call_expr.is_optional_return) sa_set_excused(c, c->excused);
	if (no_return) c->state.dead = true;
	return SA_UNKNOWN;
}

static int sa_write_count(SAContext *c, Expr *expr)
{
	expr = sa_flatten_expr(expr);
	SASlotId slot = expr->expr_kind == EXPR_IDENTIFIER ? sa_find_tracked_slot(c, expr->ident_expr) : -1;
	return slot < 0 ? 0 : c->writes[slot];
}

static void sa_analyse_call_contracts(SAContext *c, Expr *expr, int *writes)
{
	if (!expr->call_expr.function_contracts) return;
	SABlock block = { .loc = expr->loc, .outer = c->block };
	c->block = &block;
	sa_analyse_stmt_chain(c, expr->call_expr.function_contracts);
	c->block = block.outer;
	FOREACH_IDX(i, Expr *, arg, expr->call_expr.arguments)
	{
		if (!arg || arg->expr_kind != EXPR_DECL) continue;
		Decl *decl = arg->decl_expr;
		if (sa_write_count(c, decl->var.init_expr) != writes[i]) continue;
		SASlotId slot = sa_find_tracked_slot(c, decl);
		if (slot < 0) continue;
		SAValue value = (BIT_SET(c->state.not_negative, slot) ? 0 : SA_NEGATIVE)
			| (BIT_SET(c->state.not_null, slot) ? 0 : SA_ZERO)
			| (BIT_SET(c->state.not_positive, slot) ? 0 : SA_POSITIVE);
		if (value != SA_UNKNOWN) sa_narrow_nullable(c, decl->var.init_expr, value);
	}
}

static SAValue sa_analyse_ident_expr(SAContext *c, Expr *expr)
{
	if (IS_OPTIONAL(expr)) sa_set_excused(c, c->excused);
	SASlotId slot = sa_find_tracked_slot(c, expr->ident_expr);
	Type *flat = type_flatten(expr->type);
	if (type_is_integer(flat))
	{
		SAValue value = type_is_integer_unsigned(flat) ? SA_ZERO | SA_POSITIVE : SA_UNKNOWN;
		if (slot < 0) return value;
		if (BIT_SET(c->state.not_negative, slot)) value &= ~SA_NEGATIVE;
		if (BIT_SET(c->state.not_null, slot)) value &= ~SA_ZERO;
		if (BIT_SET(c->state.not_positive, slot)) value &= ~SA_POSITIVE;
		return value;
	}
	if (slot < 0) return SA_UNKNOWN;
	if (BIT_SET(c->state.is_null, slot)) return SA_ZERO;
	if (BIT_SET(c->state.not_null, slot)) return SA_POSITIVE;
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
			return sa_negate(sa_analyse_expr(c, inner));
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
			sa_assign_slot(c, inner, value, false, false, false);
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
				SASlotId slot = sa_allocate_slot(c, inner->ident_expr);
				if (slot >= 0) c->untracked |= 1ULL << slot;
				return sa_decl_address(inner->ident_expr);
			}
			FALLTHROUGH;
		case UNARYOP_TADDR:
			sa_analyse_expr(c, inner);
			return SA_POSITIVE;
		case UNARYOP_DEREF:
		{
			bool invalid = sa_is_invalid_pointer(c, inner);
			if ((sa_analyse_expr(c, inner) == SA_ZERO || invalid) && !c->bail && !c->state.dead)
			{
				if (!c->in_proble_pass) sa_error_at(c, expr->loc, "This would dereference a null pointer.");
				return SA_UNKNOWN;
			}
			if (sa_report_maybe_null(c, inner))
			{
				sa_error_at(c, expr->loc, "This may dereference a null pointer, check it first or mark the parameter non-null with '&'.");
			}
			sa_narrow_nullable(c, inner, SA_POSITIVE);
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
		bool invalid = sa_is_invalid_pointer(c, pointer);
		if ((sa_analyse_expr(c, pointer) == SA_ZERO || invalid) && !c->bail && !c->state.dead)
		{
			if (!c->in_proble_pass) sa_error_at(c, expr->loc, "This access would dereference a null pointer.");
			return SA_UNKNOWN;
		}
		if (sa_report_maybe_null(c, pointer))
		{
			sa_error_at(c, expr->loc, "This access may dereference a null pointer, check it first or mark the parameter non-null with '&'.");
		}
		sa_narrow_nullable(c, pointer, SA_POSITIVE);
		return SA_UNKNOWN;
	}
	sa_analyse_expr(c, parent);
	return SA_UNKNOWN;
}

static SAValue sa_analyse_subscript_expr(SAContext *c, Expr *expr)
{
	if (expr->expr_kind == EXPR_SUBSCRIPT_ADDR) return sa_analyse_address_base(c, expr);
	Expr *base = exprptr(expr->subscript_expr.expr);
	bool invalid = sa_is_invalid_pointer(c, base);
	SAValue value = sa_analyse_expr(c, base);
	if (!c->bail && type_flatten(base->type)->type_kind == TYPE_POINTER)
	{
		if ((value == SA_ZERO || invalid) && !c->state.dead)
		{
			if (!c->in_proble_pass) sa_error_at(c, expr->loc, "This would dereference a null pointer.");
		}
		else
		{
			if (sa_report_maybe_null(c, base))
			{
				sa_error_at(c, expr->loc, "This may dereference a null pointer, check it first or mark the parameter non-null with '&'.");
			}
			sa_narrow_nullable(c, base, SA_POSITIVE);
		}
	}
	sa_analyse_index(c, expr);
	return SA_UNKNOWN;
}

static SAValue sa_analyse_slice_expr(SAContext *c, Expr *expr)
{
	Expr *base = exprptr(expr->slice_expr.expr);
	bool invalid = sa_is_invalid_pointer(c, base);
	SAValue base_value = sa_analyse_expr(c, base);
	Range *range = &expr->slice_expr.range;
	Expr *start_expr = range->range_type == RANGE_CONST_RANGE ? NULL : exprptr(range->start);
	SAValue start = start_expr ? sa_analyse_expr(c, start_expr) : SA_UNKNOWN;
	Expr *end_expr = range->range_type == RANGE_DYNAMIC ? exprptrzero(range->end) : NULL;
	SAValue end = end_expr ? sa_analyse_expr(c, end_expr) : SA_UNKNOWN;
	if (c->bail || c->state.dead || c->in_proble_pass) return SA_UNKNOWN;
	bool is_pointer = type_flatten(base->type)->type_kind == TYPE_POINTER;
	if (is_pointer && (base_value == SA_ZERO || invalid))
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
	bool invalid = sa_is_invalid_pointer(c, ptr);
	SAValue value = sa_analyse_expr(c, ptr);
	if ((value == SA_ZERO || invalid) && !c->bail && !c->state.dead && !c->in_proble_pass)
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
	if (!(value & SA_NEGATIVE) || c->bail || c->state.dead || c->in_proble_pass) return;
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
	if (c->guarded || sa_is_maybe_checked(c) || !sa_only_params(c, index, &has_param) || !has_param) return;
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
			return expr->expr_kind == EXPR_IDENTIFIER ? sa_decl_address(expr->ident_expr) : SA_POSITIVE;
	}
}

INLINE SAValue sa_decl_address(Decl *decl)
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
			if (!sa_ext_keeps_sign(expr, inner->expr_kind == EXPR_SLICE_LEN ? SA_ZERO | SA_POSITIVE : SA_UNKNOWN)) return expr;
			expr = inner;
			goto RETRY;
		}
		default:
			return expr;
	}
}


static bool sa_ext_keeps_sign(Expr *expr, SAValue value)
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

static bool sa_is_expect(Expr *expr)
{
	if (!expr->call_expr.is_builtin) return false;
	BuiltinFunction builtin = exprptr(expr->call_expr.function)->builtin_expr.builtin;
	if (builtin != BUILTIN_EXPECT && builtin != BUILTIN_EXPECT_WITH_PROBABILITY) return false;
	return expr_is_const(expr->call_expr.arguments[1]);
}

static Expr *sa_forwarded_expr(Expr *expr)
{
	if (expr->expr_kind == EXPR_CALL) return sa_is_expect(expr) ? expr->call_expr.arguments[0] : NULL;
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

static bool sa_expr_is_simple_recursive(Expr *expr, int *budget)
{
	if (--*budget < 0) return false;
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
			expr = sa_forwarded_expr(expr);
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
					return sa_expr_is_simple_recursive(exprptr(expr->binary_expr.left), budget)
						&& sa_expr_is_simple_recursive(exprptr(expr->binary_expr.right), budget);
				default:
					return false;
			}
		default:
			return false;
	}
}

INLINE SAValue sa_negate(SAValue value)
{
	switch (value)
	{
		case SA_ZERO: return SA_POSITIVE;
		case SA_POSITIVE: return SA_ZERO;
		default: return SA_UNKNOWN;
	}
	UNREACHABLE
}


INLINE bool sa_expr_is_simple(Expr *expr)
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
	int budget = 16;
	return sa_expr_is_simple_recursive(expr, &budget);
}

static void sa_narrow(SAContext *c, Expr *expr, bool truth)
{
	if (c->state.dead) return;
RETRY:;
	switch (expr->expr_kind)
	{
		case EXPR_CONST:
			if (expr->const_expr.const_kind == CONST_BOOL && expr->const_expr.b != truth) c->state.dead = true;
			return;
		case EXPR_IDENTIFIER:
			if (type_flatten(expr->type)->type_kind != TYPE_BOOL) return;
			sa_narrow_nullable(c, expr, BOOLTOVAL(truth));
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
			expr = sa_forwarded_expr(expr);
			if (!expr) return;
			goto RETRY;
		case EXPR_INT_TO_BOOL:
		{
			Expr *inner = expr->int_to_bool_expr.inner;
			bool non_null = truth != expr->int_to_bool_expr.negate;
			sa_narrow_nullable(c, inner, non_null ? SA_NEGATIVE | SA_POSITIVE : SA_ZERO);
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
					sa_narrow(c, left, true);
					sa_narrow(c, right, true);
					return;
				case BINARYOP_OR:
					if (truth) return;
					sa_narrow(c, left, false);
					sa_narrow(c, right, false);
					return;
				case BINARYOP_LT:
				case BINARYOP_LE:
				case BINARYOP_GT:
				case BINARYOP_GE:
					if (type_is_integer(type_flatten(left->type))) sa_narrow_compare(c, expr->binary_expr.operator, truth, left, right);
					return;
				case BINARYOP_EQ:
				case BINARYOP_NE:
				{
					Type *flat = type_flatten(left->type);
					if (type_is_integer(flat))
					{
						sa_narrow_compare(c, expr->binary_expr.operator, truth, left, right);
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
						sa_narrow(c, other, (known == SA_POSITIVE) == is_eq);
						return;
					}
					SAValue value = BOOLTOVAL(!is_eq);
					if (sa_expr_is_null_const(right))
					{
						sa_narrow_nullable(c, left, value);
						return;
					}
					if (sa_expr_is_null_const(left)) sa_narrow_nullable(c, right, value);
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

static void sa_narrow_nullable(SAContext *c, Expr *expr, SAValue nullability)
{
	expr = sa_flatten_expr(expr);
	if (expr->expr_kind != EXPR_IDENTIFIER) return;
	SASlotId slot = sa_find_tracked_slot(c, expr->ident_expr);
	if (slot < 0) return;
	SAValue current = sa_analyse_ident_expr(c, expr);
	SAValue narrowed = current & nullability;
	c->state.maybe_null &= ~(1ULL << slot);
	if (narrowed == current) return;
	// Path is dead if there are no valid states.
	if (!narrowed)
	{
		c->state.dead = true;
		return;
	}
	sa_set_slot_nullability(c, slot, narrowed);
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

static void sa_filter_signs(BinaryOp op, bool truth, SAValue *left, SAValue *right)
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
	sa_filter_signs(op, true, &l, &r);
	if (!l) return SA_ZERO;
	sa_filter_signs(op, false, &left, &right);
	if (!left) return SA_POSITIVE;
	return SA_UNKNOWN;
}

static void sa_narrow_compare(SAContext *c, BinaryOp op, bool truth, Expr *left, Expr *right)
{
	SAValue l = sa_analyse_expr(c, left);
	SAValue r = sa_analyse_expr(c, right);
	sa_filter_signs(op, truth, &l, &r);
	sa_narrow_nullable(c, left, l);
	sa_narrow_nullable(c, right, r);
}

static bool sa_only_params(SAContext *c, Expr *expr, bool *has_param)
{
RETRY:;
	expr = sa_flatten_expr(expr);
	switch (expr->expr_kind)
	{
		case EXPR_CONST:
			return true;
		case EXPR_IDENTIFIER:
			if (!sa_maybe_null(c, expr)) return false;
			*has_param = true;
			return true;
		case EXPR_CALL:
		case EXPR_MACRO_BLOCK:
			expr = sa_forwarded_expr(expr);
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
				case BINARYOP_AND:
				case BINARYOP_OR:
				case BINARYOP_LT:
				case BINARYOP_LE:
				case BINARYOP_GT:
				case BINARYOP_GE:
				case BINARYOP_EQ:
				case BINARYOP_NE:
					return sa_only_params(c, exprptr(expr->binary_expr.left), has_param)
						&& sa_only_params(c, exprptr(expr->binary_expr.right), has_param);
				default:
					return false;
			}
		default:
			return false;
	}
}

static SAValue sa_arithmetic_signs(BinaryOp op, SAValue left, SAValue right)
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

static bool sa_is_stack_object(Expr *expr)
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

static bool sa_is_stack_address(SAContext *c, Expr *expr)
{
	expr = sa_flatten_expr(expr);
	if (expr->expr_kind == EXPR_IDENTIFIER)
	{
		SASlotId slot = sa_find_tracked_slot(c, expr->ident_expr);
		return slot >= 0 && BIT_SET(c->state.local, slot);
	}
	if (expr->expr_kind == EXPR_SUBSCRIPT_ADDR) return sa_is_stack_object(expr);
	if (expr->expr_kind != EXPR_UNARY) return false;
	if (expr->unary_expr.operator == UNARYOP_TADDR) return true;
	return expr->unary_expr.operator == UNARYOP_ADDR && sa_is_stack_object(expr->unary_expr.expr);
}

static bool sa_is_invalid_pointer(SAContext *c, Expr *expr)
{
	expr = sa_flatten_expr(expr);
	switch (expr->expr_kind)
	{
		case EXPR_IDENTIFIER:
		{
			if (type_flatten(expr->type)->type_kind != TYPE_POINTER) return false;
			SASlotId slot = sa_find_tracked_slot(c, expr->ident_expr);
			return slot >= 0 && BIT_SET(c->state.is_null | c->state.invalid, slot);
		}
		case EXPR_POINTER_OFFSET:
			return sa_is_invalid_pointer(c, exprptr(expr->pointer_offset_expr.ptr));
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
				if (kind == TYPE_POINTER) return sa_is_invalid_pointer(c, base);
				if (kind == TYPE_SLICE) return false;
				expr = base;
				continue;
			}
			case EXPR_UNARY:
				return expr->unary_expr.operator == UNARYOP_DEREF && sa_is_invalid_pointer(c, expr->unary_expr.expr);
			default:
				return false;
		}
	}
}

static void sa_check_escapes(SAContext *c)
{
	if (c->bail || c->state.dead || c->in_proble_pass) return;
	FlagSlot escaped = c->state.escaped & ~c->reported;
	c->reported |= escaped;
	for (int i = 0; i < c->global_count; i++)
	{
		if (!BIT_SET(escaped, i)) continue;
		sa_error_at(c, c->state.escape_stores[i], "The address of a local variable is stored here and is still held when the function returns.");
	}
}

static bool sa_error_at(SAContext *c, SourceLocId loc, const char *message)
{
	FOREACH(SourceLocId, report, c->reports)
	{
		if (report == loc) return false;
	}
	vec_add(c->reports, loc);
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
	for (SABlock *block = c->block; block; block = block->outer)
	{
		if (block->loc == loc) continue;
		loc = block->loc;
		sema_note_prev_at(loc, "Inlined from here.");
	}
	return true;
}
