#include "c_codegen_internal.h"
#include "asm/aarch64.h"
#include "asm/riscv.h"
#include "asm/x86.h"

void c_emit_local_decl(GenContext *c, Decl *decl, CValue *value)
{
	if (!c->current_block_live) return;
	ASSERT(!c_is_file_global(decl));

	Type *var_type = c_decl_type(decl);
	ASSERT(var_type->type_kind != TYPE_VOID);
	c_emit_type_forward_decl(c, var_type);
	VariableId vid        = c_get_or_create_decl_var(c, decl);
	const char *fault_ref = c_decl_fault_ref(c, decl);
	// In its block only when nothing can point to it: C ends its storage there, while C3 code may use a view of a
	// macro's local after the macro (@as_char_view), as LLVM keeps every local for the whole function.
	if (!decl->var.is_addr && !c_type_is_aggregate(var_type))
	{
		c_declare_local_here(c, vid);
		c_declare_local_here(c, c_ptr_to_id(htable_get(&c->local_fault_vars, decl_raw(decl))));
	}
	if (value)
	{
		// Used as an expression the decl is its variable; an optional one is checked when the value is read.
		*value = (CValue){.var = vid, .type = var_type, .fault = fault_ref};
	}

	if (decl->var.init_expr && !decl->var.is_static)
	{
		COptionalAssign assign;
		c_optional_assign_begin(c, &assign, fault_ref, decl->var.init_expr);
		CValue init_val = {0};
		c_emit_expr(c, &init_val, decl->var.init_expr);
		if (init_val.var != 0 && init_val.type && init_val.type->type_kind != TYPE_VOID)
		{
			c_emit_assign_var(c, vid, var_type, &init_val);
		}
		c_optional_assign_end(c, &assign);
	}
	else if (!decl->var.is_static && !decl->var.no_init)
	{
		c_emit_assign_var(c, vid, var_type, NULL);
		if (fault_ref) PRINTF("%s = NULL;\n", fault_ref);
	}
}

// Return the fault `fault` from the current (optional) function.
void c_emit_fault_return(GenContext *c, const char *fault)
{
	ASSERT(c->cur_ret.optional);
	PRINTF("return (c3fault_t)%s;\n", fault);
	c->current_block_live = false;
}

const char *c_cond_expr_str(const CValue *cval, bool invert)
{
	if (cval->var == 0) return invert ? "0" : "1";
	if (type_is_pointer(cval->type) || cval->type->type_kind == TYPE_FUNC_PTR)
	{
		return str_printf("___var_%d %s NULL", cval->var, invert ? "==" : "!=");
	}
	return str_printf("%s___var_%d", invert ? "!" : "", cval->var);
}

static void c_emit_if_stmt(GenContext *c, Ast *stmt)
{
	AstIfStmt *if_stmt = &stmt->if_stmt;
	ExprId cond_id     = if_stmt->cond;
	AstId then_body_id = if_stmt->then_body;
	AstId else_body_id = if_stmt->else_body;
	Decl *label        = declptrzero(if_stmt->flow.label);
	bool has_break     = if_stmt->flow.has_break;

	int break_label = 0;
	if (label || has_break)
	{
		break_label = c_create_label(c);
	}
	if_stmt->codegen.break_block = c_id_to_ptr(break_label);

	CValue condition = {0};
	if (cond_id)
	{
		condition = c_emit_rvalue(c, exprptr(cond_id));
	}

	PRINTF("if (%s) {\n", c_cond_expr_str(&condition, false));

	bool entry_live = c->current_block_live;

	c->current_block_live = true;
	if (then_body_id)
	{
		c_emit_stmt(c, astptr(then_body_id));
	}
	bool then_live = c->current_block_live;

	bool else_live = false; // NOLINT
	if (else_body_id)
	{
		PRINT("} else {\n");
		c->current_block_live = true;
		c_emit_stmt(c, astptr(else_body_id));
		else_live = c->current_block_live;
	}
	else
	{
		else_live = entry_live;
	}
	PRINT("}\n");

	c->current_block_live = then_live || else_live || (break_label != 0 && has_break);

	if (break_label)
	{
		c_emit_label(c, break_label);
	}
}

// A loop that never exits and does nothing: no condition (or a constant true one), no body, no increment.
// Same test as llvm_emit_for_stmt's LOOP_INFINITE without a start block.
static bool c_for_is_empty_infinite(Ast *stmt)
{
	AstForStmt *for_stmt = &stmt->for_stmt;
	if (for_stmt->incr || ast_is_not_empty(astptrzero(for_stmt->body))) return false;
	if (!for_stmt->cond) return !for_stmt->flow.skip_first;
	Expr *cond = exprptr(for_stmt->cond);
	if (cond->expr_kind == EXPR_COND && vec_size(cond->cond_expr) == 1) cond = cond->cond_expr[0];
	if (!expr_is_const(cond)) return false;
	ASSERT(cond->const_expr.const_kind == CONST_BOOL);
	return cond->const_expr.b;
}

static void c_emit_for_stmt(GenContext *c, Ast *stmt)
{
	AstForStmt *for_stmt = &stmt->for_stmt;
	ExprId init_id       = for_stmt->init;
	ExprId cond_id       = for_stmt->cond;
	ExprId incr_id       = for_stmt->incr;
	AstId body_id        = for_stmt->body;
	bool skip_first      = stmt->flow.skip_first;
	// Read before codegen.continue_block / exit_block overwrite cond, incr, init and body.
	bool panic_on_loop   = safe_mode_enabled() && compiler.build.infinite_loop_detect == INFINITE_LOOP_DETECT_ON
	                       && c_for_is_empty_infinite(stmt);

	int loop_start            = c_create_label(c);
	int loop_body             = skip_first ? c_create_label(c) : 0;
	int loop_cont             = c_create_label(c);
	int loop_exit             = c_create_label(c);

	stmt->for_stmt.codegen.continue_block = c_id_to_ptr(loop_cont);
	stmt->for_stmt.codegen.exit_block     = c_id_to_ptr(loop_exit);

	if (init_id)
	{
		c_emit_ignored_expr(c, exprptr(init_id));
	}
	if (panic_on_loop)
	{
		c_emit_panic_fn(c, PANIC_FN_INFINITE_LOOP, stmt->loc, NULL, NULL);
		c->current_block_live     = false;
		return;
	}
	if (skip_first)
	{
		PRINTF("goto __C3_LABEL_%d;\n", loop_body);
		c->current_block_live = false;
	}

	c_emit_label(c, loop_start);
	if (cond_id)
	{
		CValue cond_val = c_emit_rvalue(c, exprptr(cond_id));
		if (cond_val.var != 0)
		{
			PRINTF("if (%s) goto __C3_LABEL_%d;\n", c_cond_expr_str(&cond_val, true), loop_exit);
		}
	}
	if (skip_first)
	{
		c_emit_label(c, loop_body);
	}
	if (body_id)
	{
		c_emit_stmt(c, astptr(body_id));
	}

	c_emit_label(c, loop_cont);
	if (incr_id)
	{
		c_emit_ignored_expr(c, exprptr(incr_id));
	}
	PRINTF("goto __C3_LABEL_%d;\n", loop_start);
	c->current_block_live = false;

	c_emit_label(c, loop_exit);
}

static bool is_constant_int_switch(AstSwitchStmt *sw, ExprId cond_id)
{
	if (!cond_id)
	{
		return false;
	}
	Type *cond_type = c_safe_type_lower(exprptr(cond_id)->type);
	if (cond_type->type_kind == TYPE_BOOL)
	{
		return false;
	}
	if (!type_is_integer(cond_type) && cond_type->type_kind != TYPE_ENUM)
	{
		return false;
	}
	// C has no 128-bit integer literals for case labels.
	if (type_size(cond_type) > 8) return false;
	FOREACH(Ast *, case_stmt, sw->cases)
	{
		if (case_stmt->case_stmt.to_expr)
		{
			return false;
		}
		if (!case_stmt->case_stmt.expr)
		{
			continue;
		}
		Expr *c_expr = exprptr(case_stmt->case_stmt.expr);
		if (c_expr->expr_kind != EXPR_CONST)
		{
			return false;
		}
		if (c_expr->const_expr.const_kind != CONST_INTEGER &&
		    c_expr->const_expr.const_kind != CONST_ENUM &&
		    c_expr->const_expr.const_kind != CONST_BOOL)
		{
			return false;
		}
	}
	return true;
}

static void c_emit_nextcase_stmt(GenContext *c, Ast *stmt)
{
	if (!c->current_block_live)
	{
		return;
	}

	Ast *parent = astptr(stmt->nextcase_stmt.switch_stmt);
	if (!stmt->nextcase_stmt.is_expr)
	{
		if (stmt->nextcase_stmt.defer_id)
		{
			c_emit_stmt_chain(c, stmt->nextcase_stmt.defer_id);
		}
		Ast *target_case = parent->switch_stmt.cases[stmt->nextcase_stmt.case_number];
		int target_label = c_ptr_to_id(target_case->case_stmt.backend_block);
		PRINTF("goto __C3_LABEL_%d;\n", target_label);
		c->current_block_live = false;
		return;
	}

	CValue next_val = c_emit_rvalue(c, stmt->nextcase_stmt.nextcase_value);
	c_ensure_cvalue_var(c, &next_val, stmt->nextcase_stmt.nextcase_value->type);

	int retry_var   = c_ptr_to_id(parent->switch_stmt.codegen.retry.var);
	int retry_block = c_ptr_to_id(parent->switch_stmt.codegen.retry.block);

	PRINTF("___var_%d = ___var_%d;\n", retry_var, next_val.var);
	if (stmt->nextcase_stmt.defer_id)
	{
		c_emit_stmt_chain(c, stmt->nextcase_stmt.defer_id);
	}
	PRINTF("goto __C3_LABEL_%d;\n", retry_block);
	c->current_block_live = false;
}

static int c_emit_switch_case_labels(GenContext *c, Ast **cases, int case_count, Ast *default_case, int switch_exit)
{
	int default_label = switch_exit;
	if (default_case && default_case->case_stmt.body)
	{
		default_label = c_create_label(c);
	}

	for (int i = 0; i < case_count; i++)
	{
		Ast *cs = cases[i];
		if (cs == default_case)
		{
			cs->case_stmt.backend_block = c_id_to_ptr(cs->case_stmt.body ? default_label : 0);
		}
		else
		{
			cs->case_stmt.backend_block = c_id_to_ptr(cs->case_stmt.body ? c_create_label(c) : 0);
		}
	}

	int next_label = switch_exit;
	for (int i = case_count; i > 0; i--)
	{
		Ast *cs = cases[i - 1];
		if (cs->case_stmt.backend_block)
		{
			next_label = c_ptr_to_id(cs->case_stmt.backend_block);
			continue;
		}
		cs->case_stmt.backend_block = c_id_to_ptr(next_label);
		if (cs == default_case)
		{
			default_label = next_label;
		}
	}
	return default_label;
}

static void c_emit_switch_stmt(GenContext *c, Ast *stmt)
{
	AstSwitchStmt *sw = &stmt->switch_stmt;
	ExprId cond_id    = sw->cond;
	Ast **cases       = sw->cases;
	bool is_const_int = is_constant_int_switch(sw, cond_id);

	int switch_exit                        = c_create_label(c);
	stmt->switch_stmt.codegen.exit_block = c_id_to_ptr(switch_exit);

	Ast *default_case = NULL;
	FOREACH(Ast *, cs, cases)
	{
		if (!cs->case_stmt.expr)
		{
			default_case = cs;
			break;
		}
	}
	int case_count = vec_size(cases);

	if (is_const_int)
	{
		Type *cond_type = exprptr(cond_id)->type;
		int cond_var    = c_create_variable(c);
		c_emit_var_zero_init(c, cond_var, cond_type);
		CValue cond_val = c_emit_rvalue(c, exprptr(cond_id));
		c_ensure_cvalue_var(c, &cond_val, cond_type);
		PRINTF("___var_%d = ___var_%d;\n", cond_var, cond_val.var);

		int switch_entry                      = c_create_label(c);
		stmt->switch_stmt.codegen.retry.block = c_id_to_ptr(switch_entry);
		stmt->switch_stmt.codegen.retry.var   = c_id_to_ptr(cond_var);

		c_emit_switch_case_labels(c, cases, case_count, NULL, switch_exit);

		c_emit_label(c, switch_entry);
		PRINTF("switch (___var_%d) {\n", cond_var);
		FOREACH_IDX(case_i, Ast *, case_stmt, cases)
		{
			if (!case_stmt->case_stmt.expr)
			{
				PRINT("default:\n");
			}
			else
			{
				Expr *c_expr = exprptr(case_stmt->case_stmt.expr);
				int64_t val  = 0;
				if (c_expr->expr_kind == EXPR_CONST)
				{
					if (c_expr->const_expr.const_kind == CONST_INTEGER)
					{
						val = int_to_i64(c_expr->const_expr.ixx);
					}
					else if (c_expr->const_expr.const_kind == CONST_ENUM)
					{
						val = (int64_t)c_expr->const_expr.enum_val->enum_constant.inner_ordinal;
					}
					else if (c_expr->const_expr.const_kind == CONST_BOOL)
					{
						val = c_expr->const_expr.b ? 1 : 0;
					}
				}
				PRINTF("case %" PRId64 ":\n", val);
			}
			if (case_stmt->case_stmt.body)
			{
				c_emit_label(c, c_ptr_to_id(case_stmt->case_stmt.backend_block));
				PRINT("{\n");
				c->current_block_live = true;
				c_emit_stmt(c, case_stmt->case_stmt.body);
				if (c->current_block_live)
				{
					PRINT("break;\n");
				}
				PRINT("}\n");
			}
			else if (case_i == case_count - 1)
			{
				PRINT("break;\n");
			}
		}
		PRINT("}\n");
	}
	else
	{
		int cond_var        = 0;
		bool has_cond       = (cond_id != 0);
		Type *cond_type     = NULL;
		bool is_type_switch = false;
		if (has_cond)
		{
			cond_type      = c_safe_type_lower(exprptr(cond_id)->type);
			is_type_switch = (exprptr(cond_id)->type && exprptr(cond_id)->type->canonical == type_typeid);
			cond_var       = c_create_variable(c);
			c_emit_var_zero_init(c, cond_var, cond_type);
			CValue cond_val = c_emit_rvalue(c, exprptr(cond_id));
			c_ensure_cvalue_var(c, &cond_val, cond_type);
			PRINTF("___var_%d = ___var_%d;\n", cond_var, cond_val.var);
		}

		int switch_entry                      = c_create_label(c);
		stmt->switch_stmt.codegen.retry.block = c_id_to_ptr(switch_entry);
		stmt->switch_stmt.codegen.retry.var   = c_id_to_ptr(cond_var);

		int default_label = c_emit_switch_case_labels(c, cases, case_count, default_case, switch_exit);

		c_emit_label(c, switch_entry);

		int else_depth = 0;
		FOREACH_IDX(i, Ast *, case_stmt, cases)
		{
			if (!case_stmt->case_stmt.expr)
			{
				continue;
			}
			CValue case_expr_val = c_emit_rvalue(c, exprptr(case_stmt->case_stmt.expr));

			CValue to_expr_val = {0};
			bool has_to        = (case_stmt->case_stmt.to_expr != 0);
			if (has_to)
			{
				to_expr_val = c_emit_rvalue(c, exprptr(case_stmt->case_stmt.to_expr));
			}

			if (!has_cond)
			{
				c_ensure_cvalue_var(c, &case_expr_val, type_bool);
				PRINTF("if (___var_%d) {\n", case_expr_val.var);
			}
			else if (is_type_switch)
			{
				c_ensure_cvalue_var(c, &case_expr_val, cond_type);
				PRINTF("if (__c3_type_matches((c3typeid_t)___var_%d, (c3typeid_t)___var_%d)) {\n", cond_var, case_expr_val.var);
			}
			else
			{
				// Same semantics as `==`, as llvm_emit_comp.
				CValue cond_val = { .var = cond_var, .type = cond_type };
				c_ensure_cvalue_var(c, &case_expr_val, cond_type);
				CValue match;
				if (has_to)
				{
					c_ensure_cvalue_var(c, &to_expr_val, cond_type);
					CValue ge;
					CValue le;
					c_emit_binary_op(c, &ge, BINARYOP_GE, type_bool, cond_val, case_expr_val, stmt->loc);
					c_emit_binary_op(c, &le, BINARYOP_LE, type_bool, cond_val, to_expr_val, stmt->loc);
					PRINTF("if (___var_%d && ___var_%d) {\n", ge.var, le.var);
				}
				else
				{
					c_emit_binary_op(c, &match, BINARYOP_EQ, type_bool, cond_val, case_expr_val, stmt->loc);
					PRINTF("if (___var_%d) {\n", match.var);
				}
			}

			int target_label = c_ptr_to_id(case_stmt->case_stmt.backend_block);
			PRINTF("goto __C3_LABEL_%d;\n} else {\n", target_label);
			else_depth++;
		}
		PRINTF("goto __C3_LABEL_%d;\n", default_label);
		for (int j = 0; j < else_depth; j++)
		{
			PRINT("}\n");
		}

		FOREACH_IDX(case_idx, Ast *, case_stmt, cases)
		{
			if (!case_stmt->case_stmt.body)
			{
				continue;
			}
			c_emit_label(c, c_ptr_to_id(case_stmt->case_stmt.backend_block));
			c_emit_stmt(c, case_stmt->case_stmt.body);
			if (c->current_block_live)
			{
				PRINTF("goto __C3_LABEL_%d;\n", switch_exit);
				c->current_block_live = false;
			}
		}
	}

	c_emit_label(c, switch_exit);
}

// Emits the defers `cleanup`; `fault` is what `defer (catch err)` sees, NULL to keep the current one.
void c_emit_cleanup(GenContext *c, AstId cleanup, const char *fault)
{
	if (!cleanup) return;
	const char *saved = c->defer_error_var;
	if (fault) c->defer_error_var = fault;
	PRINT("{\n");
	c_emit_stmt_chain(c, cleanup);
	PRINT("}\n");
	c->defer_error_var = saved;
}

// Leave a macro block, as llvm_emit_block_exit_return.
static void c_emit_block_exit_return(GenContext *c, Ast *stmt)
{
	ASSERT(stmt->return_stmt.block_exit_ref && *stmt->return_stmt.block_exit_ref);
	CBlockExit *exit = (CBlockExit *)*stmt->return_stmt.block_exit_ref;
	Expr *ret_expr   = stmt->return_stmt.expr;

	// Without an outer fault variable `defer (catch err)` still needs one.
	const char *error = exit->catch.fault;
	if (!error && stmt->return_stmt.cleanup_catch)
	{
		error = str_printf("___var_%d", c_create_variable(c));
		PRINTF("c3fault_t %s = NULL;\n", error);
	}

	CCatch saved    = c->catch;
	c->catch        = (CCatch){ .label = exit->catch.label, .fault = error };
	int err_cleanup = 0;
	if (stmt->return_stmt.cleanup_fail && ret_expr && IS_OPTIONAL(ret_expr))
	{
		err_cleanup    = c_create_label(c);
		c->catch.label = err_cleanup;
	}

	CValue ret_val = {0};
	if (ret_expr)
	{
		ret_val = c_emit_rvalue(c, ret_expr);
	}
	c->catch = saved;

	if (exit->return_out && ret_val.var && ret_val.type && ret_val.type->type_kind != TYPE_VOID)
	{
		c_emit_assign_var(c, exit->return_out, exit->return_type, &ret_val);
	}
	c_emit_cleanup(c, stmt->return_stmt.cleanup, NULL);
	PRINTF("goto __C3_LABEL_%d;\n", exit->return_exit);
	c->current_block_live = false;
	if (err_cleanup)
	{
		c_emit_label(c, err_cleanup);
		c_emit_cleanup(c, astid(copy_ast_defer(astptr(stmt->return_stmt.cleanup_fail))), error);
		ASSERT(exit->catch.label && "Optional evaluated without a catch target");
		PRINTF("goto __C3_LABEL_%d;\n", exit->catch.label);
		c->current_block_live = false;
	}
}

// The success return of c_emit_return.
static void c_emit_return_value(GenContext *c, bool has_ret, CValue ret_val);

static void c_emit_return(GenContext *c, Ast *stmt)
{
	if (!c->current_block_live)
	{
		return;
	}

	CCatch saved    = c->catch;
	int err_label   = 0;
	const char *err = NULL;
	if (stmt->return_stmt.expr && IS_OPTIONAL(stmt->return_stmt.expr))
	{
		err_label = c_create_label(c);
		int e     = c_create_variable(c);
		err       = str_printf("___var_%d", e);
		PRINTF("c3fault_t %s = NULL;\n", err);
		c->catch = (CCatch){ .label = err_label, .fault = err };
	}

	CValue ret_val = {0};
	bool has_ret   = false;
	if (stmt->return_stmt.expr)
	{
		ret_val = c_emit_rvalue(c, stmt->return_stmt.expr);
		has_ret   = true;
		c->retval = ret_val;
	}
	c->catch = saved;

	c_emit_cleanup(c, stmt->return_stmt.cleanup, NULL);
	c_emit_return_value(c, has_ret, ret_val);

	if (err_label)
	{
		c_emit_label(c, err_label);
		c_emit_cleanup(c, stmt->return_stmt.cleanup_fail, err);
		c_emit_fault_return(c, err);
	}
}

static void c_emit_return_value(GenContext *c, bool has_ret, CValue ret_val)
{
	CRet ret = c->cur_ret;
	if (ret.value)
	{
		// Sema converts the value to the function's value type.
		const char *tname = c_type_name(c, ret.value);
		const char *value = str_printf("(%s)%s", tname, c_type_zero_literal(ret.value));
		if (has_ret && ret_val.var)
		{
			ASSERT(strcmp(tname, c_type_name(c, c_safe_type_lower(ret_val.type))) == 0);
			value = str_printf("___var_%d", ret_val.var);
		}
		PRINTF("%s%s;\n", ret.optional ? "*___ret_out = " : "return ", ret.optional ? value : c_to_arg_str(ret.value, value));
	}
	if (ret.optional)
	{
		PRINT("return NULL;\n");
	}
	else if (!ret.value)
	{
		PRINT("return;\n");
	}
	c->current_block_live = false;
}

static bool c_asm_try_consume(const char **template, const char *token)
{
	if (!str_start_with(*template, token)) return false;
	*template += strlen(token);
	return true;
}

// Emit an LLVM asm template as a GNU C one.
static void c_emit_asm_template(GenContext *c, const char *template)
{
	PRINT("\"");
	while (*template)
	{
		size_t len = strcspn(template, "\n$%{}");
		c_emit_string_chars(c, template, (ArrayIndex)len);
		template += len;
		if (c_asm_try_consume(&template, "\n"))
		{
			// With everything in one string, clang is quadratic in the number of lines.
			PRINT("\\n\"\n\"");
		}
		else if (c_asm_try_consume(&template, "%"))
		{
			PRINT("%%");
		}
		else if (c_asm_try_consume(&template, "{"))
		{
			PRINT("\" __C3_ASM_LBRACE \"");
		}
		else if (c_asm_try_consume(&template, "}"))
		{
			PRINT("\" __C3_ASM_RBRACE \"");
		}
		else if (c_asm_try_consume(&template, "$$"))
		{
			PRINT("$");
		}
		else if (c_asm_try_consume(&template, "${:private}"))
		{
			PRINT(compiler.platform.object_format == OBJ_FORMAT_MACHO ? "L" : ".L");
		}
		else if (c_asm_try_consume(&template, "${:uid}"))
		{
			PRINT("%=");
		}
		else if (c_asm_try_consume(&template, "${"))
		{
			int templen = (int)strspn(template, "0123456789");
			ASSERT(templen && template[templen] == ':' && template[templen + 2] == '}');
			PRINTF("%%%c%.*s", template[templen + 1], templen, template);
			template += templen + 3;
		}
		else if (c_asm_try_consume(&template, "$"))
		{
			ASSERT(char_is_digit(*template));
			PRINT("%");
		}
	}
	PRINT("\"");
}

static void c_emit_asm_begin(GenContext *c, const char *template, bool is_stack_aligned)
{
	PRINT("#if defined(_MSC_VER) && !defined(__clang__)\n");
	PRINT("#error \"Inline assembly is not supported when compiling with MSVC (cl.exe). Use clang-cl, clang, gcc, or the LLVM backend instead.\"\n");
	PRINT("#else\n");
	// The C compiler only keeps the stack aligned if something needs it.
	if (is_stack_aligned) PRINT("\t{ __attribute__((aligned(16))) long long __c3_align; __asm__ __volatile__ (\"\" :: \"m\" (__c3_align));\n");
	PRINT("\t__asm__ __volatile__ (");
	c_emit_asm_template(c, template);
}

static void c_emit_asm_end(GenContext *c, bool is_stack_aligned)
{
	PRINT(");\n");
	if (is_stack_aligned) PRINT("\t}\n");
	PRINT("#endif\n");
}

static const char *c_get_asm_operand_name(GenContext *c, Decl *decl)
{
	decl = c_decl_unwrap(decl);
	if (c_is_file_global(decl))
	{
		c_emit_global_decl(c, decl);
		return c_get_decl_name(decl);
	}
	VariableId vid = c_get_or_create_decl_var(c, decl);
	return c_intern(str_printf("___var_%d", vid));
}


static void c_append_asm_operand(char **list, const char *constraint, const char *value)
{
	*list = str_printf("%s%s\"%s\" (%s)", *list, **list ? ", " : "", constraint, value);
}

static void c_append_asm_output(GenContext *c, char **list, AsmOperand *operand, const char *mem_constraint)
{
	Decl *decl = operand->decl;
	scratch_buffer_push();
	scratch_buffer_clear();
	if (operand->kind == ASM_ARG_MEMVAR)
	{
		// The write might be partial or conditional.
		scratch_buffer_printf("+%s", mem_constraint);
	}
	else
	{
		scratch_buffer_printf("=%s%s", operand->early_clobber ? "&" : "", codegen_asm_reg_constraint(operand, decl->type));
	}
	c_append_asm_operand(list, scratch_buffer_to_string(), c_get_asm_operand_name(c, decl));
	scratch_buffer_pop();
	const char *fault_ref = c_decl_fault_ref(c, decl);
	if (fault_ref) PRINTF("%s = NULL;\n", fault_ref);
}

static void c_append_asm_input(GenContext *c, char **list, AsmOperand *operand, const char *mem_constraint)
{
	Expr *expr = exprptr(operand->expr_id);
	switch (operand->kind)
	{
		case ASM_ARG_SYMBOL:
			c_emit_function_decl(c, operand->decl);
			c_append_asm_operand(list, "\" __C3_ASM_SYMBOL \"", c_get_decl_name(operand->decl));
			return;
		case ASM_ARG_MEMVAR:
			c_append_asm_operand(list, mem_constraint, c_get_asm_operand_name(c, operand->decl));
			return;
		case ASM_ARG_REGVAR:
		case ASM_ARG_VALUE:
		{
			CValue value = c_emit_rvalue(c, expr);
			c_ensure_cvalue_var(c, &value, expr->type);
			const char *constraint = operand->is_output ? str_printf("%d", operand->number) : codegen_asm_reg_constraint(operand, expr->type);
			// gcc uses the stack pointer for "r" if it has the same value, "l" is any other register.
			if (asm_target_is_x86() && str_eq(constraint, "r")) constraint = "l";
			// There is no such alternative to "R", so hide that they are the same.
			if (str_eq(constraint, "R")) PRINTF("__asm__ (\"\" : \"+r\" (___var_%d));\n", value.var);
			c_append_asm_operand(list, constraint, str_printf("___var_%d", value.var));
			return;
		}
		default:
			UNREACHABLE_VOID
	}
}

static const char *c_asm_clobber_feature(CpuFeatures *features, int index)
{
	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_X86:
		case ARCH_TYPE_X86_64:
			if (index >= X86_MM0 && index <= X86_MM7) return target_cpu_features_has(features, X86_FEAT_MMX) ? NULL : "MMX";
			if (index >= X86_XMM0 && index <= X86_XMM15) return target_cpu_features_has(features, X86_FEAT_SSE) ? NULL : "SSE";
			if (index >= X86_XMM16 && index <= X86_K7) return target_cpu_features_has(features, X86_FEAT_AVX512F) ? NULL : "AVX512";
			if (index >= X86_TMM0 && index <= X86_TMM7) return "AMX";
			if (index >= X86_R16 && index <= X86_R31) return "APX";
			return NULL;
		case ARCH_TYPE_AARCH64:
		case ARCH_TYPE_AARCH64_BE:
			return index >= AARCH64_P0 && index <= AARCH64_FFR ? "SVE" : NULL;
		case ARCH_TYPE_RISCV32:
		case ARCH_TYPE_RISCV64:
			if (index >= RISCV_F0 && index <= RISCV_F31) return target_cpu_features_has_implied(features, RISCV_FEAT_F) ? NULL : "RVF";
			if (index >= RISCV_V0 && index <= RISCV_V31) return target_cpu_features_has(features, RISCV_FEAT_V) ? NULL : "RVV";
			return NULL;
		default:
			return NULL;
	}
}
void c_emit_asm_block_stmt(GenContext *c, Ast *stmt)
{
	bool is_aarch64 = asm_target_is_aarch64();
	bool is_x86 = asm_target_is_x86();
	bool is_stack_aligned = is_x86 && stmt->asm_block_stmt.is_aligned && !c->cur_func_decl->func_decl.attr_naked;

	bool is_string = stmt->asm_block_stmt.is_string;

	AsmInlineBlock *block = stmt->asm_block_stmt.block;

	// LLVM always uses a plain base register on AArch64.
	const char *mem_constraint = is_aarch64 ? "Q" : asm_target_is_riscv() ? "A" : "m";

	char *outputs = "";
	char *inputs  = "";
	// The inputs of operands that are also outputs have no number of their own and go last.
	char *tied_inputs = "";
	FOREACH(AsmOperand *, operand, block->operands)
	{
		if (!operand->is_output)
		{
			c_append_asm_input(c, &inputs, operand, mem_constraint);
			continue;
		}
		if (operand->is_input && operand->kind == ASM_ARG_REGVAR) c_append_asm_input(c, &tied_inputs, operand, mem_constraint);
		c_append_asm_output(c, &outputs, operand, mem_constraint);
	}
	if (*tied_inputs) inputs = str_printf("%s%s%s", inputs, *inputs ? ", " : "", tied_inputs);

	c_emit_asm_begin(c, is_string ? exprptr(stmt->asm_block_stmt.asm_string)->const_expr.bytes.ptr : codegen_create_asm(stmt), is_stack_aligned);
	PRINTF("\n\t\t: %s\n\t\t: %s", outputs, inputs);

	PRINT("\n\t\t: ");

	scratch_buffer_push();
	scratch_buffer_append("\"memory\"");
	if (is_x86 || is_string) scratch_buffer_append(", \"cc\"");
	for (int i = 0; i < MAX_CLOBBER_FLAGS; i++)
	{
		if (!(block->clobbers.mask[i / 64] & (1ULL << (i % 64)))) continue;
		const char *name = asm_clobber_by_index(i);
		if (!name || (is_x86 && str_eq(name, "cc"))) continue;
		const char *feature = c_asm_clobber_feature(decl_get_cpu_features(c->cur_func_decl), i);
		if (feature)
		{
			scratch_buffer_printf(" __C3_CLOBBER_%s(\"%s\")", feature, name);
		}
		else
		{
			scratch_buffer_printf(", \"%s\"", name);
		}
	}
	PRINT(scratch_buffer_to_string());
	scratch_buffer_pop();

	c_emit_asm_end(c, is_stack_aligned);
}

void c_emit_stmt(GenContext *c, Ast *stmt)
{
	if (!stmt || !c->current_block_live)
	{
		return;
	}
	c_emit_line(c, stmt->loc);

	switch (stmt->ast_kind)
	{
		case AST_POISONED:
		case AST_FOREACH_STMT: // Lowered to AST_FOR_STMT by sema_analyse_foreach_stmt.
			UNREACHABLE_VOID
		case AST_COMPOUND_STMT:
			PRINT("{\n");
			c_emit_stmt_chain(c, stmt->compound_stmt.first_stmt);
			PRINT("}\n");
			return;
		case AST_CT_COMPOUND_STMT:
			c_emit_stmt_chain(c, stmt->ct_compound_stmt);
			return;
		case AST_DECLARE_STMT:
		{
			CValue value = {0};
			c_emit_local_decl(c, stmt->declare_stmt, &value);
			return;
		}
		case AST_DECLS_STMT:
		{
			FOREACH(Decl *, decl, stmt->decls_stmt)
			{
				if (decl)
				{
					CValue value = {0};
					c_emit_local_decl(c, decl, &value);
				}
			}
			return;
		}
		case AST_EXPR_STMT:
			c_emit_ignored_expr(c, stmt->expr_stmt);
			return;
		case AST_IF_STMT:
			c_emit_if_stmt(c, stmt);
			return;
		case AST_FOR_STMT:
			c_emit_for_stmt(c, stmt);
			return;
		case AST_RETURN_STMT:
			c_emit_return(c, stmt);
			return;
		case AST_BLOCK_EXIT_STMT:
			c_emit_block_exit_return(c, stmt);
			return;
		case AST_BREAK_STMT:
		case AST_CONTINUE_STMT:
		{
			c_emit_stmt_chain(c, stmt->contbreak_stmt.defers);
			Ast *target = astptr(stmt->contbreak_stmt.ast);
			void *block = NULL; // NOLINT
			switch (target->ast_kind)
			{
				case AST_FOR_STMT:
					block = stmt->ast_kind == AST_BREAK_STMT ? target->for_stmt.codegen.exit_block : target->for_stmt.codegen.continue_block;
					break;
				case AST_IF_STMT:
					block = target->if_stmt.codegen.break_block;
					break;
				case AST_SWITCH_STMT:
					block = target->switch_stmt.codegen.exit_block;
					break;
				default:
					UNREACHABLE_VOID
			}
			ASSERT(block);
			PRINTF("goto __C3_LABEL_%d;\n", c_ptr_to_id(block));
			c->current_block_live = false;
			return;
		}
		case AST_SWITCH_STMT:
			c_emit_switch_stmt(c, stmt);
			return;
		case AST_NEXTCASE_STMT:
			c_emit_nextcase_stmt(c, stmt);
			return;
		case AST_ASSERT_STMT:
			if (compile_asserts())
			{
				CValue cval = {0};
				Expr *assert_expr = exprptr(stmt->assert_stmt.expr);
				c_emit_expr(c, &cval, assert_expr);
				if (!c->current_block_live) return;
				c_value_check_fault(c, &cval);
				c_ensure_cvalue_var(c, &cval, type_bool);
				PRINTF("if (!___var_%d) {\n", cval.var);
				SourceLocId loc             = assert_expr->loc;
				Expr *message_expr           = exprptrzero(stmt->assert_stmt.message);
				PanicFunction panic_function = stmt->assert_stmt.panic_function;
				if (panic_function != PANIC_FN_MESSAGE)
				{
					c_emit_panic_fn(c, panic_function, loc, stmt->assert_stmt.panic_text, NULL);
				}
				else if (!message_expr)
				{
					c_emit_panic_fn(c, PANIC_FN_ASSERT_VIOLATION, loc, NULL, NULL);
				}
				else if (vec_size(stmt->assert_stmt.args))
				{
					c_emit_panic(c, message_expr->const_expr.bytes.ptr, loc, stmt->assert_stmt.args);
				}
				else
				{
					c_emit_panic_fn(c, PANIC_FN_MESSAGE, loc, &message_expr->const_expr.bytes.ptr, NULL);
				}
				PRINT("}\n");
			}
			return;
		case AST_ASM_BLOCK_STMT:
			c_emit_asm_block_stmt(c, stmt);
			return;
		case AST_NOP_STMT:
			PRINT(";\n");
			return;
		case AST_DEFER_STMT:
			return;
		default:
			UNREACHABLE_VOID
	}
}

void c_emit_stmt_chain(GenContext *c, AstId current)
{
	while (current)
	{
		Ast *stmt = ast_next(&current);
		if (!c->current_block_live)
		{
			continue;
		}
		c_emit_stmt(c, stmt);
	}
}