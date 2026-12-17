#include "c_codegen_internal.h"

typedef struct
{
	BuiltinFunction kind;
	const char *c_fn;
} BuiltinMap;

static const BuiltinMap simple_builtins_table[] = {
    {BUILTIN_SQRT, "__builtin_sqrt"},
    {BUILTIN_SIN, "__builtin_sin"},
    {BUILTIN_COS, "__builtin_cos"},
    {BUILTIN_TAN, "__builtin_tan"},
    {BUILTIN_ASIN, "__builtin_asin"},
    {BUILTIN_ACOS, "__builtin_acos"},
    {BUILTIN_ATAN, "__builtin_atan"},
    {BUILTIN_SINH, "__builtin_sinh"},
    {BUILTIN_COSH, "__builtin_cosh"},
    {BUILTIN_TANH, "__builtin_tanh"},
    {BUILTIN_EXP, "__builtin_exp"},
    {BUILTIN_EXP2, "__builtin_exp2"},
    {BUILTIN_EXP10, "__builtin_exp10"},
    {BUILTIN_LOG, "__builtin_log"},
    {BUILTIN_LOG2, "__builtin_log2"},
    {BUILTIN_LOG10, "__builtin_log10"},
    {BUILTIN_FLOOR, "__builtin_floor"},
    {BUILTIN_CEIL, "__builtin_ceil"},
    {BUILTIN_ROUND, "__builtin_round"},
    {BUILTIN_ROUNDEVEN, "__c3_roundeven"},
    {BUILTIN_TRUNC, "__builtin_trunc"},
    {BUILTIN_RINT, "__builtin_rint"},
    {BUILTIN_NEARBYINT, "__builtin_nearbyint"},
    {BUILTIN_LRINT, "__builtin_lrint"},
    {BUILTIN_LROUND, "__builtin_lround"},
    {BUILTIN_POW, "__builtin_pow"},
    {BUILTIN_POW_INT, "__builtin_pow"},
    {BUILTIN_FMA, "__builtin_fma"},
    {BUILTIN_FMULADD, "__builtin_fma"},
    {BUILTIN_COPYSIGN, "__builtin_copysign"},
};

static const char *c_vec_elem_operand(GenContext *c, CValue *arg, int k)
{
	Type *t  = arg->type ? type_flatten(arg->type) : NULL;
	bool ptr = (t && t->type_kind == TYPE_POINTER) || (arg->kind == CV_ADDRESS);
	if (ptr && t && t->pointer)
	{
		t = type_flatten(t->pointer);
	}
	if (c_type_is_vec_or_arr(t))
	{
		return str_printf("___var_%d%sptr[%d]", arg->var, c_arrow(arg), k);
	}
	if (ptr)
	{
		return str_printf("*(%s*)___var_%d", c_type_name(c, t), arg->var);
	}
	return str_printf("___var_%d", arg->var);
}

static inline int c_get_const_int_arg(Expr *expr, int def_val)
{
	if (expr && expr->expr_kind == EXPR_CONST && expr->const_expr.const_kind == CONST_INTEGER)
	{
		return (int)expr->const_expr.ixx.i.low;
	}
	return def_val;
}

// The unsigned integer type holding the bits of the float type `type`.
static const char *c_float_bits_type(GenContext *c, Type *type)
{
	return c_type_name(c, type_int_unsigned_by_bitsize(type_size(type) * 8));
}

// An atomic `*ptr = *ptr op val` on a float, or with a comparison `op`, `*ptr = *ptr op val ? *ptr : val`.
static void c_emit_atomic_float_cas(GenContext *c, int temp, const char *tn, Type *rtype, int ptr_var, int val_var, BinaryOp op)
{
	const char *u_int = c_float_bits_type(c, rtype);
	const char *val   = str_printf("___var_%d", val_var);
	PRINTF("%s ___var_%d;\n", tn, temp);
	PRINT("{\n");
	PRINTF("\tunion { %s f; %s i; } _old, _new;\n", tn, u_int);
	PRINTF("\t_old.f = *(volatile %s*)___var_%d;\n", tn, ptr_var);
	PRINTF("\tdo {\n");
	if (op >= BINARYOP_GT && op <= BINARYOP_EQ)
	{
		PRINTF("\t\t_new.f = %s ? _old.f : %s;\n", c_binary_str(op, rtype, "_old.f", val), val);
	}
	else
	{
		PRINTF("\t\t_new.f = %s;\n", c_binary_str(op, rtype, "_old.f", val));
	}
	PRINTF("\t} while (!__atomic_compare_exchange_n((%s*)___var_%d, &_old.i, _new.i, 1, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST));\n", u_int, ptr_var);
	PRINTF("\t___var_%d = _old.f;\n", temp);
	PRINT("}\n");
}

static void c_emit_builtin_gather_load(GenContext *c, CValue *value, Type *return_type, CValue *c_args, bool is_gather)
{
	int temp            = c_emit_temp_var(c, value, return_type);
	const char *tn      = c_type_name(c, return_type);
	c_value_rvalue(c, &c_args[0]);
	c_value_rvalue(c, &c_args[1]);
	c_value_rvalue(c, &c_args[2]);
	Type *flat_ret      = type_flatten(return_type);
	int len             = c_type_is_vec_or_arr(flat_ret) ? (int)flat_ret->array.len : 0;
	Type *elem_type     = flat_ret ? flat_ret->array.base : type_void;
	const char *elem_tn = c_type_name(c, elem_type);
	PRINTF("%s ___var_%d;\n", tn, temp);
	for (int i = 0; i < len; i++)
	{
		PRINTF("if (___var_%d.ptr[%d]) {\n", c_args[1].var, i);
		if (is_gather)
		{
			PRINTF("\t___var_%d.ptr[%d] = *(%s*)___var_%d.ptr[%d];\n", temp, i, elem_tn, c_args[0].var, i);
		}
		else
		{
			PRINTF("\t___var_%d.ptr[%d] = ((%s*)___var_%d)[%d];\n", temp, i, elem_tn, c_args[0].var, i);
		}
		PRINTF("} else {\n");
		PRINTF("\t___var_%d.ptr[%d] = ___var_%d.ptr[%d];\n", temp, i, c_args[2].var, i);
		PRINTF("}\n");
	}
}

static void c_emit_builtin_scatter_store(GenContext *c, CValue *value, Expr **args, CValue *c_args, bool is_scatter)
{
	c_value_rvalue(c, &c_args[0]);
	c_value_rvalue(c, &c_args[1]);
	c_value_rvalue(c, &c_args[2]);
	Type *flat_val      = type_flatten(args[1]->type);
	int len             = c_type_is_vec_or_arr(flat_val) ? (int)flat_val->array.len : 0;
	Type *elem_type     = flat_val ? flat_val->array.base : type_void;
	const char *elem_tn = c_type_name(c, elem_type);
	for (int i = 0; i < len; i++)
	{
		PRINTF("if (___var_%d.ptr[%d]) {\n", c_args[2].var, i);
		if (is_scatter)
		{
			PRINTF("\t*(%s*)___var_%d.ptr[%d] = ___var_%d.ptr[%d];\n", elem_tn, c_args[0].var, i, c_args[1].var, i);
		}
		else
		{
			PRINTF("\t((%s*)___var_%d)[%d] = ___var_%d.ptr[%d];\n", elem_tn, c_args[0].var, i, c_args[1].var, i);
		}
		PRINTF("}\n");
	}
	c_value_set_void(value);
}

static bool c_try_emit_table_builtin(GenContext *c, CValue *value, Type *return_type, BuiltinFunction bfn, CValue *c_args, int arg_idx, bool has_return)
{
	for (size_t i = 0; i < sizeof(simple_builtins_table) / sizeof(simple_builtins_table[0]); i++)
	{
		if (simple_builtins_table[i].kind != bfn)
		{
			continue;
		}
		// Vectors call the function per lane. float16 and bfloat go through double.
		Type *flat_ret = has_return && return_type ? type_flatten(return_type) : NULL;
		bool is_vec    = c_type_is_vec_or_arr(flat_ret);
		const char *call = str_printf("%s(", simple_builtins_table[i].c_fn);
		for (int j = 0; j < arg_idx; j++)
		{
			if (!is_vec) c_value_rvalue(c, &c_args[j]);
			Type *arg_t = c_safe_type_lower(c_args[j].type);
			if (c_type_is_vec_or_arr(arg_t)) arg_t = arg_t->array.base;
			const char *arg = is_vec ? str_printf("$%d", j) : str_printf("___var_%d", c_args[j].var);
			call = str_printf("%s%s%s", call, j ? ", " : "", c_half_to_f64_str(arg_t, arg));
		}
		call = str_printf("%s)", call);
		if (!has_return)
		{
			c_value_set_void(value);
			PRINTF("%s;\n", call);
			return true;
		}
		c_emit_type_forward_decl(c, return_type);
		int temp = c_emit_temp_var(c, value, return_type);
		if (is_vec)
		{
			c_emit_lanewise(c, temp, return_type, c_half_from_f64_str(flat_ret->array.base, call), c_args, arg_idx);
			return true;
		}
		PRINTF("%s ___var_%d = %s;\n", c_type_name(c, return_type), temp, c_half_from_f64_str(return_type, call));
		return true;
	}
	return false;
}

// Saturating add/sub/mul of the integer lvalue strings `a` and `b` of type `t` into `dst`.
static void c_emit_sat_lane(GenContext *c, const char *dst, Type *t, BuiltinFunction op, const char *a, const char *b)
{
	BinaryOp bop = op == BUILTIN_SAT_SUB ? BINARYOP_SUB : (op == BUILTIN_SAT_MUL ? BINARYOP_MULT : BINARYOP_ADD);
	PRINTF("if (%s(%s, %s, &%s)) {\n", c_overflow_builtin_name(bop, t), a, b, dst);
	if (type_is_signed(t))
	{
		const char *zero        = c_int_value_str(c, t, 0);
		const char *is_max_cond = op == BUILTIN_SAT_SUB ? c_binary_str(BINARYOP_LT, t, b, zero)
		                        : op == BUILTIN_SAT_MUL ? str_printf("%s == %s", c_binary_str(BINARYOP_LT, t, a, zero), c_binary_str(BINARYOP_LT, t, b, zero))
		                                                : c_binary_str(BINARYOP_GE, t, b, zero);
		PRINTF("\t%s = (%s) ? %s : %s;\n", dst, is_max_cond, c_int_limit_str(c, t, true), c_int_limit_str(c, t, false));
	}
	else
	{
		PRINTF("\t%s = %s;\n", dst, c_int_limit_str(c, t, op != BUILTIN_SAT_SUB));
	}
	PRINT("}\n");
}

// $$bitreverse of the integer expression `x` of type `t` into the lvalue `dst`.
static void c_emit_bitreverse_lane(GenContext *c, const char *dst, Type *t, const char *x)
{
	if (c_type_is_int128(t))
	{
		PRINTF("%s = __c3_u128_bitreverse(%s);\n", dst, x);
		return;
	}
	int bits        = (int)type_size(t) * 8;
	const char *utn = c_type_name(c, type_int_unsigned_by_bitsize(bits));
	PRINTF("%s = 0;\n", dst);
	PRINTF("for (int ___i = 0; ___i < %d; ___i++) { if ((((%s)%s) >> ___i) & 1) %s |= (%s)((%s)1 << (%d - ___i)); }\n",
	       bits, utn, x, dst, c_type_name(c, t), utn, bits - 1);
}

// One lane of $$clz, $$ctz, $$popcount or $$bswap on the integer expression `x` of type `t`.
static const char *c_bit_builtin_lane(GenContext *c, BuiltinFunction builtin, Type *t, const char *x)
{
	const char *tn  = c_type_name(c, t);
	int bytes       = (int)type_size(t);
	int bits        = bytes * 8;
	const char *utn = c_type_name(c, type_int_unsigned_by_bitsize(bits));
	if (c_type_is_int128(t))
	{
		if (builtin == BUILTIN_BSWAP) return str_printf("__c3_u128_bswap(%s)", x);
		const char *name = builtin == BUILTIN_CTLZ ? "clz" : (builtin == BUILTIN_CTTZ ? "ctz" : "popcount");
		return c_scalar_convert_str(c, t, type_ulong, str_printf("__c3_u128_%s(%s)", name, x));
	}
	switch (builtin)
	{
		case BUILTIN_CTLZ:
			return str_printf("((%s)%s == 0 ? (%s)%d : (%s)(__builtin_clzll((uint64_t)(%s)%s) - %d))", utn, x, tn, bits, tn, utn, x, 64 - bits);
		case BUILTIN_CTTZ:
			return str_printf("((%s)%s == 0 ? (%s)%d : (%s)__builtin_ctzll((uint64_t)(%s)%s))", utn, x, tn, bits, tn, utn, x);
		case BUILTIN_POPCOUNT:
			return str_printf("(%s)__builtin_popcountll((uint64_t)(%s)%s)", tn, utn, x);
		case BUILTIN_BSWAP:
			// Sema folds the single byte case.
			switch (bytes)
			{
				case 2: return str_printf("(%s)__builtin_bswap16((uint16_t)%s)", tn, x);
				case 4: return str_printf("(%s)__builtin_bswap32((uint32_t)%s)", tn, x);
				case 8: return str_printf("(%s)__builtin_bswap64((uint64_t)%s)", tn, x);
				default: UNREACHABLE
			}
		default: UNREACHABLE
	}
}

// Saturating left shift of the integer lvalue string `a` of type `t` by `b` into `dst`.
static void c_emit_sat_shl_lane(GenContext *c, const char *dst, Type *t, const char *a, const char *b)
{
	const char *tn   = c_type_name(c, t);
	int bits         = (int)type_size(t) * 8;
	const char *utn  = c_type_name(c, type_int_unsigned_by_bitsize(bits));
	bool is_signed   = type_is_signed(t);
	bool is_wide     = c_type_is_int128(t);
	const char *zero = c_int_value_str(c, t, 0);
	const char *max_val = c_int_limit_str(c, t, true);
	const char *min_val = c_int_limit_str(c, t, false);
	const char *towards = is_signed ? str_printf("%s ? %s : %s", c_binary_str(BINARYOP_GT, t, a, zero), max_val, min_val) : max_val;
	PRINTF("{\n\tuint64_t _shift = %s;\n", c_shift_amount_str(t, b));
	PRINTF("\tif (_shift >= %d) {\n", bits);
	if (is_signed)
	{
		PRINTF("\t\t%s = %s ? %s : (%s ? %s : %s);\n", dst, c_binary_str(BINARYOP_GT, t, a, zero), max_val,
		       c_binary_str(BINARYOP_LT, t, a, zero), min_val, zero);
	}
	else
	{
		PRINTF("\t\t%s = %s ? %s : %s;\n", dst, c_binary_str(BINARYOP_NE, t, a, zero), max_val, zero);
	}
	PRINTF("\t} else {\n");
	const char *shifted = is_wide ? c_binary_str(BINARYOP_SHL, t, a, "_shift") : str_printf("(%s)((%s)%s << _shift)", tn, utn, a);
	const char *back    = is_wide ? c_binary_str(BINARYOP_SHR, t, "_res", "_shift") : str_printf("(%s)(_res >> _shift)", tn);
	PRINTF("\t\t%s _res = %s;\n", tn, shifted);
	PRINTF("\t\tif (%s) {\n", c_binary_str(BINARYOP_NE, t, back, a));
	PRINTF("\t\t\t%s = %s;\n", dst, towards);
	PRINTF("\t\t} else {\n");
	PRINTF("\t\t\t%s = _res;\n", dst);
	PRINT("\t\t}\n\t}\n}\n");
}

// Saturating builtins, as LLVM's intrinsics: lane by lane for vectors.
static void c_emit_builtin_sat(GenContext *c, CValue *value, Type *rtype, BuiltinFunction op, CValue *a, CValue *b)
{
	c_value_rvalue(c, a);
	c_value_rvalue(c, b);
	int temp = c_emit_temp_var(c, value, rtype);
	PRINTF("%s ___var_%d = {0};\n", c_type_name(c, rtype), temp);
	bool is_vec = c_type_is_vec_or_arr(rtype);
	int lanes   = is_vec ? (int)rtype->array.len : 1;
	Type *lane  = is_vec ? c_safe_type_lower(rtype->array.base) : rtype;
	for (int k = 0; k < lanes; k++)
	{
		const char *idx = is_vec ? str_printf(".ptr[%d]", k) : "";
		const char *dst = str_printf("___var_%d%s", temp, idx);
		const char *la  = str_printf("___var_%d%s", a->var, idx);
		const char *lb  = str_printf("___var_%d%s", b->var, idx);
		if (op == BUILTIN_SAT_SHL)
		{
			c_emit_sat_shl_lane(c, dst, lane, la, lb);
		}
		else
		{
			c_emit_sat_lane(c, dst, lane, op, la, lb);
		}
	}
}

static void c_emit_builtin_reduce(GenContext *c, CValue *value, Type *rtype, BuiltinFunction op, CValue *c_args)
{
	int temp       = c_emit_temp_var(c, value, rtype);
	const char *tn = c_type_name(c, rtype);

	CValue *vec_arg = &c_args[0];
	CValue *acc_arg = NULL;
	// Sema puts the accumulator of fadd and fmul first.
	if (op == BUILTIN_REDUCE_FADD || op == BUILTIN_REDUCE_FMUL)
	{
		acc_arg = &c_args[0];
		vec_arg = &c_args[1];
	}

	Type *vt    = type_flatten(vec_arg->type);
	bool is_ptr = false;
	if (vt && vt->type_kind == TYPE_POINTER && vt->pointer)
	{
		is_ptr = true;
		vt     = type_flatten(vt->pointer);
	}
	if (vec_arg->kind == CV_ADDRESS)
	{
		is_ptr = true;
	}

	bool is_vec = c_type_is_vec_or_arr(vt);
	int len     = is_vec ? c_type_aggregate_len(vt) : 1;

	if (!is_vec)
	{
		if (acc_arg)
		{
			c_value_rvalue(c, acc_arg);
			c_value_rvalue(c, vec_arg);
			PRINTF("%s ___var_%d = (%s)(___var_%d + ___var_%d);\n", tn, temp, tn, acc_arg->var, vec_arg->var);
		}
		else if (is_ptr)
		{
			PRINTF("%s ___var_%d = *(%s*)___var_%d;\n", tn, temp, tn, vec_arg->var);
		}
		else
		{
			c_value_rvalue(c, vec_arg);
			PRINTF("%s ___var_%d = ___var_%d;\n", tn, temp, vec_arg->var);
		}
		return;
	}

	const char *arrow = c_arrow(vec_arg);
	int start_k       = 1;
	if (acc_arg)
	{
		c_value_rvalue(c, acc_arg);
		PRINTF("%s ___var_%d = ___var_%d;\n", tn, temp, acc_arg->var);
		start_k = 0;
	}
	else
	{
		PRINTF("%s ___var_%d = ___var_%d%sptr[0];\n", tn, temp, vec_arg->var, arrow);
	}

	const char *acc = str_printf("___var_%d", temp);
	if (op == BUILTIN_REDUCE_MIN || op == BUILTIN_REDUCE_MAX)
	{
		BinaryOp comp_op = (op == BUILTIN_REDUCE_MIN) ? BINARYOP_LT : BINARYOP_GT;
		for (int k = start_k; k < len; k++)
		{
			const char *lane = str_printf("___var_%d%sptr[%d]", vec_arg->var, arrow, k);
			PRINTF("if (%s) %s = %s;\n", c_binary_str(comp_op, rtype, lane, acc), acc, lane);
		}
		return;
	}

	BinaryOp bin_op = BINARYOP_ADD;
	switch (op)
	{
		case BUILTIN_REDUCE_MUL:
		case BUILTIN_REDUCE_FMUL: bin_op = BINARYOP_MULT; break;
		case BUILTIN_REDUCE_AND: bin_op = BINARYOP_BIT_AND; break;
		case BUILTIN_REDUCE_OR: bin_op = BINARYOP_BIT_OR; break;
		case BUILTIN_REDUCE_XOR: bin_op = BINARYOP_BIT_XOR; break;
		default: break;
	}
	for (int k = start_k; k < len; k++)
	{
		PRINTF("%s = %s;\n", acc, c_binary_str(bin_op, rtype, acc, str_printf("___var_%d%sptr[%d]", vec_arg->var, arrow, k)));
	}
}

void c_emit_builtin_call(GenContext *c, CValue *value, Expr *expr)
{
	Expr *bfn               = expr->call_expr.function ? exprptrzero(expr->call_expr.function) : NULL;
	BuiltinFunction builtin = bfn && bfn->expr_kind == EXPR_BUILTIN ? bfn->builtin_expr.builtin : BUILTIN_TRAP;
	if (builtin_needs_libm(builtin)) compiler.linking.link_math = true;

	Expr **args    = expr->call_expr.arguments;
	int num_args   = vec_size(args);
	CValue *c_args = (CValue *)malloc(sizeof(CValue) * (num_args > 0 ? num_args : 1));
	for (int i = 0; i < num_args; i++)
	{
		c_args[i] = (CValue){0};
		if (args[i])
		{
			c_emit_expr(c, &c_args[i], args[i]);
			c_ensure_cvalue_var(c, &c_args[i], args[i]->type);
		}
	}

	Type *return_type = c_safe_type_lower(expr->type);
	bool has_return   = (return_type->type_kind != TYPE_VOID && !expr->call_expr.no_return);

	if (c_try_emit_table_builtin(c, value, return_type, builtin, c_args, num_args, has_return))
	{
		free(c_args);
		return;
	}

	switch (builtin)
	{
		case BUILTIN_MEMCOPY:
		case BUILTIN_MEMCOPY_INLINE:
			c_value_rvalue(c, &c_args[2]);
			PRINTF("__c3_memcpy((void*)___var_%d, (void*)___var_%d, (size_t)___var_%d);\n", c_args[0].var, c_args[1].var, c_args[2].var);
			c_value_set_void(value);
			break;
		case BUILTIN_MEMMOVE:
			c_value_rvalue(c, &c_args[2]);
			PRINTF("__c3_memmove((void*)___var_%d, (void*)___var_%d, (size_t)___var_%d);\n", c_args[0].var, c_args[1].var, c_args[2].var);
			c_value_set_void(value);
			break;
		case BUILTIN_MEMSET:
		case BUILTIN_MEMSET_INLINE:
			c_value_rvalue(c, &c_args[1]);
			c_value_rvalue(c, &c_args[2]);
			PRINTF("__c3_memset((void*)___var_%d, (int)___var_%d, (size_t)___var_%d);\n", c_args[0].var, c_args[1].var, c_args[2].var);
			c_value_set_void(value);
			break;
		case BUILTIN_SYSCALL:
		{
			for (int i = 0; i < num_args; i++)
			{
				c_value_rvalue(c, &c_args[i]);
			}
			int temp = c_emit_temp_var(c, value, return_type);
			PRINTF("%s ___var_%d = __c3_syscall(%s, ", c_type_name(c, return_type), temp, c_type_name(c, return_type));
			for (int i = 0; i < num_args; i++)
			{
				if (i > 0)
				{
					PRINT(", ");
				}
				PRINTF("(long)___var_%d", c_args[i].var);
			}
			PRINT(");\n");
			break;
		}
		case BUILTIN_ANY_MAKE:
		{
			c_value_rvalue(c, &c_args[1]);
			int temp = c_emit_temp_var(c, value, type_any);
			PRINTF("__c3_any__ ___var_%d = (__c3_any__){ .ptr = (void*)___var_%d, .typeid = (c3typeid_t)___var_%d };\n",
			       temp, c_args[0].var, c_args[1].var);
			break;
		}
		case BUILTIN_MATRIX_MUL:
		{
			int M = c_get_const_int_arg(args[2], 4);
			int K = c_get_const_int_arg(args[3], 4);
			int N = c_get_const_int_arg(args[4], 4);
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			PRINTF("%s ___var_%d = {0};\n", tn, temp);
			const char *arrow0 = c_arrow(&c_args[0]);
			const char *arrow1 = c_arrow(&c_args[1]);

			for (int col = 0; col < N; col++)
			{
				for (int row = 0; row < M; row++)
				{
					int out_idx = col * M + row;
					PRINTF("___var_%d.ptr[%d] = ", temp, out_idx);
					for (int k = 0; k < K; k++)
					{
						if (k > 0)
						{
							PRINT(" + ");
						}
						PRINTF("(___var_%d%sptr[%d] * ___var_%d%sptr[%d])",
						       c_args[0].var, arrow0, k * M + row,
						       c_args[1].var, arrow1, col * K + k);
					}
					PRINT(";\n");
				}
			}
			break;
		}
		case BUILTIN_MATRIX_TRANSPOSE:
		{
			int M = c_get_const_int_arg(args[1], 4);
			int N = c_get_const_int_arg(args[2], 4);
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			PRINTF("%s ___var_%d = {0};\n", tn, temp);
			const char *arrow0 = c_arrow(&c_args[0]);
			for (int r = 0; r < M; r++)
			{
				for (int c_idx = 0; c_idx < N; c_idx++)
				{
					PRINTF("___var_%d.ptr[%d] = ___var_%d%sptr[%d];\n",
					       temp, r * N + c_idx, c_args[0].var, arrow0, c_idx * M + r);
				}
			}
			break;
		}
		case BUILTIN_TRAP:
		case BUILTIN_UNREACHABLE:
			PRINT("__c3_abort();\n");
			c->current_block_live = false;
			c_value_set_void(value);
			break;
		case BUILTIN_BREAKPOINT:
			PRINT("__c3_breakpoint();\n");
			c_value_set_void(value);
			break;
		case BUILTIN_MIN:
		case BUILTIN_MAX:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			BinaryOp op    = (builtin == BUILTIN_MIN) ? BINARYOP_LT : BINARYOP_GT;
			Type *flat_ret = return_type ? type_flatten(return_type) : NULL;
			if (c_type_is_vec_or_arr(flat_ret))
			{
				int len      = c_type_aggregate_len(flat_ret);
				Type *lane_t = c_safe_type_lower(flat_ret->array.base);
				PRINTF("%s ___var_%d;\n", tn, temp);
				for (int k = 0; k < len; k++)
				{
					const char *a0  = c_vec_elem_operand(c, &c_args[0], k);
					const char *cur = str_printf("___var_%d.ptr[%d]", temp, k);
					PRINTF("%s = %s;\n", cur, a0);
					for (int a = 1; a < num_args; a++)
					{
						const char *next = c_vec_elem_operand(c, &c_args[a], k);
						PRINTF("if (%s) %s = %s;\n", c_binary_str(op, lane_t, next, cur), cur, next);
					}
				}
			}
			else
			{
				c_value_rvalue(c, &c_args[0]);
				PRINTF("%s ___var_%d = ___var_%d;\n", tn, temp, c_args[0].var);
				const char *cur = str_printf("___var_%d", temp);
				for (int a = 1; a < num_args; a++)
				{
					c_value_rvalue(c, &c_args[a]);
					const char *next = str_printf("___var_%d", c_args[a].var);
					PRINTF("if (%s) %s = %s;\n", c_binary_str(op, return_type, next, cur), cur, next);
				}
			}
			break;
		}
		case BUILTIN_SELECT:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			c_value_rvalue(c, &c_args[0]);
			c_value_rvalue(c, &c_args[1]);
			c_value_rvalue(c, &c_args[2]);
			if (c_type_is_aggregate(return_type))
			{
				c_emit_lanewise(c, temp, return_type, "$0 ? $1 : $2", c_args, 3);
			}
			else
			{
				PRINTF("%s ___var_%d = ___var_%d ? ___var_%d : ___var_%d;\n", tn, temp, c_args[0].var, c_args[1].var, c_args[2].var);
			}
			break;
		}
		case BUILTIN_GATHER:
			c_emit_builtin_gather_load(c, value, return_type, c_args, true);
			break;
		case BUILTIN_MASKED_LOAD:
			c_emit_builtin_gather_load(c, value, return_type, c_args, false);
			break;
		case BUILTIN_SCATTER:
			c_emit_builtin_scatter_store(c, value, args, c_args, true);
			break;
		case BUILTIN_MASKED_STORE:
			c_emit_builtin_scatter_store(c, value, args, c_args, false);
			break;
		case BUILTIN_MASK_TO_INT:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			c_value_rvalue(c, &c_args[0]);
			Type *vec          = type_flatten(args[0]->type);
			int len            = c_type_is_vec_or_arr(vec) ? (int)vec->array.len : 0;
			PRINTF("%s ___var_%d = %s;\n", tn, temp, c_type_zero_literal(return_type));
			for (int i = 0; i < len; i++)
			{
				const char *bit = c_type_is_int128(return_type)
				                  ? str_printf("___var_%d = __c3_u128_or(___var_%d, __c3_u128_shl(__c3_u128_from_u64(1), %d))", temp, temp, i)
				                  : str_printf("___var_%d |= (%s)((uint64_t)1 << %d)", temp, tn, i);
				PRINTF("if (___var_%d.ptr[%d]) %s;\n", c_args[0].var, i, bit);
			}
			break;
		}
		case BUILTIN_INT_TO_MASK:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			c_value_rvalue(c, &c_args[0]);
			Type *arg0_type    = type_flatten(args[0]->type);
			BitSize bits       = type_bit_size(arg0_type);
			const char *u_tn   = c_type_name(c, type_int_unsigned_by_bitsize(bits));
			const char *lane   = bits > 64 ? "__c3_u128_nonzero(__c3_u128_and($0, __c3_u128_shl(__c3_u128_from_u64(1), $k)))"
			                               : str_printf("(((%s)$0 & ((uint64_t)1 << $k)) != 0)", u_tn);
			c_emit_lanewise(c, temp, return_type, lane, c_args, 1);
			break;
		}
		case BUILTIN_SWIZZLE:
		case BUILTIN_SWIZZLE2:
		{
			bool is_swizzle2 = (builtin == BUILTIN_SWIZZLE2);
			int first_mask   = is_swizzle2 ? 2 : 1;
			int temp         = c_emit_temp_var(c, value, return_type);
			const char *tn   = c_type_name(c, return_type);
			c_value_rvalue(c, &c_args[0]);
			if (is_swizzle2)
			{
				c_value_rvalue(c, &c_args[1]);
			}
			Type *flat     = type_flatten(args[0]->type);
			int components = (int)flat->array.len;
			PRINTF("%s ___var_%d;\n", tn, temp);
			int out_len = num_args - first_mask;
			for (int i = 0; i < out_len; i++)
			{
				int mask_idx = first_mask + i;
				int idx      = (int)args[mask_idx]->const_expr.ixx.i.low;
				if (is_swizzle2 && idx >= components)
				{
					PRINTF("___var_%d.ptr[%d] = ___var_%d.ptr[%d];\n", temp, i, c_args[1].var, idx - components);
				}
				else
				{
					PRINTF("___var_%d.ptr[%d] = ___var_%d.ptr[%d];\n", temp, i, c_args[0].var, idx);
				}
			}
			break;
		}
		case BUILTIN_EXACT_ADD:
		case BUILTIN_EXACT_SUB:
		case BUILTIN_EXACT_MUL:
		case BUILTIN_EXACT_DIV:
		case BUILTIN_EXACT_MOD:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			BinaryOp op    = (builtin == BUILTIN_EXACT_ADD) ? BINARYOP_ADD : (builtin == BUILTIN_EXACT_SUB) ? BINARYOP_SUB
			               : (builtin == BUILTIN_EXACT_MUL) ? BINARYOP_MULT : (builtin == BUILTIN_EXACT_DIV) ? BINARYOP_DIV
			                                                                                                 : BINARYOP_MOD;
			c_value_rvalue(c, &c_args[0]);
			c_value_rvalue(c, &c_args[1]);
			PRINTF("%s ___var_%d = %s;\n", tn, temp,
			       c_binary_str(op, return_type, str_printf("___var_%d", c_args[0].var), str_printf("___var_%d", c_args[1].var)));
			break;
		}
		case BUILTIN_EXACT_NEG:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			c_value_rvalue(c, &c_args[0]);
			PRINTF("%s ___var_%d = %s;\n", tn, temp, c_int_neg_str(return_type, str_printf("___var_%d", c_args[0].var)));
			break;
		}
		case BUILTIN_OVERFLOW_ADD:
		case BUILTIN_OVERFLOW_SUB:
		case BUILTIN_OVERFLOW_MUL:
		{
			c_value_rvalue(c, &c_args[0]);
			c_value_rvalue(c, &c_args[1]);
			Type *flag_type   = c_type_is_vec_or_arr(return_type) ? return_type : type_bool;
			int temp          = c_emit_temp_var(c, value, flag_type);
			BinaryOp op       = (builtin == BUILTIN_OVERFLOW_SUB) ? BINARYOP_SUB : (builtin == BUILTIN_OVERFLOW_MUL) ? BINARYOP_MULT : BINARYOP_ADD;
			Type *op_type     = c_safe_type_lower(c_args[0].type);
			const char *bname = c_overflow_builtin_name(op, c_type_is_vec_or_arr(op_type) ? op_type->array.base : op_type);
			if (c_type_is_vec_or_arr(op_type))
			{
				// As LLVM's vector overflow intrinsics: one flag per lane, the result is a bool vector.
				c_emit_lanewise(c, temp, return_type, str_printf("%s($0, $1, &((%s*)$2)->ptr[$k])", bname, c_type_name(c, op_type)), c_args, 3);
				break;
			}
			PRINTF("bool ___var_%d = %s(___var_%d, ___var_%d, (%s*)___var_%d);\n",
			       temp, bname, c_args[0].var, c_args[1].var, c_type_name(c, op_type), c_args[2].var);
			break;
		}
		case BUILTIN_SAT_ADD:
		case BUILTIN_SAT_SUB:
		case BUILTIN_SAT_MUL:
		case BUILTIN_SAT_SHL:
			c_emit_builtin_sat(c, value, return_type, builtin, &c_args[0], &c_args[1]);
			break;
		case BUILTIN_CTLZ:
		case BUILTIN_CTTZ:
		case BUILTIN_POPCOUNT:
		case BUILTIN_BSWAP:
		{
			c_value_rvalue(c, &c_args[0]);
			int temp = c_emit_temp_var(c, value, return_type);
			if (c_type_is_vec_or_arr(return_type))
			{
				Type *elem_t = c_safe_type_lower(type_flatten(return_type->array.base));
				c_emit_lanewise(c, temp, return_type, c_bit_builtin_lane(c, builtin, elem_t, "$0"), c_args, 1);
				break;
			}
			PRINTF("%s ___var_%d = %s;\n", c_type_name(c, return_type), temp,
			       c_bit_builtin_lane(c, builtin, return_type, str_printf("___var_%d", c_args[0].var)));
			break;
		}
		case BUILTIN_BITREVERSE:
		{
			c_value_rvalue(c, &c_args[0]);
			int temp = c_emit_temp_var(c, value, return_type);
			PRINTF("%s ___var_%d;\n", c_type_name(c, return_type), temp);
			if (c_type_is_vec_or_arr(return_type))
			{
				Type *elem_t = c_safe_type_lower(type_flatten(return_type->array.base));
				for (ArrayIndex k = 0; k < return_type->array.len; k++)
				{
					c_emit_bitreverse_lane(c, str_printf("___var_%d.ptr[%lld]", temp, (long long)k), elem_t,
					                       str_printf("___var_%d.ptr[%lld]", c_args[0].var, (long long)k));
				}
				break;
			}
			c_emit_bitreverse_lane(c, str_printf("___var_%d", temp), return_type, str_printf("___var_%d", c_args[0].var));
			break;
		}
		case BUILTIN_FSHL:
		case BUILTIN_FSHR:
		{
			bool is_left = builtin == BUILTIN_FSHL;
			for (int i = 0; i < 3; i++) c_value_rvalue(c, &c_args[i]);
			int a          = c_args[0].var;
			int b          = c_args[1].var;
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			if (c_type_is_int128(return_type))
			{
				PRINTF("%s ___var_%d = __c3_u128_%s(___var_%d, ___var_%d, ___var_%d);\n", tn, temp, is_left ? "fshl" : "fshr", a, b, c_args[2].var);
				break;
			}
			PRINTF("%s ___var_%d;\n", tn, temp);
			PRINTF("{\n\tsize_t _w = sizeof(%s) * 8;\n", tn);
			PRINTF("\tsize_t _s = ___var_%d & (_w - 1);\n", c_args[2].var);
			if (is_left)
			{
				PRINTF("\t___var_%d = _s ? ((___var_%d << _s) | (___var_%d >> (_w - _s))) : ___var_%d;\n}\n", temp, a, b, a);
			}
			else
			{
				PRINTF("\t___var_%d = _s ? ((___var_%d << (_w - _s)) | (___var_%d >> _s)) : ___var_%d;\n}\n", temp, a, b, b);
			}
			break;
		}
		case BUILTIN_ABS:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			Type *flat_ret = return_type ? type_flatten(return_type) : NULL;
			if (c_type_is_vec_or_arr(flat_ret))
			{
				Type *lane_t     = c_safe_type_lower(flat_ret->array.base);
				const char *lane = type_is_float(lane_t) ? c_half_from_f64_str(lane_t, str_printf("__builtin_fabs(%s)", c_half_to_f64_str(lane_t, "$0")))
				                   : str_printf("(%s ? %s : $0)", c_binary_str(BINARYOP_LT, lane_t, "$0", c_int_value_str(c, lane_t, 0)), c_int_neg_str(lane_t, "$0"));
				c_emit_lanewise(c, temp, return_type, lane, c_args, 1);
			}
			else
			{
				c_value_rvalue(c, &c_args[0]);
				if (type_is_float(return_type))
				{
					const char *x = c_half_to_f64_str(return_type, str_printf("___var_%d", c_args[0].var));
					PRINTF("%s ___var_%d = %s;\n", tn, temp, c_half_from_f64_str(return_type, str_printf("__builtin_fabs(%s)", x)));
				}
				else
				{
					const char *x = str_printf("___var_%d", c_args[0].var);
					PRINTF("%s ___var_%d = (%s ? %s : %s);\n", tn, temp, c_binary_str(BINARYOP_LT, return_type, x, c_int_value_str(c, return_type, 0)),
					       c_int_neg_str(return_type, x), x);
				}
			}
			break;
		}
		case BUILTIN_EXPECT:
		case BUILTIN_EXPECT_WITH_PROBABILITY:
			// The probability is a hint only.
			c_value_rvalue(c, &c_args[0]);
			c_value_rvalue(c, &c_args[1]);
			if (c_type_is_int128(return_type))
			{
				// __builtin_expect takes a long.
				PRINTF("%s ___var_%d = ___var_%d;\n", c_type_name(c, return_type), c_emit_temp_var(c, value, return_type), c_args[0].var);
				break;
			}
			PRINTF("%s ___var_%d = __builtin_expect(___var_%d, ___var_%d);\n", c_type_name(c, return_type), c_emit_temp_var(c, value, return_type), c_args[0].var, c_args[1].var);
			break;
		case BUILTIN_PREFETCH:
			PRINTF("__builtin_prefetch((void*)___var_%d);\n", c_args[0].var);
			c_value_set_void(value);
			break;
		case BUILTIN_FRAMEADDRESS:
			PRINTF("%s ___var_%d = __builtin_frame_address(0);\n", c_type_name(c, return_type), c_emit_temp_var(c, value, return_type));
			break;
		case BUILTIN_RETURNADDRESS:
			PRINTF("%s ___var_%d = __builtin_return_address(0);\n", c_type_name(c, return_type), c_emit_temp_var(c, value, return_type));
			break;
		case BUILTIN_VOLATILE_LOAD:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			PRINTF("%s ___var_%d = *(volatile %s*)___var_%d;\n", tn, temp, tn, c_args[0].var);
			break;
		}
		case BUILTIN_VOLATILE_STORE:
		{
			c_value_rvalue(c, &c_args[1]);
			Type *vt = c_expr_type(args[1]);
			PRINTF("*(volatile %s*)___var_%d = ___var_%d;\n", c_type_name(c, vt), c_args[0].var, c_args[1].var);
			c_value_set_void(value);
			break;
		}
		case BUILTIN_UNALIGNED_LOAD:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			PRINTF("%s ___var_%d;\n", tn, temp);
			PRINTF("__c3_memcpy(&___var_%d, (void*)___var_%d, sizeof(%s));\n", temp, c_args[0].var, tn);
			break;
		}
		case BUILTIN_UNALIGNED_STORE:
		{
			Type *vt            = c_expr_type(args[1]);
			const char *src_ref = (c_args[1].kind == CV_ADDRESS) ? "(void*)" : "&";
			PRINTF("__c3_memcpy((void*)___var_%d, %s___var_%d, sizeof(%s));\n", c_args[0].var, src_ref, c_args[1].var, c_type_name(c, vt));
			c_value_set_void(value);
			break;
		}
		case BUILTIN_ATOMIC_LOAD:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			if (type_is_float(return_type))
			{
				const char *u_int = c_float_bits_type(c, return_type);
				PRINTF("%s ___var_%d;\n", tn, temp);
				PRINT("{\n");
				PRINTF("\t%s _raw = __atomic_load_n((%s*)___var_%d, __ATOMIC_SEQ_CST);\n", u_int, u_int, c_args[0].var);
				PRINTF("\t__c3_memcpy(&___var_%d, &_raw, sizeof(%s));\n", temp, tn);
				PRINT("}\n");
			}
			else if (return_type->type_kind == TYPE_BOOL)
			{
				PRINTF("bool ___var_%d = (bool)__atomic_load_n((uint8_t*)___var_%d, __ATOMIC_SEQ_CST);\n", temp, c_args[0].var);
			}
			else
			{
				PRINTF("%s ___var_%d = (%s)__atomic_load_n((%s*)___var_%d, __ATOMIC_SEQ_CST);\n", tn, temp, tn, tn, c_args[0].var);
			}
			break;
		}
		case BUILTIN_ATOMIC_STORE:
		{
			c_value_rvalue(c, &c_args[1]);
			Type *vt = c_expr_type(args[1]);
			if (type_is_float(vt))
			{
				const char *u_int = c_float_bits_type(c, vt);
				PRINT("{\n");
				PRINTF("\t%s _raw;\n", u_int);
				PRINTF("\t__c3_memcpy(&_raw, &___var_%d, sizeof(%s));\n", c_args[1].var, u_int);
				PRINTF("\t__atomic_store_n((%s*)___var_%d, _raw, __ATOMIC_SEQ_CST);\n", u_int, c_args[0].var);
				PRINT("}\n");
			}
			else if (vt->type_kind == TYPE_BOOL)
			{
				PRINTF("__atomic_store_n((uint8_t*)___var_%d, (uint8_t)___var_%d, __ATOMIC_SEQ_CST);\n", c_args[0].var, c_args[1].var);
			}
			else
			{
				PRINTF("__atomic_store_n((%s*)___var_%d, ___var_%d, __ATOMIC_SEQ_CST);\n", c_type_name(c, vt), c_args[0].var, c_args[1].var);
			}
			c_value_set_void(value);
			break;
		}
		case BUILTIN_ATOMIC_FETCH_ADD:
		case BUILTIN_ATOMIC_FETCH_SUB:
		case BUILTIN_ATOMIC_FETCH_AND:
		case BUILTIN_ATOMIC_FETCH_OR:
		case BUILTIN_ATOMIC_FETCH_XOR:
		case BUILTIN_ATOMIC_FETCH_NAND:
		case BUILTIN_ATOMIC_FETCH_EXCHANGE:
		{
			int temp          = c_emit_temp_var(c, value, return_type);
			const char *tn    = c_type_name(c, return_type);
			const char *aname = (builtin == BUILTIN_ATOMIC_FETCH_SUB) ? "__atomic_fetch_sub" : (builtin == BUILTIN_ATOMIC_FETCH_AND)    ? "__atomic_fetch_and"
			                                                                               : (builtin == BUILTIN_ATOMIC_FETCH_OR)       ? "__atomic_fetch_or"
			                                                                               : (builtin == BUILTIN_ATOMIC_FETCH_XOR)      ? "__atomic_fetch_xor"
			                                                                               : (builtin == BUILTIN_ATOMIC_FETCH_NAND)     ? "__atomic_fetch_nand"
			                                                                               : (builtin == BUILTIN_ATOMIC_FETCH_EXCHANGE) ? "__atomic_exchange_n"
			                                                                                                                            : "__atomic_fetch_add";
			c_value_rvalue(c, &c_args[1]);
			if (type_is_float(return_type) && (builtin == BUILTIN_ATOMIC_FETCH_ADD || builtin == BUILTIN_ATOMIC_FETCH_SUB))
			{
				BinaryOp op = builtin == BUILTIN_ATOMIC_FETCH_SUB ? BINARYOP_SUB : BINARYOP_ADD;
				c_emit_atomic_float_cas(c, temp, tn, return_type, c_args[0].var, c_args[1].var, op);
			}
			else if (return_type->type_kind == TYPE_BOOL)
			{
				PRINTF("bool ___var_%d = (bool)%s((uint8_t*)___var_%d, (uint8_t)___var_%d, __ATOMIC_SEQ_CST);\n",
				       temp, aname, c_args[0].var, c_args[1].var);
			}
			else
			{
				PRINTF("%s ___var_%d = (%s)%s((%s*)___var_%d, ___var_%d, __ATOMIC_SEQ_CST);\n", tn, temp, tn, aname, tn, c_args[0].var, c_args[1].var);
			}
			break;
		}
		case BUILTIN_ATOMIC_FETCH_MAX:
		case BUILTIN_ATOMIC_FETCH_MIN:
		{
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			const char *op = (builtin == BUILTIN_ATOMIC_FETCH_MIN) ? "<" : ">";
			c_value_rvalue(c, &c_args[1]);
			if (type_is_float(return_type))
			{
				c_emit_atomic_float_cas(c, temp, tn, return_type, c_args[0].var, c_args[1].var, builtin == BUILTIN_ATOMIC_FETCH_MIN ? BINARYOP_LT : BINARYOP_GT);
			}
			else
			{
				bool is_bool       = (return_type->type_kind == TYPE_BOOL);
				const char *c_type = is_bool ? "uint8_t" : tn;
				const char *c_cast = is_bool ? "(uint8_t)" : "";
				PRINTF("%s ___var_%d;\n", tn, temp);
				PRINT("{\n");
				PRINTF("\t%s _old = *(volatile %s*)___var_%d;\n", c_type, c_type, c_args[0].var);
				PRINTF("\t%s _new;\n", c_type);
				PRINTF("\tdo {\n");
				PRINTF("\t\t_new = (_old %s %s___var_%d) ? _old : %s___var_%d;\n", op, c_cast, c_args[1].var, c_cast, c_args[1].var);
				PRINTF("\t} while (!__atomic_compare_exchange_n((%s*)___var_%d, &_old, _new, 1, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST));\n", c_type, c_args[0].var);
				PRINTF("\t___var_%d = %s_old;\n", temp, is_bool ? "(bool)" : "");
				PRINT("}\n");
			}
			break;
		}
		case BUILTIN_COMPARE_EXCHANGE:
		{
			c_value_rvalue(c, &c_args[1]);
			c_value_rvalue(c, &c_args[2]);
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			if (type_is_float(return_type))
			{
				const char *u_int = c_float_bits_type(c, return_type);
				PRINTF("%s ___var_%d;\n", tn, temp);
				PRINT("{\n");
				PRINTF("\t%s _exp, _des;\n", u_int);
				PRINTF("\t__c3_memcpy(&_exp, &___var_%d, sizeof(%s));\n", c_args[1].var, u_int);
				PRINTF("\t__c3_memcpy(&_des, &___var_%d, sizeof(%s));\n", c_args[2].var, u_int);
				PRINTF("\t__atomic_compare_exchange_n((%s*)___var_%d, &_exp, _des, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n", u_int, c_args[0].var);
				PRINTF("\t__c3_memcpy(&___var_%d, &_exp, sizeof(%s));\n", temp, tn);
				PRINT("}\n");
			}
			else if (return_type->type_kind == TYPE_BOOL)
			{
				PRINTF("uint8_t ___var_%d_expected = (uint8_t)___var_%d;\n", temp, c_args[1].var);
				PRINTF("__atomic_compare_exchange_n((uint8_t*)___var_%d, &___var_%d_expected, (uint8_t)___var_%d, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n",
				       c_args[0].var, temp, c_args[2].var);
				PRINTF("bool ___var_%d = (bool)___var_%d_expected;\n", temp, temp);
			}
			else
			{
				PRINTF("%s ___var_%d_expected = ___var_%d;\n", tn, temp, c_args[1].var);
				PRINTF("__atomic_compare_exchange_n((%s*)___var_%d, &___var_%d_expected, ___var_%d, false, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n",
				       tn, c_args[0].var, temp, c_args[2].var);
				PRINTF("%s ___var_%d = ___var_%d_expected;\n", tn, temp, temp);
			}
			break;
		}
		case BUILTIN_FENCE:
			PRINT("__atomic_thread_fence(__ATOMIC_SEQ_CST);\n");
			c_value_set_void(value);
			break;
		case BUILTIN_SYSCLOCK:
			PRINTF("%s ___var_%d = __c3_sysclock();\n", c_type_name(c, return_type), c_emit_temp_var(c, value, return_type));
			break;
		case BUILTIN_REDUCE_ADD:
		case BUILTIN_REDUCE_FADD:
		case BUILTIN_REDUCE_MUL:
		case BUILTIN_REDUCE_FMUL:
		case BUILTIN_REDUCE_AND:
		case BUILTIN_REDUCE_OR:
		case BUILTIN_REDUCE_XOR:
		case BUILTIN_REDUCE_MIN:
		case BUILTIN_REDUCE_MAX:
			c_emit_builtin_reduce(c, value, return_type, builtin, c_args);
			break;
		case BUILTIN_REVERSE:
		{
			c_value_rvalue(c, &c_args[0]);
			int temp = c_emit_temp_var(c, value, return_type);
			int len  = (int)type_flatten(args[0]->type)->array.len;
			PRINTF("%s ___var_%d;\n", c_type_name(c, return_type), temp);
			for (int i = 0; i < len; i++)
			{
				PRINTF("___var_%d.ptr[%d] = ___var_%d.ptr[%d];\n", temp, i, c_args[0].var, len - i - 1);
			}
			break;
		}
		case BUILTIN_GET_ROUNDING_MODE:
			PRINTF("%s ___var_%d = __c3_get_rounding_mode();\n", c_type_name(c, return_type), c_emit_temp_var(c, value, return_type));
			break;
		case BUILTIN_SET_ROUNDING_MODE:
			c_value_rvalue(c, &c_args[0]);
			PRINTF("__c3_set_rounding_mode((int)___var_%d);\n", c_args[0].var);
			c_value_set_void(value);
			break;
		case BUILTIN_ATOMIC_FETCH_INC_WRAP:
		case BUILTIN_ATOMIC_FETCH_DEC_WRAP:
		{
			// LLVM atomicrmw uinc_wrap: old >= v ? 0 : old + 1; udec_wrap: old == 0 || old > v ? v : old - 1.
			int temp       = c_emit_temp_var(c, value, return_type);
			const char *tn = c_type_name(c, return_type);
			c_value_rvalue(c, &c_args[1]);
			int v = c_args[1].var;
			PRINTF("%s ___var_%d;\n", tn, temp);
			PRINT("{\n");
			PRINTF("\t%s _old = *(volatile %s*)___var_%d;\n", tn, tn, c_args[0].var);
			PRINTF("\t%s _new;\n", tn);
			PRINT("\tdo {\n");
			if (builtin == BUILTIN_ATOMIC_FETCH_INC_WRAP)
			{
				PRINTF("\t\t_new = _old >= ___var_%d ? (%s)0 : (%s)(_old + 1);\n", v, tn, tn);
			}
			else
			{
				PRINTF("\t\t_new = (_old == 0 || _old > ___var_%d) ? ___var_%d : (%s)(_old - 1);\n", v, v, tn);
			}
			PRINTF("\t} while (!__atomic_compare_exchange_n((%s*)___var_%d, &_old, _new, 1, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST));\n", tn, c_args[0].var);
			PRINTF("\t___var_%d = _old;\n", temp);
			PRINT("}\n");
			break;
		}
		case BUILTIN_WASM_MEMORY_SIZE:
		case BUILTIN_WASM_MEMORY_GROW:
		{
			const char *tn = c_type_name(c, return_type);
			int temp       = c_emit_temp_var(c, value, return_type);
			if (!arch_is_wasm(compiler.platform.arch))
			{
				// Like LLVM: no memory (0) and failed grow (-1) on non-wasm.
				PRINTF("%s ___var_%d = %s;\n", tn, temp, builtin == BUILTIN_WASM_MEMORY_GROW ? "-1" : "0");
				break;
			}
			// The memory index must be a constant for the C compiler, as for LLVM's immarg.
			Expr *index = args[0];
			char index_str[32];
			if (expr_is_const(index))
			{
				snprintf(index_str, sizeof(index_str), "%llu", (unsigned long long)index->const_expr.ixx.i.low);
			}
			else
			{
				c_value_rvalue(c, &c_args[0]);
				snprintf(index_str, sizeof(index_str), "___var_%d", c_args[0].var);
			}
			if (builtin == BUILTIN_WASM_MEMORY_SIZE)
			{
				PRINTF("%s ___var_%d = (%s)__builtin_wasm_memory_size(%s);\n", tn, temp, tn, index_str);
				break;
			}
			c_value_rvalue(c, &c_args[1]);
			PRINTF("%s ___var_%d = (%s)__builtin_wasm_memory_grow(%s, ___var_%d);\n", tn, temp, tn, index_str, c_args[1].var);
			break;
		}
		default:
			// Builtins folded or rewritten by sema (str_*, sprintf, rnd, widestring, veccomp*) and llrint/llround
			// (no builtin name) never reach codegen.
			UNREACHABLE_VOID
	}
	free(c_args);
}