// Copyright (c) 2019-2025 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by the GNU LGPLv3.0 license
// a copy of which can be found in the LICENSE file.
//
// This source file contains functions related to both explicit and
// implicit conversions. C3 has a fairly complex set of rules,
// which makes this code somewhat lengthy.

#include <math.h>
#include "sema_internal.h"

typedef struct // NOLINT
{
	SemaContext *context;
	Expr *expr;
	Type *from;
	Type *to_type;
	Type *to;
	ConvGroup from_group;
	ConvGroup to_group;
	bool is_binary_conversion;
} CastContext;

#define RETURN_CAST_ERROR(_node, ...) do { print_error_at((_node)->loc, __VA_ARGS__); sema_print_inline(cc->context, (_node)->loc); return false; } while (0)

static bool sema_error_const_int_out_of_range(CastContext *cc, Expr *expr, Expr *problem, Type *to_type);
static Expr *recursive_may_narrow(Expr *expr, Type *type);
static void expr_recursively_rewrite_untyped_list(Expr *expr, Type *to_type);
static void expr_rewrite_bytes_to_const_initializer(Expr *expr, Type *target_type);
static void vector_const_initializer_convert_to_type(ConstInitializer *initializer, Type *to_type);
static bool cast_is_allowed(CastContext *cc, bool is_explicit, bool is_silent);
static void cast_arr_to_vec(Expr *expr, Type *to_type);
static bool cast_if_valid(SemaContext *context, Expr *expr, Type *to_type, bool is_explicit, bool is_silent,
                          bool is_binary_conversion);
INLINE ConvGroup type_to_group(Type *type);
INLINE void cast_context_set_from(CastContext *cc, Type *new_from);
INLINE void cast_context_set_to(CastContext *cc, Type *new_to);

typedef bool(*CastRule)(CastContext *cc, bool is_explicit, bool is_silent);
typedef void(*CastFunction)(Expr *expr, Type *to_type);
extern CastFunction cast_function[CONV_LAST + 1][CONV_LAST + 1];
extern CastRule cast_rules[CONV_LAST + 1][CONV_LAST + 1];



/**
 * Try to make an implicit cast. Optional types are allowed.
 */
bool cast_implicit(SemaContext *context, Expr *expr, Type *to_type, bool is_binary)
{
	return cast_if_valid(context, expr, to_type, false, false, is_binary);
}

/**
 * Try to make an implicit cast. Optional types are allowed.
 */
bool cast_implicit_checked(SemaContext *context, Expr *expr, Type *to_type, bool is_binary, bool *failed_ref)
{
	if (failed_ref)
	{
		if (cast_if_valid(context, expr, to_type, false, true, is_binary)) return true;
		*failed_ref = true;
		return false;
	}
	return cast_if_valid(context, expr, to_type, false, false, is_binary);
}

bool cast_implicit_binary(SemaContext *context, Expr *expr, Type *to_type, bool *failed_ref)
{
	return cast_implicit_checked(context, expr, to_type, true, failed_ref);
}
/**
 * Try to make an explicit cast, Optional types are allowed.
 */
bool cast_explicit(SemaContext *context, Expr *expr, Type *to_type)
{
	return cast_if_valid(context, expr, to_type, true, false, false);
}

/**
 * Try to make an explicit cast, Optional types are allowed.
 */
bool cast_explicit_checkable(SemaContext *context, Expr *expr, Type *to_type, bool *failed_ref)
{
	if (failed_ref)
	{
		if (cast_if_valid(context, expr, to_type, true, true, false)) return true;
		*failed_ref = true;
		return false;
	}
	return cast_if_valid(context, expr, to_type, true, false, false);
}

/**
 * Try to make an explicit cast, Optional types are allowed.
 */
bool cast_explicit_silent(SemaContext *context, Expr *expr, Type *to_type)
{
	return cast_if_valid(context, expr, to_type, true, true, false);
}
/**
 * Silent implicit casting will attempt a cast, but will silently back out if it fails.
 */
bool cast_implicit_silent(SemaContext *context, Expr *expr, Type *to_type, bool is_binary_conversion)
{
	return cast_if_valid(context, expr, to_type, false, true, is_binary_conversion);
}


bool may_cast(SemaContext *context, Expr *expr, Type *to_type, bool is_explicit, bool is_silent)
{
	Type *from_type = expr->type->canonical;
	Type *to = to_type->canonical;
	CastContext cc = {
			.from_group = type_to_group(from_type),
			.from = from_type,
			.to_group = type_to_group(to),
			.to = to,
			.to_type = to_type,
			.expr = expr,
			.context = context,
	};
	return cast_is_allowed(&cc, is_explicit, is_silent);
}

static bool cast_is_allowed(CastContext *cc, bool is_explicit, bool is_silent)
{
	Type *from_type = cc->from;
	ASSERT(from_type == from_type->canonical);
	// Check simple equality.
	from_type = from_type->canonical;
	if (from_type == cc->to) return true;

	// Make sure they have the same group.
	ConvGroup from_group = cc->from_group;
	ConvGroup to_group = cc->to_group;

	CastRule rule = (from_group == CONV_NO || to_group == CONV_NO) ? NULL : cast_rules[from_group][to_group];

	// No rule => no
	if (!rule)
	{
		if (is_silent) return false;
		if (type_is_inner_type(cc->to_type))
		{
			RETURN_CAST_ERROR(cc->expr, "You cannot cast %s to the inner type %s.", type_quoted_error_string(cc->expr->type), type_quoted_error_string(cc->to_type));
		}

		Type *expr_type = type_no_optional(cc->expr->type);
		// Improve the error when incorrectly casting (char[])char*
		if (cc->to_type->type_kind == TYPE_SLICE && expr_type->type_kind == TYPE_POINTER && cc->to_type->array.base == expr_type->pointer)
		{
			RETURN_CAST_ERROR(cc->expr, "You cannot cast %s to %s. However, you may slice the pointer with an explicit length to create a slice, e.g. 'foo_ptr[:len]'.", type_quoted_error_string(cc->expr->type), type_quoted_error_string(cc->to_type));
		}
		// (int[4])*int*
		if (cc->to_type->type_kind == TYPE_ARRAY && cc->to_type->array.base == expr_type
			&& cc->expr->expr_kind == EXPR_UNARY && cc->expr->unary_expr.operator == UNARYOP_DEREF
			&& type_no_optional(cc->expr->unary_expr.expr->type)->type_kind == TYPE_POINTER && type_no_optional(cc->expr->unary_expr.expr->type)->pointer == cc->to_type->array.base)
		{
			RETURN_CAST_ERROR(cc->expr, "You cannot directly cast from a dereferenced %s to %s. "
							   "However, you can could cast the pointer to the array before doing dereference, e.g. "
							   "'*(%s*)foo'",
				type_quoted_error_string(cc->expr->unary_expr.expr->type), type_quoted_error_string(cc->to_type),
				type_to_error_string(cc->to_type));
		}
		if (cc->to_type->type_kind == TYPE_ENUM && type_is_integer(expr_type))
		{
			RETURN_CAST_ERROR(cc->expr, "It is not possible to cast %s to the enum %s, but you can use .from_ordinal() to convert it. E.g. '%s.from_ordinal(foo)'.",
				type_quoted_error_string(cc->expr->type),
				type_quoted_error_string(cc->to_type),
				type_to_error_string(cc->to_type));
		}
		RETURN_CAST_ERROR(cc->expr, "You cannot cast %s to %s.", type_quoted_error_string(cc->expr->type), type_quoted_error_string(cc->to_type));
	}

	return rule(cc, is_explicit, is_silent);
}

/**
 * Perform the cast with no additional checks. Casting from untyped not allowed.
 */
void cast_no_check(Expr *expr, Type *to_type, bool add_optional)
{
	Type *to = type_flatten(to_type);
	Type *from = type_flatten(expr->type);
	if (from == to)
	{
		expr->type = type_add_optional(to_type, add_optional);
		return;
	}
	ConvGroup to_group = type_to_group(to);
	ConvGroup from_group = type_to_group(from);
	CastFunction func = cast_function[from_group][to_group];
	if (func)
	{
		func(expr, to_type);
		expr->type = type_add_optional(expr->type, add_optional);
		return;
	}
	error_exit("Missing cast function from %s to %s\n", type_quoted_error_string(expr->type), type_quoted_error_string(to_type));
}

/**
 * Given lhs and rhs, promote to the maximum bit size, this will retain
 * signed/unsigned type of each side.
 */
void cast_to_int_to_max_bit_size(Expr *lhs, Expr *rhs, Type *left_type, Type *right_type)
{
	int bit_size_left = left_type->builtin.bitsize;
	int bit_size_right = right_type->builtin.bitsize;

	ASSERT(bit_size_left && bit_size_right);

	// Simple case they are the same size, just return.
	if (bit_size_left == bit_size_right) return;

	// Lhs is smaller than rhs, so widen it using the right type
	if (bit_size_left < bit_size_right)
	{

		Type *to = lhs->type->type_kind < TYPE_U8
		           ? type_int_signed_by_bitsize(bit_size_right)
		           : type_int_unsigned_by_bitsize(bit_size_right);
		cast_no_check(lhs, to, IS_OPTIONAL(lhs));
		return;
	}

	// Rhs is smaller, do the same thing as above but with the rhs.
	Type *to = rhs->type->type_kind < TYPE_U8
	           ? type_int_signed_by_bitsize(bit_size_left)
	           : type_int_unsigned_by_bitsize(bit_size_left);
	cast_no_check(rhs, to, IS_OPTIONAL(rhs));
}

/**
 * Perform vararg promotions typical for C style varargs:
 * 1. Widen int and bool to C int size
 * 2. Widen float and smaller to double
 * 3. Turn slices into pointers
 */
void cast_promote_vararg(Expr *arg)
{
	// Remove things like distinct, optional, enum etc.
	Type *arg_type = type_flatten(arg->type);

	// 1. Promote any integer or bool to at least CInt
	if (type_is_promotable_int_bool(arg_type))
	{
		cast_no_check(arg, type_cint, IS_OPTIONAL(arg));
		return;
	}

	// 2. Promote any float to at least double
	if (type_is_promotable_float(arg_type))
	{
		cast_no_check(arg, type_double, IS_OPTIONAL(arg));
		return;
	}

	// 3. Turn slices into pointers
	if (arg_type->type_kind == TYPE_SLICE)
	{
		cast_no_check(arg, type_get_ptr(arg_type->array.base), IS_OPTIONAL(arg));
	}

	// We convert non-simd vectors to arrays
	if (arg_type->type_kind == TYPE_VECTOR)
	{
		cast_no_check(arg, type_array_from_vector(arg_type), IS_OPTIONAL(arg));
	}

}

/**
 * General error due to casts.
 */
bool sema_error_failed_cast(SemaContext *context, Expr *expr, Type *from, Type *to)
{
	RETURN_SEMA_ERROR(expr, "The cast %s to %s is not allowed.", type_quoted_error_string(from), type_quoted_error_string(to));
}

/**
 * Create a type by inferring the length.
 */
static Type *type_infer_len_from_actual_type(Type *to_infer, Type *actual_type)
{
	// This may be called on types not inferable,
	// if so we assume the original type
	if (!type_len_is_inferred(to_infer)) return to_infer;

	// Handle int[*]? a = { ... } by stripping the optional.
	bool is_optional = type_is_optional(to_infer);

	assert((is_optional || !type_is_optional(actual_type)) && "int[*] x = { may_fail } should have been caught.");

	// Strip the optional
	if (is_optional) to_infer = to_infer->optional;

	// And from the actual type.
	actual_type = type_no_optional(actual_type);

	Type *actual = type_get_indexed_type(actual_type);
	if (!actual) return actual_type;

	// Grab the underlying indexed type,
	// because we can only have [*] [] [<*>] [<>] * here
	Type *indexed = type_get_indexed_type(to_infer);

	// We should always have indexed types.
	ASSERT(indexed);

	// The underlying type may also be inferred.
	// In this case, infer it.
	if (type_len_is_inferred(indexed))
	{
		// if we have int[*][*] => the inner is int[*], we cast it here.
		indexed = type_infer_len_from_actual_type(indexed, actual);
	}

	// Construct the real type
	switch (to_infer->type_kind)
	{
		case TYPE_POINTER:
			// The case of int[*]* x = ...
			return type_add_optional(type_get_ptr(indexed), is_optional);
		case TYPE_ARRAY:
			// The case of int[*][2] x = ...
			return type_add_optional(type_get_array(indexed, to_infer->array.len), is_optional);
		case TYPE_INFERRED_ARRAY:
			if (!type_is_arraylike(type_flatten(actual_type))) return to_infer;
			return type_add_optional(type_get_array(indexed, type_flatten(actual_type)->array.len), is_optional);
		case TYPE_INFERRED_VECTOR:
			if (!type_is_arraylike(type_flatten(actual_type))) return to_infer;
			return type_add_optional(type_get_vector(indexed, TYPE_VECTOR, type_flatten(actual_type)->array.len), is_optional);
		case TYPE_SLICE:
			return type_add_optional(type_get_slice(indexed), is_optional);
		case VECTORS:
			// The case of int[*]*[<2>] x = ...
			return type_add_optional(type_get_vector(indexed, to_infer->type_kind, to_infer->array.len), is_optional);
		default:
			UNREACHABLE
	}
}

static bool cast_if_valid(SemaContext *context, Expr *expr, Type *to_type, bool is_explicit, bool is_silent,
                          bool is_binary_conversion)
{
	if (expr->expr_kind == EXPR_OPERATOR_CHARS)
	{
		if (is_silent) return false;
		RETURN_SEMA_ERROR(expr, "Operators may not be used outside of operator attributes.");
	}
	if (expr->expr_kind == EXPR_CALL && expr->call_expr.no_return)
	{
		expr->type = to_type;
		return true;
	}
	Type *from_type = expr->type;

	if (from_type == to_type) return true;

	bool is_void_silence = type_is_void(to_type) && is_explicit;
	bool add_optional = type_is_optional(to_type) || type_is_optional(from_type);
	from_type = type_no_optional(from_type);
	to_type = type_no_optional(to_type);

	if (is_void_silence && from_type != type_untypedlist)
	{
		expr_rewrite_discard(expr);
		return true;
	}

	from_type = from_type->canonical;
	Type *to = to_type->canonical;
	CastContext cc = {
			.is_binary_conversion = is_binary_conversion,
			.from_group = type_to_group(from_type),
			.from = from_type,
			.to_group = type_to_group(to),
			.to = to,
			.to_type = to_type,
			.expr = expr,
			.context = context,
	};
	if (!sema_resolve_type_decl(context, to)) return false;
	if (!cast_is_allowed(&cc, is_explicit, is_silent))
	{
		return false;
	}

	cast_no_check(expr, to_type, add_optional);
	return true;
}

static bool may_convert_int_float(CanonicalType *from, CanonicalType *to)
{
	assert(from->canonical == from && to->canonical == to);
	if (from == to) return true;
	if (type_is_float(from))
	{
		// float16 and bfloat have the same size but neither contains the other.
		if (type_is_float(to) && type_size(from) == type_size(to)) return false;
		return type_size(from) <= type_size(to);
	}
	if (type_is_signed(from))
	{
		if (!type_is_signed(to)) return false;
		return type_size(from) <= type_size(to);
	}
	if (type_is_signed(to))
	{
		return type_size(from) < type_size(to);
	}
	return type_size(from) <= type_size(to);
}

/**
 * Check whether an expression may narrow.
 * 1. If it has an intrinsic type, then compare it against the type. If the bitwidth is smaller or same => ok
 * 2. If it is a constant, then if it fits in the type it is ok.
 * 3. If it has sub expressions, recursively check those if they affect the type.
 * 4. Widening casts are ignored, all other casts are opaque.
 */
Expr *recursive_may_narrow(Expr *expr, Type *type)
{
RETRY:
	switch (expr->expr_kind)
	{
		case EXPR_RECAST:
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_BITASSIGN:
		case EXPR_BINARY:
			switch (expr->binary_expr.operator)
			{
				case BINARYOP_ERROR:
					UNREACHABLE
				case BINARYOP_SUB:
					if (type_is_pointer_type(exprptr(expr->binary_expr.right)->type)) return expr;
					FALLTHROUGH;
				case BINARYOP_MULT:
				case BINARYOP_ADD:
				case BINARYOP_DIV:
				case BINARYOP_MOD:
				case BINARYOP_BIT_OR:
				case BINARYOP_BIT_XOR:
				case BINARYOP_BIT_AND:
				case BINARYOP_ELSE:
				{
					// *, -, +, /, %, |, ^, &, ?? -> check both sides.
					Expr *res = recursive_may_narrow(exprptr(expr->binary_expr.left), type);
					if (res) return res;
					expr = exprptr(expr->binary_expr.right);
					goto RETRY;
				}
				case BINARYOP_SHR:
				case BINARYOP_SHL:
				case BINARYOP_ASSIGN:
				case BINARYOP_ADD_ASSIGN:
				case BINARYOP_BIT_AND_ASSIGN:
				case BINARYOP_BIT_OR_ASSIGN:
				case BINARYOP_BIT_XOR_ASSIGN:
				case BINARYOP_DIV_ASSIGN:
				case BINARYOP_MOD_ASSIGN:
				case BINARYOP_MULT_ASSIGN:
				case BINARYOP_SHR_ASSIGN:
				case BINARYOP_SHL_ASSIGN:
				case BINARYOP_SUB_ASSIGN:
					// For shifts and assignment, ignore the right hand side.
					expr = exprptr(expr->binary_expr.left);
					goto RETRY;
				case BINARYOP_AND:
				case BINARYOP_OR:
				case BINARYOP_GT:
				case BINARYOP_GE:
				case BINARYOP_LT:
				case BINARYOP_LE:
				case BINARYOP_NE:
				case BINARYOP_EQ:
					return NULL;
				case BINARYOP_CT_OR:
				case BINARYOP_CT_AND:
				case BINARYOP_CT_CONCAT:
				case BINARYOP_CT_CONCAT_ASSIGN:
					// This should be folded already.
					UNREACHABLE
				case BINARYOP_VEC_GT:
				case BINARYOP_VEC_GE:
				case BINARYOP_VEC_LT:
				case BINARYOP_VEC_LE:
				case BINARYOP_VEC_NE:
				case BINARYOP_VEC_EQ:
					// Functions
					return NULL;

			}
			UNREACHABLE
		case EXPR_SLICE_LEN:
			if (type_size(type) < type_size(type_cint)) return expr;
			return NULL;
		case EXPR_BUILTIN_ACCESS:
			switch (expr->builtin_access_expr.kind)
			{
				case ACCESS_TYPEOFANYFAULT:
				case ACCESS_TYPEOFANY:
				case ACCESS_ENUMNAME:
				case ACCESS_FAULTNAME:
					// For the rest, just check size.
					goto CHECK_SIZE;
			}
			UNREACHABLE
		case EXPR_EXPRESSION_LIST:
			// Only the last expression counts for narrowing.
			// It's unclear if this can happen.
			expr = VECLAST(expr->expression_list);
			goto RETRY;
		case EXPR_TWO:
			expr = expr->two_expr.last;
			goto RETRY;
		case EXPR_TERNARY:
		{
			// In the case a ?: b -> check a and b
			// In the case a ? b : c -> check b and c
			Expr *res = recursive_may_narrow(exprptr(expr->ternary_expr.then_expr
					? expr->ternary_expr.then_expr
					: expr->ternary_expr.cond), type);
			if (res) return res;
			expr = exprptr(expr->ternary_expr.else_expr);
			goto RETRY;
		}
		case EXPR_EXT_TRUNC:
			if (may_convert_int_float(type_flatten(expr->type), type)) return NULL;
			// Otherwise just look through it.
			expr = expr->ext_trunc_expr.inner;
			goto RETRY;
		case EXPR_CAST:
			UNREACHABLE
		case EXPR_CONST:
			// For constants, just check that they will fit.
			switch (expr->const_expr.const_kind)
			{
				case CONST_ENUM:
				case CONST_INTEGER:
					if (expr_const_will_overflow(&expr->const_expr, type_flatten(type)->type_kind))
					{
						return expr;
					}
					return NULL;
				case CONST_FLOAT:
					if (!expr_const_float_fits_type(&expr->const_expr, type_flatten(type)->type_kind))
					{
						return expr;
					}
					return NULL;
				default:
					goto CHECK_SIZE;
			}
		case EXPR_POST_UNARY:
			expr = expr->unary_expr.expr;
			goto RETRY;
		case EXPR_FORCE_UNWRAP:
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_RETHROW:
			expr = expr->rethrow_expr.inner;
			goto RETRY;
		case EXPR_UNARY:
		{
			switch (expr->unary_expr.operator)
			{
				case UNARYOP_ADDR:
				case UNARYOP_TADDR:
					return expr;
				case UNARYOP_ERROR:
					UNREACHABLE;
				case UNARYOP_DEREF:
					// Check sizes.
					goto CHECK_SIZE;
				case UNARYOP_PLUS:
				case UNARYOP_NEG:
				case UNARYOP_BITNEG:
				case UNARYOP_INC:
				case UNARYOP_DEC:
					expr = expr->unary_expr.expr;
					goto RETRY;
				case UNARYOP_NOT:
					goto CHECK_SIZE;

			}
		}
		default:
			// Check type sizes
			break;
	}
CHECK_SIZE:
	if (may_convert_int_float(type_flatten(expr->type), type)) return NULL;
	return expr;
}



static bool sema_error_const_int_out_of_range(CastContext *cc, Expr *expr, Expr *problem, Type *to_type)
{
	ASSERT(expr_is_const(expr));
	if (expr->const_expr.is_character && expr->type->type_kind != TYPE_U128)
	{
		RETURN_CAST_ERROR(problem, "The unicode character U+%04x cannot fit in a %s.", (uint32_t)expr->const_expr.ixx.i.low, type_quoted_error_string(to_type));
	}
	if (expr->const_expr.const_kind == CONST_ENUM)
	{
		RETURN_CAST_ERROR(problem, "The ordinal '%d' is out of range for %s, so you need an explicit cast to truncate the value.",
				   expr->const_expr.enum_val->var.index,
				   type_quoted_error_string(to_type));
	}
	RETURN_CAST_ERROR(problem, "The value '%s' is out of range for %s, so you need an explicit cast to truncate the value.",
		expr_const_to_error_string(&expr->const_expr), type_quoted_error_string(to_type));
}



/**
 * Recursively change a const list to an initializer list.
 */
static void expr_recursively_rewrite_untyped_list(Expr *expr, Type *to_type)
{
	ASSERT_SPAN(expr, expr_is_const_untyped_list(expr));
	expr->expr_kind = EXPR_CONST;
	Expr **values = expr->const_expr.untyped_list;
	int count = vec_size(values);
	ConstInitializer **elements = NULL;
	Type *flat = type_flatten(to_type);
	bool is_slice = flat->type_kind == TYPE_SLICE;
	if (type_is_infer_type(flat))
	{
		assert(vec_size(values) > 0);
		to_type = type_from_inferred(flat, type_get_indexed_type(to_type), vec_size(values));
		flat = type_flatten(to_type);
	}
	// Handle {}
	if (!count)
	{
		if (is_slice)
		{
			expr_rewrite_const_slice(expr, to_type, NULL);
			return;
		}
		expr_rewrite_const_initializer(expr, to_type, const_init_new_zero(flat));
		return;
	}
	switch (flat->type_kind)
	{
		case VECTORS:
		{
			Type *indexed = type_get_indexed_type(to_type);
			FOREACH(Expr *, e, values)
			{
				vec_add(elements, const_init_new_value(e));
				cast_no_check(e, indexed, false);
			}
			expr_rewrite_const_initializer(expr, to_type, const_init_new_array_full(flat, elements));
			return;
		}
		case TYPE_SLICE:
		case TYPE_ARRAY:
		{
			Type *indexed = type_get_indexed_type(to_type);
			FOREACH(Expr *, e, values)
			{
				if (e->type == type_untypedlist)
				{
					expr_recursively_rewrite_untyped_list(e, indexed);
				}
				cast_no_check(e, indexed, false);
				vec_add(elements, const_init_new_value(e));
			}
			if (is_slice)
			{
				expr_rewrite_const_slice(expr, to_type, const_init_new_array_full(type_get_array(indexed, count), elements));
				return;
			}
			expr_rewrite_const_initializer(expr, to_type, const_init_new_array_full(to_type, elements));
			return;
		}
		case TYPE_STRUCT:
		case TYPE_BITSTRUCT:
			break;
		default:
			UNREACHABLE_VOID
	}
	Decl *decl = flat->decl;
	Decl **members = decl->strukt.members;

	FOREACH_IDX(idx, Expr *, e, values)
	{
		Type *type = members[idx]->type;
		if (e->type == type_untypedlist)
		{
			expr_recursively_rewrite_untyped_list(e, type);
		}
		cast_no_check(e, type, false);
	}
	expr_rewrite_const_initializer(expr, to_type, const_init_new_struct(flat, values));
}


bool cast_to_index_len(SemaContext *context, Expr *index, bool is_len)
{
	Type *type = index->type;
	type = type_no_optional(type);
	type = type_flat_distinct_enum_inline(type);
	switch (type->type_kind)
	{
		case TYPE_I8:
		case TYPE_I16:
		case TYPE_I32:
		case TYPE_I64:
			if (!sema_check_array_index(context, index, is_len)) return false;
			return cast_explicit(context, index, type_sz);
		case TYPE_U8:
		case TYPE_U16:
		case TYPE_U32:
		case TYPE_U64:
			if (!sema_check_array_index(context, index, is_len)) return false;
			if (!cast_explicit(context, index, type_usz)) return false;
			return cast_explicit(context, index, type_sz);
		case TYPE_U128:
			RETURN_SEMA_ERROR(index, "You need to explicitly cast this to a uint or ulong.");
		case TYPE_I128:
			RETURN_SEMA_ERROR(index, "You need to explicitly cast this to an int or long.");
		case TYPE_ENUM:
			return cast_explicit(context, index, type_sz);
		default:
			RETURN_SEMA_ERROR(index, "An integer value was expected here, but it is a value of type %s, which can't be implicitly converted into an integer %s.",
			                  type_quoted_error_string(index->type), is_len ? "length" : "index");
	}
}

Type *cast_numeric_arithmetic_promotion(Type *type)
{
	if (!type || type == poisoned_type) return type;
	Type *canonical = type->canonical;
	switch (canonical->type_kind)
	{
		case ALL_SIGNED_INTS:
		case ALL_UNSIGNED_INTS:
			if (canonical->builtin.bitsize < compiler.platform.width_c_int) return type_cint;
			return type;
		case TYPE_BF16:
		case TYPE_F16:
			// Promote F16 to a real type.
			return type_float;
		case TYPE_OPTIONAL:
			UNREACHABLE
		default:
			return type;
	}
}

static bool report_cast_error(CastContext *cc, bool may_cast_explicit)
{
	Expr *expr = cc->expr;
	Type *to = cc->to_type;
	if (type_is_inner_type(to))
	{
		if (may_cast_explicit)
		{
			RETURN_CAST_ERROR(expr,
			                  "Implicitly casting %s to the inner type %s is not permitted, but you may do an explicit cast by placing '($Typefrom(%s.typeid))' before the expression.",
			                  type_quoted_error_string(type_no_optional(expr->type)),
			                  type_quoted_error_string(to),
			                  type_to_error_string(type_no_optional(to)));
		}
		RETURN_CAST_ERROR(expr,
		                  "It is not possible to cast %s to the inner type %s.",
		                  type_quoted_error_string(type_no_optional(expr->type)), type_quoted_error_string(to));
	}
	Type *expr_type = type_no_optional(expr->type)->canonical;
	TypeKind type_kind = expr_type->type_kind;
	if (may_cast_explicit)
	{
		Type *typeto = type_no_optional(to);
		Type *from = type_no_optional(expr->type);
		if (type_kind == TYPE_TYPEDEF && type_no_optional(to)->canonical->type_kind == TYPE_TYPEDEF)
		{
			RETURN_CAST_ERROR(expr,
					   "Implicitly casting %s to %s is not permitted. It's possible to do an explicit cast by placing '(%s)' before the expression. However, explicit casts between distinct types are usually not intended and are not safe.",
					   type_quoted_error_string_maybe_with_path(from, typeto), // NOLINT(readability-suspicious-call-argument)
					   type_quoted_error_string_maybe_with_path(to, from),
					   type_error_string_maybe_with_path(typeto, from));

		}
		RETURN_CAST_ERROR(expr,
		           "Implicitly casting %s to %s is not permitted, but you may do an explicit cast by placing '(%s)' before the expression.",
		           type_quoted_error_string_maybe_with_path(from, typeto), // NOLINT(readability-suspicious-call-argument)
				   type_quoted_error_string_maybe_with_path(to, from),
				   type_error_string_maybe_with_path(typeto, from));
	}
	if (to->type_kind == TYPE_INTERFACE && type_kind != TYPE_POINTER)
	{
		RETURN_CAST_ERROR(expr,
		                  "You can only convert pointers to an interface like %s. "
		                  "Try passing the address of the expression instead.",
		                  type_quoted_error_string(to));
	}
	if (to->type_kind == TYPE_ANY && type_kind != TYPE_POINTER)
	{
		RETURN_CAST_ERROR(expr, "You can only convert pointers to 'any'. "
		                  "Try passing the address of the expression instead.");
	}
	// Improve the error when incorrectly casting (String)ZString
	if (to == type_string && str_eq(expr_type->name, "ZString"))
	{
		RETURN_CAST_ERROR(expr, "It is not possible to cast a ZString to a String but you can use .str_view() to do the conversion. E.g. 'my_zstring.str_view()'.");
	}
	if (type_kind == TYPE_ENUM && type_is_integer(to))
	{
		if (to == enum_inner_type(expr_type))
		{
			RETURN_CAST_ERROR(expr, "It is not possible to implicitly cast the enum %s to %s, but you can use an explicit cast or .ordinal to get the ordinal value. E.g. 'my_enum.ordinal'.",
				type_quoted_error_string(type_no_optional(expr->type)),
				type_quoted_error_string(type_no_optional(to)));
		}
		RETURN_CAST_ERROR(expr, "It is not possible to implicitly cast the enum %s to %s, but you can use an explicit cast or .ordinal to get the ordinal and cast it. E.g. '(%s)my_enum.ordinal'.",
			type_quoted_error_string(type_no_optional(expr->type)),
			type_quoted_error_string(type_no_optional(to)),
			type_to_error_string(type_no_optional(to)));
	}
	RETURN_CAST_ERROR(expr,
	                  "It is not possible to cast %s to %s.",
	                  type_quoted_error_string(type_no_optional(expr->type)), type_quoted_error_string(to));
}

INLINE bool sema_cast_error(CastContext *cc, bool may_cast_explicit, bool is_silent)
{
	if (is_silent) return false;
	report_cast_error(cc, may_cast_explicit);
	return false;
}

// RULES ----

static TypeCmpResult match_pointers(CastContext *cc, Type *to_ptr, Type *from_ptr, bool flatten)
{
	return type_is_pointer_equivalent(cc->context, to_ptr, from_ptr, flatten);
}

static bool rule_voidptr_to_any(CastContext *cc, UNUSED bool is_explicit, bool is_silent)
{
	if (expr_is_const_pointer(cc->expr) && !cc->expr->const_expr.ptr) return true;
	if (is_silent) return false;
	RETURN_CAST_ERROR(cc->expr,
	                  "Casting a 'void*' to %s is not permitted (except when the 'void*' is a constant null).",
	                  type_quoted_error_string(cc->to));
}

static bool rule_ptr_to_ptr(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (is_explicit) return true;
	switch (match_pointers(cc, cc->to, cc->from, false))
	{
		case TYPE_SAME:
			return true;
		case TYPE_ERROR:
			return false;
		case TYPE_ALIGNMENT_INCREASE:
			if (is_silent) return false;
			RETURN_CAST_ERROR(cc->expr,
			                  "Implicitly casting %s (alignment %d) to %s (alignment %d) is not permitted, "
							  "it would require an explicit cast. Before using an explicit cast, please make "
							  "sure you understand the ramifications as the explicit cast might crash your program if used incorrectly.",
			                  type_quoted_error_string(type_no_optional(cc->expr->type)),
			                  type_abi_alignment(type_get_indexed_type(cc->expr->type)),
							  type_quoted_error_string(cc->to),
							  type_abi_alignment(type_get_indexed_type(cc->to)));
		case TYPE_MISMATCH:
		case TYPE_SAME_INT_SIZE:
			return sema_cast_error(cc, true, is_silent);
	}
	UNREACHABLE
}


static bool rule_all_ok(CastContext *cc UNUSED, bool is_explicit UNUSED, bool silent UNUSED)
{
	return true;
}

static bool rule_int_to_ptr(CastContext *cc, bool is_explicit, bool is_silent)
{
	// Handle const:
	Expr *expr = cc->expr;
	if (sema_cast_const(expr))
	{
		if (!is_explicit) return sema_cast_error(cc, true, is_silent);

		// For if the type doesn't fit, insert an error.
		Int i = expr->const_expr.ixx;
		if (!int_fits(i, type_uptr->canonical->type_kind))
		{
			if (is_silent) return false;
			RETURN_CAST_ERROR(expr, "'%s' does not fit in a pointer.", int_to_str(i, 16, true));
		}
		return true;
	}

	// A non-constant integer must be exactly the size of a pointer.
	if (type_size(cc->from) < type_size(type_uptr))
	{
		if (is_silent) return false;
		if (is_explicit)
		{
			RETURN_CAST_ERROR(expr, "You cannot convert an integer smaller than pointer size to a pointer, "
						   "try first widening it to pointer size, for example write '(%s)(uptr)some_value' instead.", type_to_error_string(cc->to));
		}
		RETURN_CAST_ERROR(expr, "You cannot implicitly convert an integer to a pointer, you may use an explicit cast "
			"if you first widen the value to pointer size, e.g. '(%s)(uptr)some_value'.", type_to_error_string(cc->to));
	}
	if (type_size(cc->from) > type_size(type_uptr))
	{
		if (is_silent) return false;
		if (is_explicit)
		{
			RETURN_CAST_ERROR(expr, "You cannot convert an integer larger than pointer size to a pointer, "
						   "try first narrowing it to pointer size, for example write '(%s)(uptr)some_value' instead.", type_to_error_string(cc->to));
		}
		RETURN_CAST_ERROR(expr, "You cannot implicitly convert an integer to a pointer, you may use an explicit cast "
			"if you first narrow the value to pointer size, e.g. '(%s)(uptr)some_value'.", type_to_error_string(cc->to));
	}

	if (!is_explicit) return sema_cast_error(cc, true, is_silent);

	return true;
}


static bool rule_ptr_to_int(CastContext *cc, bool is_explicit, bool is_silent)
{
	bool too_small = type_size(cc->to) < type_size(type_uptr);
	if (!is_explicit) return sema_cast_error(cc, !too_small, is_silent);

	// The type must be uptr or bigger.
	if (too_small)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(cc->expr, "Casting %s to %s is not allowed because '%s' is smaller than a pointer. "
		                            "Use (%s)(iptr) if you want this lossy cast.",
		                  type_quoted_error_string(cc->expr->type), type_quoted_error_string(cc->to_type),
		                  type_to_error_string(cc->to_type), type_to_error_string(cc->to_type));
	}
	return true;
}

static bool rule_arrptr_to_slice(CastContext *cc, bool is_explicit, bool is_silent)
{
	Type *slice_base = cc->to->array.base;
	Type *from_base = cc->from->pointer->array.base;

	// int[<2>]*, int[2]*
	if (is_explicit)
	{
		slice_base = type_flatten(slice_base);
		from_base = type_flatten(from_base);
	}
	// Same base type? E.g. int[2]* -> int[], then we're done.
	if (from_base == slice_base)
	{
		return true;
	}

	if (slice_base->type_kind == TYPE_POINTER && from_base->type_kind == TYPE_POINTER)
	{
		switch (match_pointers(cc, slice_base, from_base, is_explicit))
		{
			case TYPE_SAME:
				return true;
			case TYPE_SAME_INT_SIZE:
				if (is_explicit) return true;
				break;
			case TYPE_ALIGNMENT_INCREASE:
				if (is_explicit) return true;
				if (is_silent) return false;
				RETURN_CAST_ERROR(cc->expr,
				  "Implicitly casting %s (with element alignment %d) to %s (element alignment %d) is not permitted – "
				  "it would require an explicit cast. Before using an explicit cast, please make "
				  "sure you understand the ramifications as the explicit cast might crash your program if used incorrectly.",
				  type_quoted_error_string(type_no_optional(cc->expr->type)),
				  type_abi_alignment(type_get_indexed_type(from_base)),
				  type_quoted_error_string(cc->to),
				  type_abi_alignment(type_get_indexed_type(slice_base)));
				break;
			case TYPE_ERROR:
				return false;
			case TYPE_MISMATCH:
				break;
			default:
				UNREACHABLE
		}
	}
	bool may_explicit = !is_silent && rule_arrptr_to_slice(cc, true, true);
	return sema_cast_error(cc, may_explicit, is_silent);
}

static bool rule_ulist_to_struct(CastContext *cc, UNUSED bool is_explicit, bool is_silent)
{
	ASSERT_SPAN(cc->expr, expr_is_const_untyped_list(cc->expr));
	Expr **expressions = cc->expr->const_expr.untyped_list;
	int size = vec_size(expressions);
	if (!size) return true;
	Decl *strukt = cc->to->decl;
	Decl **members = strukt->strukt.members;
	if (size != vec_size(members))
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(cc->expr, "%s may only be initialized with 0 elements or %d, not %d.",
		                  type_quoted_error_string(cc->to_type),
		                  vec_size(members), size);
	}
	if (!sema_analyse_decl(cc->context, strukt)) return false;
	FOREACH_IDX(i, Expr *, expr, expressions)
	{
		if (!may_cast(cc->context, expr, members[i]->type, false, is_silent)) return false;
	}
	return true;
}

static bool rule_ulist_to_vecarr(CastContext *cc, UNUSED bool is_explicit, bool is_silent)
{
	Expr **expressions = cc->expr->const_expr.untyped_list;
	int size = vec_size(expressions);
	if (!size) return true;
	if (size != cc->to->array.len)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(cc->expr, "%s may only be initialized with 0 elements or %lld, not %d.",
			type_quoted_error_string(cc->to_type),
			(long long)cc->to->array.len, size);
	}
	Type *base = cc->to->array.base;
	FOREACH(Expr *, expr, expressions)
	{
		if (!may_cast(cc->context, expr, base, false, is_silent)) return false;
	}
	return true;
}

static bool rule_ulist_to_slice(CastContext *cc, UNUSED bool is_explicit, bool is_silent)
{
	ASSERT(expr_is_const_untyped_list(cc->expr));
	Type *base = cc->to->array.base;
	FOREACH(Expr *, expr, cc->expr->const_expr.untyped_list)
	{
		if (!may_cast(cc->context, expr, base, false, is_silent)) return false;
	}
	return true;
}

static bool rule_ulist_to_inferred(CastContext *cc, UNUSED bool is_explicit, bool is_silent)
{
	Expr **expressions = cc->expr->const_expr.untyped_list;
	int size = vec_size(expressions);
	if (!size)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(cc->expr, "This untyped list would infer to a zero elements, which is not allowed.");
	}
	Type *base = cc->to->array.base;
	bool is_infer = type_is_infer_type(base);
	ArrayIndex inferred_len = -1;
	FOREACH(Expr *, expr, expressions)
	{
		if (!may_cast(cc->context, expr, base, false, true))
		{
			if (is_silent) return false;
			RETURN_CAST_ERROR(cc->expr, "This untyped list contained an element of type %s which could not be converted to %s.",
			                  type_quoted_error_string(expr->type), type_quoted_error_string(base));
		}
		if (is_infer)
		{
			ArrayIndex len = sema_len_from_const(expr);
			if (len == 0) continue;
			if (inferred_len < 0)
			{
				inferred_len = len;
			}
			else
			{
				if (inferred_len != len)
				{
					if (is_silent) return false;
					RETURN_CAST_ERROR(cc->expr, "This untyped list contains elements that have different lengths, so it is not possible to infer the length for %s.",
						type_quoted_error_string(cc->to_type));
				}
			}
		}
	}
	if (is_infer && inferred_len < 0)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(cc->expr, "This untyped list would infer to a zero elements, which is not allowed.");
	}
	return true;
}

static bool rule_slice_to_ptr(CastContext *cc, bool is_explicit, bool is_silent)
{
	// Explicitly, like for any pointer.
	if (is_explicit) return true;
	Type *slice_base = cc->from->array.base;
	// A slice is also convertible to `Type[N]*` if it is known to be N long.
	Type *to_pointee = cc->to->pointer;
	TypeCmpResult cmp;
	if (to_pointee->type_kind == TYPE_ARRAY && to_pointee->array.len == sema_len_from_const(cc->expr))
	{
		cmp = type_array_element_is_equivalent(cc->context, to_pointee->array.base, slice_base, false);
	}
	else
	{
		cmp = match_pointers(cc, cc->to, type_get_ptr(slice_base), false);
	}
	switch (cmp)
	{
		case TYPE_SAME:
			return true;
		case TYPE_SAME_INT_SIZE:
			if (expr_is_const_string(cc->expr)) return true;
			break;
		case TYPE_ERROR:
			return false;
		case TYPE_MISMATCH:
			break;
		case TYPE_ALIGNMENT_INCREASE:
			if (is_silent) return false;
			RETURN_CAST_ERROR(cc->expr,
			  "Implicitly casting %s to %s (which has a different element alignment) is not permitted – "
			  "it would require an explicit cast. Before using an explicit cast, please make "
			  "sure you understand the ramifications as the explicit cast might crash your program if used incorrectly.",
			  type_quoted_error_string(type_no_optional(cc->expr->type)),
			  type_quoted_error_string(cc->to));
		default:
			UNREACHABLE
	}
	return sema_cast_error(cc, true, is_silent);
}

static bool rule_slice_to_slice(CastContext *cc, bool is_explicit, bool is_silent)
{
	Type *from_type = cc->from;
	Type *from_base = from_type->array.base;
	Type *array_base = cc->to->array.base;

	// Same base type? Ok
	if (from_base->canonical == array_base->canonical) return true;

	switch (type_array_element_is_equivalent(cc->context, array_base, from_base, is_explicit))
	{
		case TYPE_ERROR:
			return false;
		case TYPE_SAME_INT_SIZE:
			// Signed <-> unsigned needs an explicit cast, as it does for `int` -> `uint` and `int*` -> `uint*`.
			// A constant string or bytes is text, which may be stored in any one byte integer.
			if (is_explicit || expr_is_const_string(cc->expr) || expr_is_const_bytes(cc->expr)) return true;
			FALLTHROUGH;
		case TYPE_MISMATCH:
		case TYPE_ALIGNMENT_INCREASE:
			if (is_silent) return false;
			return sema_cast_error(cc, is_explicit ? false : rule_slice_to_slice(cc, true, true), is_silent);
		case TYPE_SAME:
			return true;
	}
	UNREACHABLE
}


static bool rule_arr_to_arr(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (!rule_slice_to_slice(cc, is_explicit, is_silent)) return false;
	if (type_flatten(cc->to)->array.len != type_flatten(cc->from)->array.len)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(cc->expr, "Arrays of different lengths may not be converted.");
	}
	return true;
}

static bool rule_arr_to_vec(CastContext *cc, bool is_explicit, bool is_silent)
{
	ArrayIndex len = cc->from->array.len;
	if (len != cc->to->array.len) return sema_cast_error(cc, false, is_silent);
	Type *base = cc->from->array.base;
	switch (type_to_group(type_flatten(base)))
	{
		case CONV_BOOL:
		case CONV_INT:
		case CONV_FLOAT:
		case CONV_POINTER:
		case CONV_ENUM:
		case CONV_TYPEID:
		case CONV_ANYFAULT:
		case CONV_VOIDPTR:
		case CONV_VAPTR:
			break;
		default:
			return sema_cast_error(cc, false, is_silent);
	}
	cast_context_set_from(cc, type_get_vector(base, cc->to->type_kind, len));
	return cast_is_allowed(cc, is_explicit, is_silent);
}

static bool rule_vec_to_arr(CastContext *cc, bool is_explicit, bool is_silent)
{
	ArrayIndex len = cc->from->array.len;
	if (len != cc->to->array.len) return sema_cast_error(cc, false, is_silent);
	Type *base = cc->from->array.base;
	cast_context_set_from(cc, type_get_array(base, len));
	return cast_is_allowed(cc, is_explicit, is_silent);
}

static bool rule_vecarr_to_slice(CastContext *cc, bool is_explicit, bool is_silent)
{
	Expr *expr = cc->expr;
	if (expr_is_const(expr))
	{
		cast_context_set_to(cc, type_get_inferred_array(type_get_indexed_type(cc->to_type)));
		return cast_is_allowed(cc, is_explicit, is_silent);
	}
	if (is_silent) return false;
	RETURN_CAST_ERROR(expr, "Conversions from arrays or vectors to slices are only permitted on constant arrays, use `&arr` or `arr[..]` instead.");
}

static bool rule_slice_to_vecarr(CastContext *cc, bool is_explicit, bool is_silent)
{
	Expr *expr = cc->expr;
	ArrayIndex size = sema_len_from_const(expr);
	if (size < 0)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(expr, "Conversions from slices to arrays or vectors are only permitted on constant slices.");
	}
	Type *base = cc->from->array.base;
	// A constant string or bytes is zero extended to fit a longer array.
	if (cc->to_group == CONV_ARRAY && (expr_is_const_string(expr) || expr_is_const_bytes(expr)))
	{
		if ((ArrayIndex)cc->to->array.len > size) size = (ArrayIndex)cc->to->array.len;
	}
	// Check before creating the type, a zero length array is not a valid type.
	if (size == 0)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(expr, "Zero sized slices can't be converted to arrays or vectors.");
	}
	if (cc->to_group == CONV_ARRAY)
	{
		cast_context_set_from(cc, type_get_array(base, size));
	}
	else
	{
		if (!type_is_valid_for_vector(base))
		{
			return report_cast_error(cc, false);
		}
		cast_context_set_from(cc, type_get_vector(cc->from->array.base, cc->to->type_kind, size));
	}
	return cast_is_allowed(cc, is_explicit, is_silent);
}

static bool rule_slice_to_infer(CastContext *cc, bool is_explicit, bool is_silent)
{
	Expr *expr = cc->expr;
	// 1. We might infer something above.
	if (cc->to->type_kind == TYPE_SLICE)
	{
		cast_context_set_from(cc, cc->from->array.base);
		cast_context_set_to(cc, cc->to->array.base);
		return cast_is_allowed(cc, is_explicit, is_silent);
	}
	// 2. Otherwise there is a vector matching.
	ArrayIndex size = sema_len_from_const(expr);
	if (size < 0)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(expr, "Conversions from slices to arrays or vectors are only permitted on constant slices.");
	}
	if (size == 0)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(expr, "Zero sized slices can't be converted to arrays or vectors.");
	}
	cast_context_set_from(cc, type_get_array(cc->from->array.base, size));
	return cast_is_allowed(cc, is_explicit, is_silent);
}

static bool rule_vecarr_to_infer(CastContext *cc, bool is_explicit, bool is_silent)
{
	Type *new_type = type_infer_len_from_actual_type(cc->to, cc->from);
	if (type_is_inferred(new_type))
	{
		return sema_cast_error(cc, false, is_silent);
	}
	cast_context_set_to(cc, new_type);
	return cast_is_allowed(cc, is_explicit, is_silent);
}

static inline BoolErr type_implements_interface_ignore_substruct(CastContext *cc, Decl *decl, Type *interface)
{
	FOREACH(TypeInfo *, interface_type, decl->interfaces)
	{
		if (!sema_resolve_type_info(cc->context, interface_type, RESOLVE_TYPE_DEFAULT)) return BOOL_ERR;
		// The interface may have been named through an alias.
		Type *implemented = interface_type->type->canonical;
		if (implemented == interface) return BOOL_TRUE;
		BoolErr res = type_implements_interface_ignore_substruct(cc, implemented->decl, interface);
		if (res != BOOL_FALSE) return res;
	}

	return BOOL_FALSE;
}
static inline bool type_implements_interface(CastContext *cc, Decl *decl, Type *interface)
{
RETRY:;
	BoolErr result = type_implements_interface_ignore_substruct(cc, decl, interface);
	if (result != BOOL_FALSE) return result == BOOL_TRUE;
	if (!decl->is_substruct) return false;
	Type *inner;
	switch (decl->decl_kind)
	{
		case DECL_TYPEDEF:
			inner = decl->distinct->type->canonical;
			break;
		case DECL_STRUCT:
			inner = decl->strukt.members[0]->type->canonical;
			break;
		case DECL_CONSTSET:
			// Could be made to work.
			return false;
		default:
			UNREACHABLE
	}
	if (!type_may_implement_interface(inner)) return false;
	decl = inner->decl;
	goto RETRY;
}
static bool rule_ptr_to_interface(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (is_explicit) return true;

	Type *pointee = cc->from->pointer;
	if (type_may_implement_interface(pointee))
	{
		Type *interface = cc->to;
		if (type_implements_interface(cc, pointee->decl, interface)) return true;
	}
	if (is_silent) return false;
	RETURN_CAST_ERROR(cc->expr, "%s cannot be implicitly cast to %s, but you can use an explicit "
					  "cast to (unsafely) assume the interface is implemented.",
	                  type_quoted_error_string(cc->expr->type), type_quoted_error_string(cc->to_type));
}

static bool is_parent_interface(Type *from_interface, Type *to_interface)
{
	FOREACH(TypeInfo *, parent, from_interface->decl->interfaces)
	{
		Type *parent_type = parent->type->canonical;
		if (parent_type == to_interface) return true;
		if (is_parent_interface(parent_type, to_interface)) return true;
	}
	return false;
}

static bool rule_interface_to_interface(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (is_explicit) return true;

	Type *from_interface = cc->from;
	Type *interface = cc->to->canonical;
	if (!sema_resolve_type_decl(cc->context, from_interface)) return false;
	if (is_parent_interface(from_interface, interface)) return true;
	if (is_silent) return false;
	RETURN_CAST_ERROR(cc->expr, "%s is not a parent interface of %s, but you can insert an explicit cast '(%s)value' to enforce the (unsafe) conversion.",
	                  type_quoted_error_string(cc->to), type_quoted_error_string(from_interface),
	                  type_to_error_string(cc->to_type));
}

static bool rule_ptr_to_infer(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (cc->to->type_kind != TYPE_POINTER) return sema_cast_error(cc, false, is_silent);

	Type *new_type = type_infer_len_from_actual_type(cc->to, cc->from);

	if (type_to_group(new_type) == CONV_INFERRED)
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(cc->expr, "This expression, of type %s, cannot be used to infer the length of %s.", type_quoted_error_string(cc->from), type_quoted_error_string(cc->to));
	}
	cast_context_set_to(cc, new_type->pointer->canonical);
	cast_context_set_from(cc, cc->from->pointer);
	return cast_is_allowed(cc, is_explicit, is_silent);
}

static bool rule_explicit_ok(CastContext *cc, bool is_explicit, bool silent)
{
	if (is_explicit) return true;
	if (!silent)
	{
		RETURN_CAST_ERROR(cc->expr, "%s cannot implicitly be converted to %s, but you may use a cast.", type_quoted_error_string(cc->expr->type), type_quoted_error_string(cc->to_type));
	}
	return false;
}


static bool rule_int_to_float(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (is_explicit) return true;

	Expr *expr = cc->expr;

	if (!expr_is_simple(expr, true))
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(expr, "This conversion requires an explicit cast to %s, because the widening of the expression may be done in more than one way.",
		           type_quoted_error_string(cc->to_type));
	}
	return true;
}

// A constant float is truncated towards zero, so it fits if the truncated value is in the range of the integer.
static bool const_float_fits_int(Real d, Type *int_type)
{
	if (isnan(d)) return false;
	d = trunc(d);
	int bits = (int)type_bit_size(int_type);
	if (type_is_signed(int_type)) return d >= -ldexp(1, bits - 1) && d < ldexp(1, bits - 1);
	return d >= 0 && d < ldexp(1, bits);
}

static bool rule_float_to_int(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (!is_explicit) return rule_explicit_ok(cc, false, is_silent);
	Expr *expr = cc->expr;
	if (!sema_cast_const(expr) || !expr_is_const_float(expr)) return true;
	if (const_float_fits_int(expr->const_expr.fxx.f, cc->to)) return true;
	if (is_silent) return false;
	RETURN_CAST_ERROR(expr, "The value '%s' is out of range for %s.",
	                  expr_const_to_error_string(&expr->const_expr), type_quoted_error_string(cc->to_type));
}

// Find the constant in a float vector (or array) that does not fit the integer type, if any.
static Expr *const_float_vector_problem(ConstInitializer *init, Type *int_type)
{
	switch (init->kind)
	{
		case CONST_INIT_ZERO:
			return NULL;
		case CONST_INIT_VALUE:
			if (!expr_is_const_float(init->init_value)) return NULL;
			return const_float_fits_int(init->init_value->const_expr.fxx.f, int_type) ? NULL : init->init_value;
		case CONST_INIT_ARRAY:
		{
			FOREACH(ConstInitializer *, element, init->init_array.elements)
			{
				Expr *problem = const_float_vector_problem(element, int_type);
				if (problem) return problem;
			}
			return NULL;
		}
		case CONST_INIT_ARRAY_FULL:
		{
			FOREACH(ConstInitializer *, element, init->init_array_full)
			{
				Expr *problem = const_float_vector_problem(element, int_type);
				if (problem) return problem;
			}
			return NULL;
		}
		case CONST_INIT_ARRAY_VALUE:
			return const_float_vector_problem(init->init_array_value.element, int_type);
		case CONST_INIT_STRUCT:
		case CONST_INIT_UNION:
			UNREACHABLE
	}
	UNREACHABLE
}

INLINE bool expr_is_pointer_diff(Expr *expr)
{
	if (expr->type != type_sz) return false;
	if (expr->expr_kind != EXPR_BINARY) return false;
	if (expr->binary_expr.operator != BINARYOP_SUB) return false;
	return type_is_pointer(exprptr(expr->binary_expr.left)->type) && type_is_pointer(exprptr(expr->binary_expr.right)->type);
}

static bool rule_widen_narrow(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (is_explicit) return true;

	ByteSize to_size = type_size(cc->to);
	ByteSize from_size = type_size(cc->from);

	Expr *expr = cc->expr;
	bool is_const = sema_cast_const(expr) && expr_is_const_number(expr);

	// If widening, require simple.
	if (to_size > from_size)
	{
		if (expr_is_simple(cc->expr, type_is_float(cc->to)))
		{
			// Do we have an unsigned <-> signed conversion and it's not constant?
			if (type_is_integer(cc->to) && type_is_integer(cc->from) && type_is_signed(cc->from) && type_is_unsigned(cc->to))
			{
				if (!is_const) return sema_cast_error(cc, true, is_silent);
				if (int_is_neg(cc->expr->const_expr.ixx))
				{
					if (is_silent) return false;
					RETURN_CAST_ERROR(expr, "The value '%s' is out of range for %s, so an explicit cast is needed.", expr_const_to_error_string(&expr->const_expr),
						type_quoted_error_string(cc->to_type));
				}
			}
			return true;
		}

		if (is_silent) return false;
		RETURN_CAST_ERROR(expr, "This conversion requires an explicit cast to %s, because the widening of the expression may be done in more than one way.",
							  type_quoted_error_string(cc->to_type));
	}

	// If const, check in range.
	if (is_const && expr_const_will_overflow(&expr->const_expr, cc->to->type_kind))
	{
		if (!is_silent)
		{
			if (cc->to_group != CONV_INT)
			{
				RETURN_CAST_ERROR(expr, "The value '%s' is out of range for %s, so you need an explicit cast to truncate the value.", expr_const_to_error_string(&expr->const_expr),
				                  type_quoted_error_string(cc->to_type));
			}
			sema_error_const_int_out_of_range(cc, expr, expr, cc->to_type);
		}
		return false;
	}

	// Check if narrowing works
	Expr *problem = recursive_may_narrow(expr, cc->to);
	if (problem)
	{
		if (is_silent) return false;
		// &x - &y might something they attempt to narrow. That's not allowed.
		if (problem->expr_kind == EXPR_BINARY
			&& problem->binary_expr.operator == BINARYOP_SUB
			&& type_is_pointer_type(exprptr(problem->binary_expr.right)->type))
		{
			RETURN_CAST_ERROR(expr, "A pointer diff cannot implicitly be cast to %s, but you may use an explicit cast.", type_quoted_error_string(cc->to_type));
		}
		// If it's an integer that's the problem, zoom in on that one.
		if (type_is_integer(type_flatten(problem->type))) expr = problem;
		// Otherwise require a cast.
		if (expr_is_const_number(expr))
		{
			RETURN_CAST_ERROR(expr, "The value of the expression (%s) is out of range and cannot implicitly be narrowed to %s, but you may use a cast.",
				expr_const_to_error_string(&expr->const_expr),
				type_quoted_error_string(cc->to_type));
		}
		if (expr_is_pointer_diff(expr))
		{
			RETURN_CAST_ERROR(expr, "A pointer diff has the type %s which cannot implicitly be narrowed to %s. You can use an explicit cast if you know the conversion is safe.",
					   type_quoted_error_string(expr->type), type_quoted_error_string(cc->to_type));
		}

		RETURN_CAST_ERROR(expr, "%s cannot implicitly be narrowed to %s, but you may use a cast.",
		           type_quoted_error_string(expr->type), type_quoted_error_string(cc->to_type));
	}
	return true;
}

static bool rule_not_applicable(UNUSED CastContext *cc, UNUSED bool is_explicit, UNUSED bool is_silent)
{
	UNREACHABLE
}

static bool rule_from_explicit_flattened(CastContext *cc, bool is_silent)
{
	CastContext original_cc = *cc;
	bool to_any_or_interface = cc->to_group == CONV_ANY || cc->to_group == CONV_INTERFACE;
	// Look through one level at a time, the closest first, and use the first one that converts.
	// The attempts are silent: the error is only reported once, below.
	Type *flat = cc->from;
	while (1)
	{
		Type *old = flat;
		flat = type_flatten_once(old);
		if (flat == old) break;
		// A distinct type is not the pointer it wraps, unless it is inline. Without inline we may only look
		// through it to an `any` or an interface: `(any)&p` is probably what was meant for a pointer.
		if (to_any_or_interface && flat->type_kind != TYPE_ANY && flat->type_kind != TYPE_INTERFACE && !type_has_inline(old)) break;
		cast_context_set_from(cc, flat);
		if (cast_is_allowed(cc, true, true)) return true;
		*cc = original_cc;
	}
	// Nothing converted. Report the error for the fully flattened type, which has the specific error.
	flat = type_flatten(original_cc.from);
	if (to_any_or_interface && flat->type_kind != TYPE_ANY && flat->type_kind != TYPE_INTERFACE)
	{
		return sema_cast_error(cc, false, is_silent);
	}
	cast_context_set_from(cc, flat);
	return cast_is_allowed(cc, true, is_silent);
}

static bool rule_from_distinct(CastContext *cc, bool is_explicit, bool is_silent)
{
	Type *from_type = cc->from;
	ASSERT(from_type == from_type->canonical);

	// Explicit just flattens and tries again.
	if (is_explicit)
	{
		return rule_from_explicit_flattened(cc, is_silent);
	}
	// No inline? Then it's an error.
	if (!type_has_inline(from_type))
	{
		return sema_cast_error(cc, rule_from_distinct(cc, true, true), is_silent);
	}
	// Try the types we inline one at a time, the closest first, so an inline type converts to any
	// of the types it inlines. The attempts are silent: the error is only reported once, below.
	CastContext original_cc = *cc;
	while (type_has_inline(from_type))
	{
		from_type = type_inline(from_type);
		cast_context_set_from(cc, from_type);
		if (cast_is_allowed(cc, false, true)) return true;
		*cc = original_cc;
	}
	// None converted. Report the error for the innermost type, which has the specific error.
	if (is_silent) return false;
	cast_context_set_from(cc, from_type);
	return cast_is_allowed(cc, false, false);
}

static bool rule_to_distinct(CastContext *cc, bool is_explicit, bool is_silent)
{
	Type *from_type = cc->from;
	ASSERT(from_type == from_type->canonical);
	Type *flat = type_flatten(cc->to);
	ConvGroup flat_group = type_to_group(flat);
	Expr *expr = cc->expr;
	bool is_const = sema_cast_const(expr);
	// Allow DistinctFooFn a = &myfunc;
	if (!is_const && from_type->type_kind == TYPE_FUNC_PTR
		&& expr->expr_kind == EXPR_UNARY && expr->unary_expr.operator == UNARYOP_ADDR
		&& expr->unary_expr.expr->expr_kind == EXPR_IDENTIFIER
		&& expr->unary_expr.expr->ident_expr->decl_kind == DECL_FUNC)
	{
		is_const = true;
	}
	if (is_const && (cc->is_binary_conversion || cc->to->decl->attr_constinit))
	{
		Type *to_type = cc->to;
		cc->to = flat;
		cc->to_group = flat_group;

		// If it's silent or explicit, just run it:
		if (is_silent || is_explicit)
		{
			if (!cast_is_allowed(cc, is_explicit, is_silent)) return false;
			if (!is_explicit && !cc->is_binary_conversion && !to_type->decl->attr_constinit && !expr_is_const_untyped_list(cc->expr))
			{
				if (compiler.build.warnings.deprecation == WARNING_ERROR)
				{
					return sema_cast_error(cc, cast_is_allowed(cc, true, true), is_silent);
				}
			}
			return true;
		}
		// Loud and implicit:
		if (cast_is_allowed(cc, false, true))
		{
			return cc->is_binary_conversion || to_type->decl->attr_constinit || expr_is_const_untyped_list(cc->expr);
		}
		return sema_cast_error(cc, cast_is_allowed(cc, true, true), is_silent);
	}

	cc->to = flat;
	cc->to_group = flat_group;
	bool may_cast = cast_is_allowed(cc, true, true);
	if (may_cast && is_explicit) return true;
	if (is_explicit && cc->to_type == type_string && cc->from->type_kind == TYPE_ARRAY && cc->from->array.base == type_char)
	{
		if (is_silent) return false;
		sema_error_at(cc->context, cc->expr->loc, "To convert a %s array to a String, you first have to take its address: '(String)&x'.", type_quoted_error_string(cc->from));
		return false;
	}
	return sema_cast_error(cc, may_cast, is_silent);
}

static bool rule_to_from_distinct(CastContext *cc, bool is_explicit, bool is_silent)
{
	// Handle the explicit case, in this case it's allowed if they cast to the same underlying type.
	if (is_explicit)
	{
		cast_context_set_from(cc, type_flatten(cc->from));
		return rule_to_distinct(cc, is_explicit, is_silent);
	}
	// The implicit case, if to is a parent of from, then it is ok.
	if (type_is_subtype(cc->to, cc->from)) return true;
	// It's not possible to inline from, so it's an error.
	if (!cc->from->decl->is_substruct)
	{
		return sema_cast_error(cc, rule_to_from_distinct(cc, true, true), is_silent);
	}
	// Let's to a flattering of the from, and see if it's allowed then.
	cast_context_set_from(cc, type_flat_distinct_inline(cc->from));
	return cast_is_allowed(cc, is_explicit, is_silent);
}

static bool rule_to_struct_to_distinct(CastContext *cc, bool is_explicit, bool is_silent)
{
	Type *from = cc->from;
	// 1. The distinct type is a subtype.
	if (type_is_subtype(cc->to, from)) return true;
	// 2. We don't check for subtype after this, just use regular "to distinct" rules.
	return rule_to_distinct(cc, is_explicit, is_silent);
}

static bool rule_struct_to_struct(CastContext *cc, UNUSED bool is_explicit, bool is_silent)
{
	Type *from = cc->from;
	// 1. The distinct type is a subtype.
	if (type_is_subtype(cc->to, from)) return true;

	return sema_cast_error(cc, false, is_silent);
}

static bool rule_vec_to_vec(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (cc->from->array.len != cc->to->array.len) return sema_cast_error(cc, false, is_silent);
	Type *from_base = cc->from->array.base;
	// A constant float vector must fit when it is cast to an integer vector.
	Type *to_base = type_flatten(cc->to->array.base);
	if (is_explicit && type_is_float(type_flatten(from_base)) && type_is_integer(to_base) && sema_cast_const(cc->expr))
	{
		ConstInitializer *init = NULL;
		if (expr_is_const_initializer(cc->expr)) init = cc->expr->const_expr.initializer;
		if (expr_is_const_slice(cc->expr)) init = cc->expr->const_expr.slice_init;
		Expr *problem = init ? const_float_vector_problem(init, to_base) : NULL;
		if (problem)
		{
			if (is_silent) return false;
			RETURN_CAST_ERROR(cc->expr, "The value '%s' is out of range for %s.",
			                  expr_const_to_error_string(&problem->const_expr), type_quoted_error_string(cc->to_type));
		}
	}
	CastContext cc_copy = *cc;
	cast_context_set_to(cc, cc->to->array.base);
	// Allow bool vectors to expand to any int.
	if (from_base == type_bool && cc->to_group == CONV_INT) return true;
	// Create a fake expression that can't be folded for some checking if the
	// the elements could be cast.
	Expr temp = { .expr_kind = EXPR_MACRO_BLOCK, .type = from_base, .loc = cc->expr->loc, .resolve_status = RESOLVE_DONE };
	cc->expr = &temp;
	cast_context_set_from(cc, from_base);
	bool success = cast_is_allowed(cc, is_explicit, true);
	if (success && is_explicit && to_base->type_kind == TYPE_ENUM && sema_cast_const(cc_copy.expr))
	{
		for (ArrayIndex i = 0; i < cc_copy.from->array.len; i++)
		{
			cc->expr = expr_from_const_expr_at_index(cc_copy.expr, i);
			if (!cast_is_allowed(cc, true, is_silent))
			{
				*cc = cc_copy;
				return false;
			}
		}
	}
	*cc = cc_copy;
	if (is_silent) return success;
	if (success) return true;
	return sema_cast_error(cc, is_explicit ? false : rule_vec_to_vec(cc, true, true), false);
}

static bool rule_expand_to_vec(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (!is_explicit && !cc->is_binary_conversion)
	{
		if (is_silent) return false;
		bool explicit_works = rule_expand_to_vec(cc, true, true);
		return sema_cast_error(cc, explicit_works, false);
	}
	cast_context_set_to(cc, cc->to->array.base);
	return cast_is_allowed(cc, is_explicit, is_silent);
}

static bool rule_int_to_bits(CastContext *cc, bool is_explicit, bool is_silent)
{
	Type *base_type = cc->to->decl->strukt.container_type->type;
	Type *from_type = cc->from;
	Expr *expr = cc->expr;
	bool success = false;
	do
	{
		if (!type_is_integer(base_type)) break;
		if (type_size(base_type) == type_size(from_type))
		{
			success = true;
			break;
		}
		if (!sema_cast_const(expr) || !expr_is_const_int(expr)) break;
		if (!int_fits(cc->expr->const_expr.ixx, base_type->canonical->type_kind))
		{
			if (is_silent) return false;
			RETURN_CAST_ERROR(expr, "The value '%s' does not fit in the container type of the bitstruct %s, which is %s.", int_to_str(cc->expr->const_expr.ixx, 10, false), type_quoted_error_string(cc->to), type_quoted_error_string(base_type));
		}
		success = true;
	} while (0);
	if (!is_explicit || !success) return sema_cast_error(cc, success, is_silent);
	return true;
}

static bool rule_int_to_enum(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (!is_explicit) return sema_cast_error(cc, true, is_silent);
	Decl *decl = cc->to->decl;
	if (sema_cast_const(cc->expr))
	{
		Int to_convert = cc->expr->const_expr.ixx;
		if (int_is_neg(to_convert))
		{
			if (is_silent) return false;
			RETURN_CAST_ERROR(cc->expr, "Casting a negative number cannot yield a valid enum.");
		}
		int max_enums = vec_size(decl->enums.values);
		Int max = { .i.low = max_enums, .type = TYPE_U32 };
		if (int_comp(to_convert, max, BINARYOP_GE))
		{
			if (is_silent) return false;
			RETURN_CAST_ERROR(cc->expr, "The value '%s' exceeds the max ordinal '%d'.", int_to_str(to_convert, 10, false), max_enums - 1);
		}
	}
	return true;
}

static bool rule_arr_to_bits(CastContext *cc, bool is_explicit, bool is_silent)
{
	Type *base_type = type_flatten(cc->to->decl->strukt.container_type->type);
	Type *from_type = type_flatten(cc->from);
	bool success = from_type == base_type;
	if (!is_explicit || !success) return sema_cast_error(cc, success, is_silent);
	return true;
}



static bool rule_enum_to_value(CastContext *cc, bool is_explicit, bool is_silent)
{
	Decl *enum_decl = cc->from->decl;

	ASSERT(enum_decl->decl_kind != DECL_CONSTSET);

	Type *inner = enum_decl->enums.type_info->type;
	if (!type_is_integer_or_bool_kind(type_flatten(cc->to)))
	{
		if (is_silent) return false;
		RETURN_CAST_ERROR(cc->expr, "An enum %s can only be cast to an int type, casting directly to %s is not valid.",
		                  type_quoted_error_string(enum_decl->type), type_quoted_error_string(cc->to_type));
	}
	if (is_explicit)
	{
		cast_context_set_from(cc, type_flatten(inner));
		// Explicit just flattens and tries again.
		return cast_is_allowed(cc, is_explicit, is_silent);
	}
	return sema_cast_error(cc, false, is_silent);
}

static bool rule_bits_to_arr(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (is_silent && !is_explicit) return false;
	Type *base_type = cc->from->decl->strukt.container_type->type->canonical;
	Type *to = cc->to;
	if (base_type != to) return sema_cast_error(cc, false, is_silent);
	if (!is_explicit) return sema_cast_error(cc, true, is_silent);
	return true;
}

static bool rule_bits_to_int(CastContext *cc, bool is_explicit, bool is_silent)
{
	if (is_silent && !is_explicit) return false;
	Type *base_type = cc->from->decl->strukt.container_type->type->canonical;
	Type *to = cc->to;
RETRY:
	if (base_type != to)
	{
		if (base_type->type_kind == TYPE_TYPEDEF && (base_type->decl->is_substruct || is_explicit))
		{
			base_type = base_type->decl->distinct->type->canonical;
			goto RETRY;
		}
		if (!type_is_integer(base_type) || type_size(to) < type_size(base_type))
		{
			return sema_cast_error(cc, false, is_silent);
		}
	}
	if (!is_explicit) return sema_cast_error(cc, true, is_silent);
	return true;
}

// CASTS ----


static void cast_vaptr_to_slice(Expr *expr, Type *type)
{
	Type *flat = type_flatten(expr->type);
	ASSERT(flat->type_kind == TYPE_POINTER);
	flat = flat->pointer;
	ASSERT(flat->array.len > 0);
	Expr *inner = expr_copy(expr);
	expr->make_slice_expr = (ExprMakeSlice) {.ptr = inner, .len = flat->array.len};
	expr->expr_kind = EXPR_MAKE_SLICE;
	expr->resolve_status = RESOLVE_DONE;
	expr->type = type;
}

static void cast_ptr_to_any(Expr *expr, Type *type)
{
	Expr *inner = expr_copy(expr);
	Expr *typeid = expr_copy(expr);
	Type *flat = type_flatten(expr->type);
	assert(flat->type_kind == TYPE_POINTER);
	expr_rewrite_const_typeid(typeid, flat->pointer);
	expr->expr_kind = EXPR_MAKE_ANY;
	expr->make_any_expr = (ExprMakeAny) { .inner = inner, .typeid = typeid };
	expr->type = type;
}
static void cast_struct_to_inline(Expr *expr, Type *type)
{
	ConstInitializer *init = sema_cast_const(expr) && expr_is_const_initializer(expr) ? expr->const_expr.initializer : NULL;
	while (init && init->kind == CONST_INIT_STRUCT && type_flatten(init->type) != type_flatten(type)) init = init->init_struct[0];
	if (!init)
	{
		expr_rewrite_addr_conversion(expr, type);
		return;
	}
	switch (init->kind)
	{
		case CONST_INIT_ZERO:
			expr_rewrite_to_const_zero(expr, type);
			return;
		case CONST_INIT_VALUE:
			expr_replace(expr, init->init_value);
			expr->type = type;
			return;
		default:
			expr_rewrite_const_initializer(expr, type, init);
			return;
	}
}
static void cast_fault_to_ptr(Expr *expr, Type *type) { expr_rewrite_to_int_to_ptr(expr, type); }
static void cast_typeid_to_int(Expr *expr, Type *type) { expr_rewrite_ext_trunc(expr, type, false); }
static void cast_fault_to_int(Expr *expr, Type *type) { cast_typeid_to_int(expr, type); }
static void cast_typeid_to_ptr(Expr *expr, Type *type) { expr_rewrite_to_int_to_ptr(expr, type); }
static void cast_any_to_bool(Expr *expr, Type *type)
{
	expr_rewrite_ptr_access(expr, expr_copy(expr), type_voidptr);
	expr_rewrite_int_to_bool(expr, false);
	expr->type = type;
}
static void cast_any_to_ptr(Expr *expr, Type *type) { expr_rewrite_ptr_access(expr, expr_copy(expr), type); }
static void cast_all_to_void(Expr *expr, UNUSED Type *to_type) { expr_rewrite_discard(expr); }
static void cast_retype(Expr *expr, Type *to_type) { expr->type = to_type; }

static void vector_const_initializer_convert_to_type(ConstInitializer *initializer, Type *to_type)
{
	switch (initializer->kind)
	{
		case CONST_INIT_ARRAY:
		{
			Type *element_type = type_flatten(to_type)->array.base;
			FOREACH(ConstInitializer *, element, initializer->init_array.elements)
			{
				vector_const_initializer_convert_to_type(element, element_type);
			}
			break;
		}
		case CONST_INIT_ARRAY_FULL:
		{
			Type *element_type = type_flatten(to_type)->array.base;
			FOREACH(ConstInitializer *, element, initializer->init_array_full)
			{
				vector_const_initializer_convert_to_type(element, element_type);
			}
			break;
		}
		case CONST_INIT_VALUE:
		{
			Type *to_flat = type_flatten(to_type);
			bool is_neg_conversion = to_flat != type_bool && type_flatten(initializer->type) == type_bool;
			if (is_neg_conversion)
			{
				bool is_true = initializer->init_value->const_expr.b;
				if (type_is_float(to_flat))
				{
					initializer->init_value->const_expr = (ExprConst) {
						.const_kind = CONST_FLOAT,
						.fxx = (Float) { .f = is_true ? 1.0 : 0, .type = to_flat->type_kind },
					};
				}
				else
				{
					initializer->init_value->const_expr = (ExprConst)
					{
						.const_kind = CONST_INTEGER,
						.ixx = int_conv((Int) { .i = is_true ? (Int128) { UINT64_MAX, UINT64_MAX } : (Int128) { 0, 0 }, .type = TYPE_I128 }, to_flat->type_kind),
					};
				}
				initializer->init_value->type = to_type;
			}
			else
			{
				cast_no_check(initializer->init_value, to_type, IS_OPTIONAL(initializer->init_value));
			}
			break;
		}
		case CONST_INIT_ZERO:
			break;
		case CONST_INIT_UNION:
		case CONST_INIT_STRUCT:
			UNREACHABLE_VOID
		case CONST_INIT_ARRAY_VALUE:
			vector_const_initializer_convert_to_type(initializer->init_array_value.element, to_type);
			break;
	}
	const_init_set_type(initializer, to_type);
}

/**
 * Insert a PTRPTR cast or update the pointer type
 */
static void cast_ptr_to_ptr(Expr *expr, Type *type)
{
	if (!sema_cast_const(expr) || expr->const_expr.const_kind == CONST_STRING)
	{
		expr_rewrite_rvalue(expr, type);
		return;
	}

	// Insert the cast, this removes the ability to narrow it.
	expr->type = type;
	expr->const_expr.is_hex = false;
}


/**
 * Convert any fp to another fp type using CAST_FPFP
 */
static void cast_float_to_float(Expr *expr, Type *type)
{
	// Change to same type should never enter here.
	ASSERT(type_flatten(type) != type_flatten(expr->type));

	// Insert runtime cast if needed.
	if (!sema_cast_const(expr))
	{
		// float16 and bfloat have the same size and there is no direct conversion, so go through float.
		if (type_size(type_flatten(type)) == type_size(type_flatten(expr->type)))
		{
			expr_rewrite_ext_trunc(expr, type_float, true);
		}
		expr_rewrite_ext_trunc(expr, type, true);
		return;
	}

	// Otherwise rewrite the const, which may cause rounding.
	expr_rewrite_const_float(expr, type, expr->const_expr.fxx.f);
}

/**
 * Convert from any floating point to int using CAST_FPINT
 * Const conversion will disable narrowable and hex.
 */
static void cast_float_to_int(Expr *expr, Type *type)
{
	if (!sema_cast_const(expr))
	{
		expr_rewrite_to_float_to_int(expr, type);
		return;
	}

	// Run the int->real to and rewrite.
	Real d = expr->const_expr.fxx.f;
	expr->const_expr.ixx = int_from_real(d, type_flatten(type)->type_kind);
	expr->const_expr.const_kind = CONST_INTEGER;
	expr->const_expr.is_character = false;
	expr->type = type;
	expr->const_expr.is_hex = false;
}



/**
 * Convert between integers: CAST_INTINT
 */
static void cast_int_to_int(Expr *expr, Type *type)
{
	// Fold pointer casts if narrowing
	// So (int)(uptr)&x => (int)&x in the backend.
	if (expr->expr_kind == EXPR_PTR_TO_INT
	    && type_size(type) <= type_size(expr->type))
	{
		expr->type = type;
		return;
	}

	// Insert runtime casts on non-const.

	if (!sema_cast_const(expr) || !expr_is_const_int(expr))
	{
		expr_rewrite_ext_trunc(expr, type, type_is_signed(type_flatten_to_int(expr->type)));
		return;
	}

	Type *flat = type_flatten_to_int(type);
	// Hand this off to the int conversion.
	expr->const_expr.ixx = int_conv(expr->const_expr.ixx, flat->type_kind);
	expr->const_expr.const_kind = CONST_INTEGER;
	expr->type = type;
	expr->const_expr.is_hex = false;
}

/**
 * Convert 1 => { 1, 1, 1, 1 } using CAST_EXPVEC
 */
static void cast_expand_to_vec(Expr *expr, Type *type)
{
	// Fold pointer casts if narrowing
	Type *base = type_get_indexed_type(type);
	cast_no_check(expr, base, IS_OPTIONAL(expr));
	Expr *inner = expr_copy(expr);
	expr->expr_kind = EXPR_SCALAR_TO_VECTOR;
	expr->inner_expr = inner;
	expr->type = type;
	expr->resolve_status = RESOLVE_DONE;
}

static void cast_bitstruct_to_int_arr(Expr *expr, Type *type)
{
	if (type_size(expr->type) < type_size(type))
	{
		expr_rewrite_recast(expr, type_flatten(expr->type)->decl->strukt.container_type->type);
		cast_int_to_int(expr, type);
		return;
	}
	expr_rewrite_recast(expr, type);
}
static void cast_int_arr_to_bitstruct(Expr *expr, Type *type)
{
	if (expr_is_const_int(expr))
	{
		Type *widening_type = type_flatten(type)->decl->strukt.container_type->type->canonical;
		expr->const_expr.ixx = int_conv(expr->const_expr.ixx, widening_type->type_kind);
		expr->type = widening_type;
	}
	expr_rewrite_recast(expr, type);
}

static void cast_bitstruct_to_bool(Expr *expr, Type *type)
{
	expr_rewrite_int_to_bool(expr, false);
	expr->type = type;
}


/**
 * Cast a signed or unsigned integer -> floating point, using CAST_INTFP
 * for runtime, otherwise do const transformation.
 */
static void cast_int_to_float(Expr *expr, Type *type)
{
	if (!sema_cast_const(expr))
	{
		expr_rewrite_to_int_to_float(expr, type);
		return;
	}

	unsigned precision;
	switch (type_flatten(type)->type_kind)
	{
		case TYPE_F16: precision = 11; break;
		case TYPE_BF16: precision = 8; break;
		case TYPE_F32: precision = 24; break;
		default: precision = 53; break;
	}
	Real f = int_to_real(expr->const_expr.ixx, precision);
	expr_rewrite_const_float(expr, type, f);
}

static void cast_int_to_enum(Expr *expr, Type *type)
{
	Decl *decl = type_flatten(type)->decl;
	if (sema_cast_const(expr))
	{
		Int to_convert = expr->const_expr.ixx;
		int max_enums = vec_size(decl->enums.values);
		(void)max_enums;
		assert((uint64_t)max_enums > to_convert.i.low);
		expr->expr_kind = EXPR_CONST;
		expr->const_expr = (ExprConst) {
			.enum_val = decl->enums.values[to_convert.i.low],
			.const_kind = CONST_ENUM
		};
		expr->type = type;
		return;
	}

	Expr *inner = copy_expr_single(expr);
	expr->expr_kind = EXPR_ENUM_FROM_ORD;
	expr->inner_expr = inner;
	expr->type = type;
}

static void cast_enum_to_value(Expr* expr, Type *to_type)
{
	sema_expr_convert_enum_to_int(expr);
	cast_no_check(expr, to_type, IS_OPTIONAL(expr));
}

/**
 * Cast using CAST_VECARR, casting an array to a vector. For the constant, this
 * is a simple type change, see array_to_vec.
 */
static void cast_vec_to_arr(Expr *expr, Type *to_type)
{
	if (!sema_cast_const(expr))
	{
		expr->inner_expr = expr_copy(expr);
		expr->expr_kind = EXPR_VECTOR_TO_ARRAY;
		expr->type = to_type;
		expr->resolve_status = RESOLVE_DONE;
		return;
	}

	ASSERT(expr->const_expr.const_kind == CONST_INITIALIZER);
	ConstInitializer *list = expr->const_expr.initializer;
	const_init_set_type(list, to_type);
	expr->type = to_type;
}

/**
 * Convert vector -> vector. This is somewhat complex as there are various functions
 * we need to invoke depending on the underlying type.
 */
static void cast_vec_to_vec(Expr *expr, Type *to_type)
{
	if (!sema_cast_const(expr) || !expr_is_const_initializer(expr))
	{
		// Extract indexed types.
		Type *from_type = type_flatten(expr->type);
		Type *from_element = type_flatten(from_type->array.base);
		Type *to_element = type_flatten(type_flatten(to_type)->array.base);

		// float vec -> float/int/bool vec
		if (type_is_float(from_element))
		{
			switch (to_element->type_kind)
			{
				case ALL_FLOATS:
					// float16 and bfloat have the same size and there is no direct conversion, so go through float.
					if (from_element != to_element && type_size(from_element) == type_size(to_element))
					{
						expr_rewrite_ext_trunc(expr, type_get_vector(type_float, from_type->type_kind, from_type->array.len), true);
					}
					expr_rewrite_ext_trunc(expr, to_type, true);
					return;
				case TYPE_BOOL:
				{
					Expr *left = expr_copy(expr);
					Expr *right = expr_new_expr(EXPR_CONST, expr);
					expr_rewrite_to_const_zero(right, left->type);
					expr_rewrite_to_binary(expr, left, right, BINARYOP_VEC_NE);
					expr->type = to_type;
					return;
				}
				case ALL_INTS:
					expr_rewrite_to_float_to_int(expr, to_type);
					return;
				default:
					UNREACHABLE_VOID;
			}
		}

		// bool vec -> float vec
		if (from_element == type_bool)
		{
			// Special conversion to retain the sign.
			if (type_is_integer(to_element))
			{
				expr_rewrite_ext_trunc(expr, to_type, true);
				return;
			}
			if (type_is_float(to_element))
			{
				expr_rewrite_to_int_to_float(expr, to_type);
				return;
			}
			if (to_element == type_bool)
			{
				expr_rewrite_recast(expr, to_type);
				return;
			}
			UNREACHABLE_VOID;
		}

		if (from_element->type_kind == TYPE_ENUM)
		{
			from_element = type_flatten(enum_inner_type(from_element));
			expr_rewrite_recast(expr, type_get_vector(from_element, from_type->type_kind, from_type->array.len));
		}
		if (type_is_integer(from_element))
		{
			switch (to_element->type_kind)
			{
				case ALL_FLOATS:
					expr_rewrite_to_int_to_float(expr, to_type);
					return;
				case TYPE_BOOL:
				{
					Expr *left = expr_copy(expr);
					Expr *right = expr_new_expr(EXPR_CONST, expr);
					expr_rewrite_to_const_zero(right, left->type);
					expr_rewrite_to_binary(expr, left, right, BINARYOP_VEC_NE);
					expr->type = to_type;
					return;
				}
				case TYPE_ENUM:
				{
					Expr *inner = expr_copy(expr);
					expr->expr_kind = EXPR_ENUM_FROM_ORD;
					expr->inner_expr = inner;
					expr->type = to_type;
					return;
				}
				case ALL_INTS:
					expr_rewrite_ext_trunc(expr, to_type, type_is_signed(from_element));
					return;
				case TYPE_POINTER:
				case TYPE_FUNC_PTR:
				case TYPE_TYPEID:
				case TYPE_ANYFAULT:
					expr_rewrite_to_int_to_ptr(expr, to_type);
					return;
				default:
					UNREACHABLE_VOID;
			}
		}
		// The rest will be different pointer types
		switch (to_element->type_kind)
		{
			case ALL_FLOATS:
				UNREACHABLE_VOID
				return;
			case TYPE_BOOL:
			{
				Expr *inner = expr_copy(expr);
				expr->expr_kind = EXPR_INT_TO_BOOL;
				expr->int_to_bool_expr = (ExprIntToBool) { .inner = inner, .negate = false };
				expr->type = to_type;
				return;
			}
			case ALL_INTS:
				expr_rewrite_to_ptr_to_int(expr, to_type);
				return;
			case TYPE_POINTER:
			case TYPE_FUNC_PTR:
			case TYPE_TYPEID:
			case TYPE_ANYFAULT:
				expr_rewrite_rvalue(expr, to_type);
				return;
			default:
				UNREACHABLE_VOID;
		}
	}

	ASSERT(expr->const_expr.const_kind == CONST_INITIALIZER);

	// For the const initializer we need to change the internal type
	ConstInitializer *list = expr->const_expr.initializer;
	vector_const_initializer_convert_to_type(list, to_type);
	expr->type = to_type;
}


static void cast_untyped_list_to_other(Expr *expr, Type *to_type)
{
	ASSERT(expr_is_const_untyped_list(expr));
	// Recursively set the type of all ConstInitializer inside.
	expr_recursively_rewrite_untyped_list(expr, to_type);
}


static void cast_slice_to_ptr(Expr *expr, Type *type)
{
	if (expr_is_const_string(expr) || expr_is_const_bytes(expr))
	{
		expr->type = type;
		return;
	}

	expr_rewrite_ptr_access(expr, expr_copy(expr), type);
}

/**
 * Cast any int to a pointer, will use CAST_INTPTR after a conversion to uptr for runtime.
 * Compile time it will check that the value fits the pointer size.
 */
static void cast_int_to_ptr(Expr *expr, Type *type)
{
	ASSERT(type_bit_size(type_uptr) <= 64 && "For > 64 bit pointers, this code needs updating.");

	// Handle const:
	if (sema_cast_const(expr))
	{
		expr->type = type;
		expr->const_expr.ptr = expr->const_expr.ixx.i.low;
		expr->const_expr.const_kind = CONST_POINTER;
		return;
	}
	// This may be a narrowing
	cast_no_check(expr, type_uptr, IS_OPTIONAL(expr));
	expr_rewrite_to_int_to_ptr(expr, type);
}

/**
 * Bool into a signed or unsigned int using CAST_BOOLINT
 * or rewrite to 0 / 1 for false / true.
 */
static void cast_bool_to_int(Expr *expr, Type *type)
{
	if (!sema_cast_const(expr))
	{
		expr_rewrite_ext_trunc(expr, type, false);
		return;
	}
	expr_rewrite_const_int(expr, type, expr->const_expr.b ? 1 : 0);
}


/**
 * Cast bool to float using CAST_BOOLFP
 * or rewrite to 0.0 / 1.0 for false / true
 */
static void cast_bool_to_float(Expr *expr, Type *type)
{
	if (!sema_cast_const(expr))
	{
		expr_rewrite_to_int_to_float(expr, type);
		return;
	}

	ASSERT(expr->const_expr.const_kind == CONST_BOOL);
	expr_rewrite_const_float(expr, type, expr->const_expr.b ? 1.0 : 0.0);
}

/**
 * Cast int to bool using CAST_INTBOOL
 * or rewrite 0 => false, any other value => true
 */
static void cast_int_to_bool(Expr *expr, Type *type)
{
	if (!expr_is_const(expr))
	{
		expr_rewrite_int_to_bool(expr, false);
		expr->type = type;
		return;
	}

	expr_rewrite_const_bool(expr, type, !int_is_zero(expr->const_expr.ixx));
}

/**
 * Cast any float to bool using CAST_FPBOOL
 * or rewrite 0.0 => false, any other value => true
 */
static void cast_float_to_bool(Expr *expr, Type *type)
{
	if (!expr_is_const(expr))
	{
		Expr *left = expr_copy(expr);
		Expr *right = expr_new_expr(EXPR_CONST, expr);
		expr_rewrite_const_float(right, left->type, 0);
		expr->expr_kind = EXPR_BINARY;
		expr->binary_expr.left = exprid(left);
		expr->binary_expr.right = exprid(right);
		expr->binary_expr.operator = BINARYOP_NE;
		expr->type = type;
		return;
	}

	expr_rewrite_const_bool(expr, type, expr->const_expr.fxx.f != 0.0);
}

/**
 * Insert the PTRXI cast, or on const do a rewrite.
 */
static void cast_ptr_to_int(Expr *expr, Type *type)
{
	if (sema_cast_const(expr) && expr_is_const_pointer(expr))
	{
		// Revisit this to support pointers > 64 bits.
		expr_rewrite_const_int(expr, type, expr->const_expr.ptr);
		return;
	}
	expr_rewrite_to_ptr_to_int(expr, type);
}

/**
 * Insert the PTRBOOL cast or on const do a rewrite.
 */
static void cast_ptr_to_bool(Expr *expr, Type *type)
{
	if (!expr_is_const(expr))
	{
		expr_rewrite_int_to_bool(expr, false);
		expr->type = type;
		return;
	}

	// It may be a pointer
	switch (expr->const_expr.const_kind)
	{
		case CONST_POINTER:
			expr_rewrite_const_bool(expr, type, expr->const_expr.ptr != 0);
			return;
		case CONST_REF:
			expr_rewrite_const_bool(expr, type, true);
			return;
		default:
			break;
	}


	// Or it's a string, in which case it is always true.
	ASSERT(expr->const_expr.const_kind == CONST_STRING);
	expr_rewrite_const_bool(expr, type, true);
}


static void cast_slice_to_bool(Expr *expr, Type *type)
{
	if (expr_is_const_string(expr) || expr_is_const_bytes(expr))
	{
		expr_rewrite_const_bool(expr, type, expr->const_expr.bytes.len > 0);
		return;
	}
	if (expr_is_const_slice(expr))
	{
		expr_rewrite_const_bool(expr, type, sema_len_from_const(expr) > 0);
		return;
	}
	Expr *inner = expr_copy(expr);
	Expr *len = expr_copy(expr);
	expr_rewrite_slice_len(len, inner, type_sz);
	expr_rewrite_to_binary(expr, len, expr_new_const_int(expr->loc, type_sz, 0), BINARYOP_NE);
	expr->type = type;
}

/**
 * We have two cases:
 * 1. int[] -> Foo[] where Foo is a distinct or typedef or pointer. Then we can just redefine
 * 2. The second case is something like int[] -> float[] for this case we need to make a bitcast using CAST_SASA.
 */
static void cast_slice_to_slice(Expr *expr, Type *to_type)
{
	if (sema_cast_const(expr))
	{
		expr->type = to_type;
		return;
	}
	expr_rewrite_recast(expr, to_type);
}

static void cast_vecarr_to_slice(Expr *expr, Type *to_type)
{
	if (!sema_cast_const(expr))
	{
		UNREACHABLE_VOID
	}
	ASSERT(expr_is_const(expr));
	switch (expr->const_expr.const_kind)
	{
		case CONST_FLOAT:
		case CONST_INTEGER:
		case CONST_BOOL:
		case CONST_ENUM:
		case CONST_FAULT:
		case CONST_POINTER:
		case CONST_TYPEID:
		case CONST_SLICE:
		case CONST_UNTYPED_LIST:
		case CONST_REF:
		case CONST_MEMBER:
		case CONST_REFLECTION:
			UNREACHABLE_VOID
		case CONST_BYTES:
		case CONST_STRING:
			expr->type = to_type;
			return;
		case CONST_INITIALIZER:
		{
			ConstInitializer *init = expr->const_expr.slice_init;
			expr_rewrite_const_slice(expr, to_type, init);
			return;
		}
	}
	UNREACHABLE_VOID
}

/**
 * A constant string or bytes may be converted to a longer array, where the extra elements are zero.
 * Make the constant itself that long, so that its length always matches its array type.
 */
static void const_bytes_zero_extend(Expr *expr, ArrayIndex len)
{
	ArrayIndex old_len = expr->const_expr.bytes.len;
	if (len <= old_len) return;
	char *data = calloc_arena(len + 1);
	memcpy(data, expr->const_expr.bytes.ptr, old_len);
	expr->const_expr.bytes.ptr = data;
	expr->const_expr.bytes.len = len;
}

static void cast_slice_to_arr(Expr *expr, Type *to_type)
{
	if (!sema_cast_const(expr))
	{
		switch (expr->expr_kind)
		{
			case EXPR_SLICE:
			case EXPR_MAKE_SLICE:
			{
				expr->inner_expr = expr_copy(expr);
				expr->expr_kind = EXPR_SLICE_TO_VEC_ARRAY;
				expr->type = to_type;
				expr->resolve_status = RESOLVE_DONE;
				return;
			}
			default:
				UNREACHABLE_VOID;
		}
	}
	if (expr_is_const_slice(expr))
	{
		expr->const_expr.const_kind = CONST_INITIALIZER;
	}
	else if (expr_is_const_string(expr) || expr_is_const_bytes(expr))
	{
		const_bytes_zero_extend(expr, type_flatten(to_type)->array.len);
	}
	ASSERT(expr_is_const(expr));
	expr->type = to_type;
}

static void expr_rewrite_bytes_to_const_initializer(Expr *expr, Type *target_type)
{
	Type *flat_vec = type_flatten(target_type);
	Type *base = type_flatten(flat_vec->array.base);
	Type *elem = type_get_indexed_type(expr->type);
	bool is_signed = elem && type_is_signed(type_flatten(elem));
	ConstInitializer **inits = VECNEW(ConstInitializer*, expr->const_expr.bytes.len);
	for (int i = 0; i < expr->const_expr.bytes.len; i++)
	{
		char c = expr->const_expr.bytes.ptr[i];
		Expr *conv_expr = expr_new_const_int(expr->loc, is_signed ? type_ichar : type_char, is_signed ? (uint64_t)(int8_t)c : (uint8_t)c);
		cast_no_check(conv_expr, base, false);

		ConstInitializer *init = const_init_new_value(conv_expr);
		vec_add(inits, init);
	}
	ASSERT(inits);
	Type *type = type_get_vector(base, flat_vec->type_kind, expr->const_expr.bytes.len);
	ConstInitializer *slice = const_init_new_array_full(type, inits);
	expr_rewrite_const_initializer(expr, type, slice);
}

static void cast_slice_to_vec(Expr *expr, Type *to_type)
{
	Type *flat = type_flatten(to_type);
	Type *base = type_get_indexed_type(expr->type);
	if (base->canonical != flat->array.base->canonical)
	{
		cast_slice_to_vec(expr, type_get_vector(base, flat->type_kind, flat->array.len));
		cast_no_check(expr, to_type, false);
		return;
	}
	if (!sema_cast_const(expr))
	{
		switch (expr->expr_kind)
		{
			case EXPR_SLICE:
			case EXPR_MAKE_SLICE:
			{
				expr->inner_expr = expr_copy(expr);
				expr->expr_kind = EXPR_SLICE_TO_VEC_ARRAY;
				expr->type = to_type;
				expr->resolve_status = RESOLVE_DONE;
				return;
			}
			default:
				UNREACHABLE_VOID;
		}
	}
	if (expr_is_const_bytes(expr) || expr_is_const_string(expr))
	{
		expr_rewrite_bytes_to_const_initializer(expr, to_type);
	}

	if (expr_is_const_slice(expr))
	{
		expr->const_expr.const_kind = CONST_INITIALIZER;
	}
	ASSERT(expr_is_const(expr));
	expr->type = to_type;
}

static void cast_slice_to_infer(Expr *expr, Type *to_type)
{
	ArrayIndex len = sema_len_from_const(expr);
	ASSERT(len > 0);
	Type *indexed = type_get_indexed_type(expr->type);
	to_type = type_infer_len_from_actual_type(to_type, type_get_array(indexed, len));
	cast_no_check(expr, to_type, false);
}

static void cast_vecarr_to_infer(Expr *expr, Type *to_type)
{
	to_type = type_infer_len_from_actual_type(to_type, type_flatten(expr->type));
	cast_no_check(expr, to_type, false);
}

static void cast_ptr_to_infer(Expr *expr, Type *to_type)
{
	to_type = type_infer_len_from_actual_type(to_type, type_flatten(expr->type));
	cast_no_check(expr, to_type, false);
}


/**
 * Cast using CAST_ARRVEC, casting an array to a vector. For the constant, this
 * is a simple type change.
 */
static void cast_arr_to_vec(Expr *expr, Type *to_type)
{
	Type *index_vec = type_get_indexed_type(to_type)->canonical;
	Type *index_arr = type_get_indexed_type(expr->type)->canonical;
	Type *to_temp = index_vec == index_arr ? to_type : type_get_vector(index_arr, type_flatten(to_type)->type_kind, type_flatten(expr->type)->array.len);
	if (sema_cast_const(expr))
	{
		if (expr->const_expr.const_kind == CONST_BYTES || expr->const_expr.const_kind == CONST_STRING)
		{
			expr_rewrite_bytes_to_const_initializer(expr, to_type);
			expr->type = to_type;
			return;
		}
		ASSERT(expr->const_expr.const_kind == CONST_INITIALIZER);
		ConstInitializer *list = expr->const_expr.initializer;
		list->type = type_flatten(to_temp);
		expr->type = to_temp;
	}
	else
	{
		Expr *inner = expr_copy(expr);
		expr->expr_kind = EXPR_VECTOR_FROM_ARRAY;
		expr->inner_expr = inner;
		expr->type = to_temp;
	}
	if (to_temp != to_type)
	{
		cast_vec_to_vec(expr, to_type);
	}
}

static void cast_arr_to_arr(Expr *expr, Type *to_type)
{
	ASSERT(type_size(to_type) == type_size(expr->type));
	expr_rewrite_recast(expr, to_type);
}

static void cast_anyfault_to_bool(Expr *expr, Type *to_type)
{
	expr_rewrite_int_to_bool(expr, false);
	expr->type = to_type;
}
static void cast_typeid_to_bool(Expr *expr, Type *to_type) { expr_rewrite_int_to_bool(expr, false); expr->type = to_type; }

#define XX2XX &cast_retype
#define BS2IA &cast_bitstruct_to_int_arr
#define BS2BO &cast_bitstruct_to_bool
#define IA2BS &cast_int_arr_to_bitstruct
#define EX2VC &cast_expand_to_vec
#define BO2IN &cast_bool_to_int          
#define BO2FP &cast_bool_to_float        
#define IN2BO &cast_int_to_bool          
#define IN2IN &cast_int_to_int           
#define IN2FP &cast_int_to_float         
#define IN2PT &cast_int_to_ptr
#define IN2EN &cast_int_to_enum
#define EN2XX &cast_enum_to_value
#define FP2BO &cast_float_to_bool
#define FP2IN &cast_float_to_int         
#define FP2FP &cast_float_to_float       
#define PT2BO &cast_ptr_to_bool          
#define PT2IN &cast_ptr_to_int           
#define PT2PT &cast_ptr_to_ptr           
#define PT2AY &cast_ptr_to_any
#define AP2SL &cast_vaptr_to_slice
#define SL2BO &cast_slice_to_bool
#define SL2PT &cast_slice_to_ptr
#define SL2SL &cast_slice_to_slice
#define VC2AR &cast_vec_to_arr           
#define VC2VC &cast_vec_to_vec           
#define AR2VC &cast_arr_to_vec           
#define AR2AR &cast_arr_to_arr           
#define ST2LN &cast_struct_to_inline     
#define AY2BO &cast_any_to_bool          
#define AY2PT &cast_any_to_ptr
#define FA2IN &cast_fault_to_int         
#define FA2PT &cast_fault_to_ptr
#define TI2BO &cast_typeid_to_bool
#define TI2IN &cast_typeid_to_int        
#define TI2PT &cast_typeid_to_ptr        
#define AF2BO &cast_anyfault_to_bool     
#define SL2VC &cast_slice_to_vec
#define SL2AR &cast_slice_to_arr
#define VA2SL &cast_vecarr_to_slice
#define XX2VO &cast_all_to_void          
#define SL2FE &cast_slice_to_infer
#define VA2FE &cast_vecarr_to_infer
#define PT2FE &cast_ptr_to_infer
#define UL2XX &cast_untyped_list_to_other

#define _NO__ NULL                        /* No                                                                                                */
#define RXXDI &rule_to_distinct           /* Type -> distinct (match + is explicit)                                                            */
#define REXPL &rule_explicit_ok           /* Is explicit                                                                                       */
#define _NA__ &rule_not_applicable        /* "Not applicable" - should not be seen.                                                            */
#define RWIDE &rule_widen_narrow          /* Widen / narrow conversion of int/float                                                            */
#define RINFL &rule_int_to_float          /* Simple expressions, check sizes                                                                   */
#define RFLIN &rule_float_to_int          /* Float -> int (explicit, a constant must fit)                                                      */
#define RINEN &rule_int_to_enum           /* Const int must fit                                                                                */
#define ROKOK &rule_all_ok                /* Always works                                                                                      */
#define RINPT &rule_int_to_ptr            /* Int -> ptr (explicit + size match)                                                                */
#define RPTIN &rule_ptr_to_int            /* Ptr -> int (explicit + size match)                                                                */
#define RINBS &rule_int_to_bits           /* Int -> bits (explicit + int + size match)                                                         */
#define RARBS &rule_arr_to_bits           /* Char[*] -> bits (explicit + base match)                                                           */
#define RPTPT &rule_ptr_to_ptr            /* Ptr -> ptr (explicit or ptr match)                                                                */
#define RAPSL &rule_arrptr_to_slice       /* Arrptr -> Slice (explicit flattens distinct, pointer match)                                       */
#define RSLPT &rule_slice_to_ptr          /* Slice -> ptr (explicit flatens distinct, pointer match)                                           */
#define RSLSL &rule_slice_to_slice        /* Slice -> slice (explicit same size, align safe, match base otherwise) void* <-> int* match.       */
#define RSLVA &rule_slice_to_vecarr       /* Slice -> vec/arr (if const, convert to vec/arr, check)                                            */
#define RVCVC &rule_vec_to_vec            /* Vec -> vec (as underlying type)                                                                   */
#define REXVC &rule_expand_to_vec         /* Int/Ptr/Float/Bool -> vec (expand if base match)                                                  */
#define RBSAR &rule_bits_to_arr           /* Bits -> arr (explicit + base match)                                                               */
#define RBSIN &rule_bits_to_int           /* Bits -> int (explicit + size match)                                                               */
#define RDIXX &rule_from_distinct         /* Distinct -> internal (explicit or inline)                                                         */
#define RENXX &rule_enum_to_value         /* Distinct -> internal inline                                                                       */
#define RDIDI &rule_to_from_distinct      /* Distinct -> other distinct                                                                        */
#define RARVC &rule_arr_to_vec            /* Arr -> Vec (len matches, valid elements, flatten if explicit)                                     */
#define RVCAR &rule_vec_to_arr            /* Vec -> Arr (len matches, if base can be converted, flatten if explicit)                           */
#define RARAR &rule_arr_to_arr            /* Array to array conversion (like slice, but len must match)                                        */
#define RSTST &rule_struct_to_struct      /* Struct -> struct (if inline)                                                                      */
#define RSTDI &rule_to_struct_to_distinct /* Struct -> inline (struct inline = distinct, distinct inline = struct if explicit flatten)         */
#define RSLFE &rule_slice_to_infer        /* Slice -> infer (only if slice is constant or can infer)                                           */
#define RVAFE &rule_vecarr_to_infer       /* Vec/arr -> infer (if base matches)                                                                */
#define RVASL &rule_vecarr_to_slice       /* Vec/arr -> slice (if base matches)                                                                */
#define RPTFE &rule_ptr_to_infer          /* Ptr -> infer (if pointee may infer)                                                               */
#define RPTIF &rule_ptr_to_interface      /* Ptr -> Interface if the pointee implements it                                                     */
#define RIFIF &rule_interface_to_interface/* Interface -> Interface if the latter implements all of the former                                 */
#define RULST &rule_ulist_to_struct       /* Untyped list -> bitstruct or union                                                                */
#define RULAR &rule_ulist_to_vecarr       /* Untyped list -> vector or array                                                                   */
#define RULFE &rule_ulist_to_inferred     /* Untyped list -> inferred vector or array                                                          */
#define RULSL &rule_ulist_to_slice        /* Untyped list -> slice                                                                             */
#define RVPAN &rule_voidptr_to_any        /* void* -> interface/any                                                                            */

CastRule cast_rules[CONV_LAST + 1][CONV_LAST + 1] = {
// void, wildc,  bool,   int, float,   ptr, slice,   vec, bitst, distc, array, strct, union,   any,  infc,  enum, renum,  func,  typid, afaul, voidp, arrpt, infer, ulist (to)
 {_NA__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__}, // VOID    (from)
 {ROKOK, _NA__, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, ROKOK, _NO__, _NO__}, // WILDCARD
 {REXPL, _NO__, _NA__, REXPL, REXPL, _NO__, _NO__, REXVC, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__}, // BOOL
 {REXPL, _NO__, REXPL, RWIDE, RINFL, RINPT, _NO__, REXVC, RINBS, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, RINEN, RXXDI, RINPT, _NO__, _NO__, RINPT, RINPT, _NO__, _NO__}, // INT
 {REXPL, _NO__, REXPL, RFLIN, RWIDE, _NO__, _NO__, REXVC, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__}, // FLOAT
 {REXPL, _NO__, REXPL, RPTIN, _NO__, RPTPT, _NO__, REXVC, _NO__, RXXDI, _NO__, _NO__, _NO__, ROKOK, RPTIF, _NO__, RXXDI, _NO__, _NO__, _NO__, ROKOK, RPTPT, RPTFE, _NO__}, // PTR
 {REXPL, _NO__, REXPL, _NO__, _NO__, RSLPT, RSLSL, RSLVA, _NO__, RXXDI, RSLVA, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, ROKOK, RSLPT, RSLFE, _NO__}, // SLICE
 {REXPL, _NO__, _NO__, _NO__, _NO__, _NO__, RVASL, RVCVC, _NO__, RXXDI, RVCAR, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, RVAFE, _NO__}, // VECTOR
 {REXPL, _NO__, REXPL, RBSIN, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, RBSAR, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__}, // BITSTRUCT
 {REXPL, _NO__, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIDI, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIDI, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, _NO__}, // DISTINCT
 {REXPL, _NO__, _NO__, _NO__, _NO__, _NO__, RVASL, RARVC, RARBS, RXXDI, RARAR, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, RVAFE, _NO__}, // ARRAY
 {REXPL, _NO__, RSTST, RSTST, RSTST, RSTST, RSTST, RSTST, RSTST, RSTDI, RSTST, RSTST, RSTST, RSTST, RSTST, RSTST, RSTDI, RSTST, RSTST, RSTST, RSTST, RSTST, _NO__, _NO__}, // STRUCT
 {REXPL, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__}, // UNION
 {REXPL, _NO__, REXPL, _NO__, _NO__, REXPL, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, _NA__, REXPL, _NO__, RXXDI, _NO__, _NO__, _NO__, ROKOK, REXPL, _NO__, _NO__}, // ANY
 {REXPL, _NO__, REXPL, _NO__, _NO__, REXPL, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, ROKOK, RIFIF, _NO__, RXXDI, _NO__, _NO__, _NO__, ROKOK, REXPL, _NO__, _NO__}, // INTERFACE
 {REXPL, _NO__, RENXX, RENXX, RENXX, RENXX, RENXX, RENXX, RENXX, RXXDI, RENXX, RENXX, RENXX, RENXX, RENXX, RENXX, RXXDI, RENXX, RENXX, RENXX, RENXX, RENXX, RENXX, _NO__}, // ENUM
 {REXPL, _NO__, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIDI, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, RDIXX, _NO__}, // CONST_ENUM
 {REXPL, _NO__, REXPL, RPTIN, _NO__, _NO__, _NO__, REXVC, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, RPTPT, _NO__, _NO__, ROKOK, _NO__, _NO__, _NO__}, // FUNC
 {REXPL, _NO__, REXPL, RPTIN, _NO__, REXPL, _NO__, REXVC, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NA__, _NO__, REXPL, REXPL, _NO__, _NO__}, // TYPEID
 {REXPL, _NO__, REXPL, RPTIN, _NO__, REXPL, _NO__, REXVC, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NA__, REXPL, REXPL, _NO__, _NO__}, // ANYFAULT
 {REXPL, _NO__, REXPL, RPTIN, _NO__, ROKOK, _NO__, REXVC, _NO__, RXXDI, _NO__, _NO__, _NO__, RVPAN, RVPAN, _NO__, RXXDI, ROKOK, _NO__, _NO__, _NA__, ROKOK, _NO__, _NO__}, // VOIDPTR
 {REXPL, _NO__, REXPL, RPTIN, _NO__, RPTPT, RAPSL, REXVC, _NO__, RXXDI, _NO__, _NO__, _NO__, ROKOK, RPTIF, _NO__, RXXDI, _NO__, _NO__, _NO__, ROKOK, RPTPT, RPTFE, _NO__}, // ARRPTR
 {_NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__, _NO__}, // INFERRED
 {_NO__, _NO__, _NO__, _NO__, _NO__, _NO__, RULSL, RULAR, RULST, RXXDI, RULAR, RULST, _NO__, _NO__, _NO__, _NO__, RXXDI, _NO__, _NO__, _NO__, _NO__, _NO__, RULFE, _NO__}, // UNTYPED_LIST
};

CastFunction cast_function[CONV_LAST + 1][CONV_LAST + 1] = {
//void,  wildcd, bool,    int, float,   ptr, slice,  vec,  bitst,  dist, array,struct,union,   any,  infc,  enum,  renum, func, typeid, anyfa,  vptr,  aptr, infer, ulist (to)
 {0,          0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0     }, // VOID (from)
 {XX2XX,      0, XX2XX, XX2XX, XX2XX, XX2XX, XX2XX, XX2XX, XX2XX,     0, XX2XX, XX2XX, XX2XX, XX2XX, XX2XX, XX2XX,     0, XX2XX, XX2XX, XX2XX, XX2XX, XX2XX,     0,     0     }, // WILDCARD
 {XX2VO,      0,     0, BO2IN, BO2FP,     0,     0, EX2VC,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0     }, // BOOL
 {XX2VO,      0, IN2BO, IN2IN, IN2FP, IN2PT,     0, EX2VC, IA2BS,     0,     0,     0,     0,     0,     0, IN2EN,     0, IN2PT,     0,     0, IN2PT, IN2PT,     0,     0     }, // INT
 {XX2VO,      0, FP2BO, FP2IN, FP2FP,     0,     0, EX2VC,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0     }, // FLOAT
 {XX2VO,      0, PT2BO, PT2IN,     0, PT2PT,     0, EX2VC,     0,     0,     0,     0,     0, PT2AY, PT2AY,     0,     0,     0,     0,     0, PT2PT, PT2PT, PT2FE,     0     }, // PTR
 {XX2VO,      0, SL2BO,     0,     0, SL2PT, SL2SL, SL2VC,     0,     0, SL2AR,     0,     0,     0,     0,     0,     0,     0,     0,     0, SL2PT, SL2PT, SL2FE,     0     }, // SLICE
 {XX2VO,      0,     0,     0,     0,     0, VA2SL, VC2VC,     0,     0, VC2AR,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0, VA2FE,     0     }, // VECTOR
 {XX2VO,      0, BS2BO, BS2IA,     0,     0,     0,     0,     0,     0, BS2IA,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0     }, // BITSTRUCT
 {    0,      0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0     }, // DISTINCT
 {XX2VO,      0,     0,     0,     0,     0, VA2SL, AR2VC, IA2BS,     0, AR2AR,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0, VA2FE,     0     }, // ARRAY
 {XX2VO,      0, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN,     0, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN, ST2LN,     0,     0     }, // STRUCT
 {XX2VO,      0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0     }, // UNION
 {XX2VO,      0, AY2BO,     0,     0, AY2PT,     0,     0,     0,     0,     0,     0,     0, PT2PT, PT2PT,     0,     0,     0,     0,     0, AY2PT, AY2PT,     0,     0     }, // ANY
 {XX2VO,      0, AY2BO,     0,     0, AY2PT,     0,     0,     0,     0,     0,     0,     0, PT2PT, PT2PT,     0,     0,     0,     0,     0, AY2PT, AY2PT,     0,     0     }, // INTERFACE
 {XX2VO,      0, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX, EN2XX     }, // ENUM
 {    0,      0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0     }, // CONST ENUM
 {XX2VO,      0, PT2BO, PT2IN,     0,     0,     0, EX2VC,     0,     0,     0,     0,     0,     0,     0,     0,     0, PT2PT,     0,     0, PT2PT,     0,     0,     0     }, // FUNC
 {XX2VO,      0, TI2BO, TI2IN,     0, TI2PT,     0, EX2VC,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0, TI2PT, TI2PT,     0,     0     }, // TYPEID
 {XX2VO,      0, AF2BO, FA2IN,     0, FA2PT,     0, EX2VC,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0, FA2PT, FA2PT,     0,     0     }, // ANYFAULT
 {XX2VO,      0, PT2BO, PT2IN,     0, PT2PT,     0, EX2VC,     0,     0,     0,     0,     0,     PT2AY, PT2AY, 0,     0, PT2PT,     0,     0,     0, PT2PT,     0,     0     }, // VOIDPTR
 {XX2VO,      0, PT2BO, PT2IN,     0, PT2PT, AP2SL, EX2VC,     0,     0,     0,     0,     0,     PT2AY, PT2AY, 0,     0,     0,     0,     0, PT2PT, PT2PT, PT2FE,     0     }, // ARRAYPTR
 {    0,      0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0     }, // INFERRED
 {    0,      0,     0,     0,     0,     0, UL2XX, UL2XX, UL2XX,     0, UL2XX, UL2XX,     0,     0,     0,     0,     0,     0,     0,     0,     0,     0, UL2XX,     0     }, // UNTYPED
};

static ConvGroup group_from_type[TYPE_LAST + 1] = {
	[TYPE_POISONED]         = CONV_NO,
	[TYPE_VOID]             = CONV_VOID,
	[TYPE_BOOL]             = CONV_BOOL,
	[TYPE_I8]               = CONV_INT,
	[TYPE_I16]              = CONV_INT,
	[TYPE_I32]              = CONV_INT,
	[TYPE_I64]              = CONV_INT,
	[TYPE_I128]             = CONV_INT,
	[TYPE_U8]               = CONV_INT,
	[TYPE_U16]              = CONV_INT,
	[TYPE_U32]              = CONV_INT,
	[TYPE_U64]              = CONV_INT,
	[TYPE_U128]             = CONV_INT,
	[TYPE_F16]              = CONV_FLOAT,
	[TYPE_BF16]             = CONV_FLOAT,
	[TYPE_F32]              = CONV_FLOAT,
	[TYPE_F64]              = CONV_FLOAT,
	[TYPE_F128]             = CONV_FLOAT,
	[TYPE_ANY]              = CONV_ANY,
	[TYPE_INTERFACE]        = CONV_INTERFACE,
	[TYPE_ANYFAULT]         = CONV_ANYFAULT,
	[TYPE_TYPEID]           = CONV_TYPEID,
	[TYPE_POINTER]          = CONV_POINTER,
	[TYPE_ENUM]             = CONV_ENUM,
	[TYPE_CONSTSET]         = CONV_RAW_ENUM,
	[TYPE_FUNC_PTR]         = CONV_FUNC,
	[TYPE_STRUCT]           = CONV_STRUCT,
	[TYPE_UNION]            = CONV_UNION,
	[TYPE_BITSTRUCT]        = CONV_BITSTRUCT,
	[TYPE_ALIAS]            = CONV_NO,
	[TYPE_TYPEDEF]          = CONV_DISTINCT,
	[TYPE_ARRAY]            = CONV_ARRAY,
	[TYPE_SLICE]            = CONV_SLICE,
	[TYPE_FLEXIBLE_ARRAY]   = CONV_NO,
	[TYPE_INFERRED_ARRAY]   = CONV_NO,
	[TYPE_VECTOR]           = CONV_VECTOR,
	[TYPE_INFERRED_VECTOR]  = CONV_NO,
	[TYPE_UNTYPEDLIST]      = CONV_UNTYPED_LIST,
	[TYPE_OPTIONAL]         = CONV_NO,
	[TYPE_WILDCARD]         = CONV_WILDCARD,
	[TYPE_TYPEINFO]         = CONV_NO,
	[TYPE_MEMBER]           = CONV_NO,
	[TYPE_REFLECTION]		= CONV_NO,
	[TYPE_SIMD_VECTOR]      = CONV_VECTOR,
};

INLINE ConvGroup type_to_group(Type *type)
{
	type = type->canonical;
	if (type == type_voidptr) return CONV_VOIDPTR;
	if (type->type_kind == TYPE_POINTER && (type->pointer->type_kind == TYPE_ARRAY || type_kind_is_real_vector(type->pointer->canonical->type_kind))) return CONV_VAPTR;
	if (type_len_is_inferred(type)) return CONV_INFERRED;
	return group_from_type[type->type_kind];
}

INLINE void cast_context_set_from(CastContext *cc, Type *new_from)
{
	cc->from_group = type_to_group(cc->from = new_from);
}

INLINE void cast_context_set_to(CastContext *cc, Type *new_to)
{
	cc->to_group = type_to_group(cc->to = new_to);
}
