// Copyright (c) 2022 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.

#include <iso646.h>
#include <math.h>

#include "compiler_internal.h"

static bool expr_is_runtime_constant_recursive(Expr *expr, bool allow_ref_global);
static inline bool expr_list_is_runtime_constant(Expr **exprs, bool allow_ref_global);
static bool expr_addr_is_runtime_constant(Expr *inner);
static bool expr_subscript_addr_is_runtime_constant(Expr *subscript);
static inline ConstInitializer *initializer_for_index(ConstInitializer *initializer, ArrayIndex index, bool from_back);

const char *expr_kind_to_string(ExprKind kind)
{
	switch (kind)
	{
		case EXPR_ACCESS_UNRESOLVED: return "access_unresolved";
		case EXPR_ACCESS_RESOLVED: return "access_resolved";
		case EXPR_ASM: return "asm";
		case EXPR_BENCHMARK_HOOK: return "benchmark_hook";
		case EXPR_BINARY: return "binary";
		case EXPR_BITACCESS: return "bitaccess";
		case EXPR_BITASSIGN: return "bitassign";
		case EXPR_BUILTIN: return "builtin";
		case EXPR_BUILTIN_ACCESS: return "builtin_access";
		case EXPR_CALL: return "call";
		case EXPR_CAST: return "cast";
		case EXPR_CATCH: return "catch_unwrap";
		case EXPR_CATCH_UNRESOLVED: return "catch_unresolved";
		case EXPR_COMPILER_CONST: return "compiler_const";
		case EXPR_COMPOUND_LITERAL: return "compound_litera";
		case EXPR_COND: return "cond";
		case EXPR_CONST: return "const";
		case EXPR_TYPECALL: return "typecall";
		case EXPR_VAARG: return "vaarg";
		case EXPR_VACOUNT: return "vacount";
		case EXPR_CT_FEATURE: return "ct_feature";
		case EXPR_CT_DEFINED: return "ct_defined";
		case EXPR_CT_EVAL: return "ct_eval";
		case EXPR_CT_IDENT: return "ct_ident";
		case EXPR_DECL: return "decl";
		case EXPR_DEFAULT_ARG: return "default_arg";
		case EXPR_DESIGNATED_INITIALIZER_LIST: return "designated_initializer_list";
		case EXPR_DESIGNATOR: return "designator";
		case EXPR_DISCARD: return "discard";
		case EXPR_EMBED: return "embed";
		case EXPR_VECTOR_TO_ARRAY: return "vector_to_array";
		case EXPR_SLICE_TO_VEC_ARRAY: return "slice_to_vec_array";
		case EXPR_SCALAR_TO_VECTOR: return "scalar_to_vector";
		case EXPR_EXPRESSION_LIST: return "expression_list";
		case EXPR_FORCE_UNWRAP: return "force_unwrap";
		case EXPR_FLOAT_TO_INT: return "float_to_int";
		case EXPR_GENERIC_IDENT: return "generic_ident";
		case EXPR_HASH_IDENT: return "hash_ident";
		case EXPR_IDENTIFIER: return "identifier";
		case EXPR_UNRESOLVED_IDENTIFIER: return "unresolved_identifier";
		case EXPR_INITIALIZER_LIST: return "initializer_list";
		case EXPR_INT_TO_FLOAT: return "int_to_float";
		case EXPR_INT_TO_PTR: return "int_to_ptr";
		case EXPR_PTR_TO_INT: return "ptr_to_int";
		case EXPR_LAMBDA: return "lambda";
		case EXPR_LAST_FAULT: return "last_fault";
		case EXPR_MACRO_BLOCK: return "macro_block";
		case EXPR_MACRO_BODY: return "macro_body";
		case EXPR_MACRO_BODY_EXPANSION: return "macro_body_expansion";
		case EXPR_MAKE_ANY: return "make_any";
		case EXPR_MAKE_SLICE: return "make_slice";
		case EXPR_MEMBER_GET: return "member_get";
		case EXPR_MEMBER_SET: return "member_set";
		case EXPR_NAMED_ARGUMENT: return "named_argument";
		case EXPR_NAMED_EVAL_ARGUMENT: return "named_eval_argument";
		case EXPR_NOP: return "nop";
		case EXPR_OPERATOR_CHARS: return "operator_chars";
		case EXPR_OPTIONAL: return "optional";
		case EXPR_ENUM_FROM_ORD: return "enum_from_ord";
		case EXPR_OTHER_CONTEXT: return "other_context";
		case EXPR_POINTER_OFFSET: return "pointer_offset";
		case EXPR_ADDR_CONVERSION: return "addr_conversion";
		case EXPR_POISONED: return "poisoned";
		case EXPR_PTR_ACCESS: return "ptr_access";
		case EXPR_POST_UNARY: return "post_unary";
		case EXPR_RETHROW: return "rethrow";
		case EXPR_RETVAL: return "retval";
		case EXPR_RVALUE: return "rvalue";
		case EXPR_RECAST: return "recast";
		case EXPR_SLICE: return "slice";
		case EXPR_SLICE_LEN: return "slice_len";
		case EXPR_SLICE_ASSIGN: return "slice_assign";
		case EXPR_SLICE_COPY: return "slice_copy";
		case EXPR_SPLAT: return "splat";
		case EXPR_STRINGIFY: return "stringify";
		case EXPR_SUBSCRIPT: return "subscript";
		case EXPR_SUBSCRIPT_ADDR: return "subscript_addr";
		case EXPR_SUBSCRIPT_ASSIGN: return "subscript_assign";
		case EXPR_SWIZZLE: return "swizzle";
		case EXPR_TERNARY: return "ternary";
		case EXPR_TEST_HOOK: return "test_hook";
		case EXPR_THROW_HANDLING: return "throw_handling";
		case EXPR_TRY: return "try";
		case EXPR_TRY_UNRESOLVED: return "try_unresolved";
		case EXPR_TRY_UNWRAP_CHAIN: return "try_unwrap_chain";
		case EXPR_TYPEID: return "typeid";
		case EXPR_TYPEID_INFO: return "typeid_info";
		case EXPR_TYPEINFO: return "typeinfo";
		case EXPR_UNARY: return "unary";
		case EXPR_VASPLAT: return "vasplat";
		case EXPR_VECTOR_FROM_ARRAY: return "vector_from_array";
		case EXPR_EXT_TRUNC: return "ext_trunc";
		case EXPR_INT_TO_BOOL: return "int_to_bool";
		default: return "???";
	}
}
Expr *expr_negate_expr(Expr *expr)
{
	if (expr->expr_kind == EXPR_UNARY && expr->unary_expr.operator == UNARYOP_NEG)
	{
		return expr->inner_expr;
	}
	Expr *neg = expr_new_expr(EXPR_UNARY, expr);
	neg->unary_expr = (ExprUnary) { .operator = UNARYOP_NEG, .expr = expr };
	return neg;
}

bool expr_in_int_range(Expr *expr, int64_t low, int64_t high)
{
	ASSERT(expr_is_const(expr) && expr->const_expr.const_kind == CONST_INTEGER);
	Int val = expr->const_expr.ixx;
	if (!int_fits(val, TYPE_I64)) return false;
	int64_t value = int_to_i64(val);
	return value >= low && value <= high;
}

bool expr_is_zero(Expr *expr)
{
	if (!sema_cast_const(expr)) return false;
	switch (expr->const_expr.const_kind)
	{
		case CONST_FLOAT:
			return !expr->const_expr.fxx.f;
		case CONST_INTEGER:
			return int_is_zero(expr->const_expr.ixx);
		case CONST_BOOL:
			return !expr->const_expr.b;
		case CONST_ENUM:
			return !expr->const_expr.enum_val->enum_constant.inner_ordinal;
		case CONST_BYTES:
		case CONST_STRING:
		{
			size_t len = expr->const_expr.bytes.len;
			for (size_t i = 0; i < len; i++)
			{
				if (expr->const_expr.bytes.ptr[i]) return false;
			}
			return true;
		}
		case CONST_FAULT:
			return !expr->const_expr.fault;
		case CONST_POINTER:
			return !expr->const_expr.ptr;
		case CONST_TYPEID:
			return !expr->const_expr.typeid;
		case CONST_SLICE:
			return const_init_is_zero(expr->const_expr.slice_init);
		case CONST_INITIALIZER:
			return const_init_is_zero(expr->const_expr.initializer);
		case CONST_UNTYPED_LIST:
		{
			FOREACH(Expr *, e, expr->const_expr.untyped_list)
			{
				if (!expr_is_zero(e)) return false;
			}
			return true;
		}
		case CONST_REF:
			return !expr->const_expr.global_ref;
		case CONST_MEMBER:
		case CONST_REFLECTION:
			return false;
	}
	UNREACHABLE
}
bool expr_is_unwrapped_ident(Expr *expr)
{
	if (expr->expr_kind != EXPR_IDENTIFIER) return false;
	Decl *decl = expr->ident_expr;
	if (decl->decl_kind != DECL_VAR) return false;
	return decl->var.kind == VARDECL_UNWRAPPED && IS_OPTIONAL(decl->var.alias);
}

bool expr_is_runtime_const(Expr *expr)
{
	return expr_is_runtime_constant_recursive(expr, true);
}

bool expr_is_runtime_const_without_global_ptr(Expr *expr)
{
	ASSERT(expr_is_const(expr));
	return expr_is_runtime_constant_recursive(expr, false);
}

static bool const_init_contains_no_global_ptr(ConstInitializer *init)
{
	ConstInitializer **list = NULL;
RETRY:
	switch (init->kind)
	{
		case CONST_INIT_ZERO:
			return true;
		case CONST_INIT_VALUE:
			return expr_is_runtime_constant_recursive(init->init_value, false);
		case CONST_INIT_UNION:
			init = init->init_union.element;
			goto RETRY;
		case CONST_INIT_ARRAY_VALUE:
			init = init->init_array_value.element;
			goto RETRY;
		case CONST_INIT_STRUCT:
			list = init->init_struct;
			break;
		case CONST_INIT_ARRAY:
			list = init->init_array.elements;
			break;
		case CONST_INIT_ARRAY_FULL:
			list = init->init_array_full;
			break;
	}
	FOREACH(ConstInitializer *, element, list)
	{
		if (!const_init_contains_no_global_ptr(element)) return false;
	}
	return true;
}

static bool expr_designator_points_to_bitstruct(Type *type, Expr *designator)
{
	FOREACH(DesignatorElement *, element, designator->designator_expr.path)
	{
		type = type_flatten(type);
		switch (type->type_kind)
		{
			case TYPE_BITSTRUCT:
				return true;
			case TYPE_STRUCT:
			case TYPE_UNION:
				type = type->decl->strukt.members[element->index]->type;
				break;
			default:
				type = type->array.base;
				break;
		}
	}
	return false;
}

static bool expr_is_const_slice_value(Expr *expr)
{
	if (expr->expr_kind != EXPR_IDENTIFIER) return expr_is_const(expr);
	Decl *decl = decl_flatten(expr->ident_expr);
	ASSERT(decl->decl_kind == DECL_VAR);
	if (decl->var.kind != VARDECL_CONST || decl->is_extern) return false;
	return expr_is_const_slice_value(decl->var.init_expr);
}

static bool expr_is_address_as_int(Expr *expr)
{
	switch (expr->expr_kind)
	{
		case EXPR_BINARY:
			return expr_is_runtime_constant_recursive(expr, true);
		case EXPR_RVALUE:
		case EXPR_RECAST:
			return expr_is_address_as_int(expr->inner_expr);
		case EXPR_PTR_TO_INT:
		{
			TypeKind kind = type_flatten(expr->inner_expr->type)->type_kind;
			return (kind == TYPE_POINTER || kind == TYPE_FUNC_PTR) && expr_is_runtime_constant_recursive(expr, true);
		}
		default:
			return false;
	}
}

// We need to see if this code can be lowered to something constant once it's in LLVM
// which is a bit more permissive than the C3 constant folding.
static bool expr_is_runtime_constant_recursive(Expr *expr, bool allow_ref_global)
{
	ASSERT(expr->resolve_status == RESOLVE_DONE);
RETRY:
	// Const bitstructs cannot have pointers inside.
	if (type_flatten(expr->type)->type_kind == TYPE_BITSTRUCT) allow_ref_global = false;
	switch (expr->expr_kind)
	{
		case EXPR_POINTER_OFFSET:
			// `void*[<2>] = { &g, &h } + { 1, 2 };` - not constant
			if (type_flat_is_vector(expr->type)) return false;
			// Only `void* x = &g + 2` is allowed
			// The offset must be a constant.
			if (!expr_is_const(exprptr(expr->pointer_offset_expr.offset))) return false;
			// Then test the pointer to be runtime
			expr = exprptr(expr->pointer_offset_expr.ptr);
			goto RETRY;
		case EXPR_BINARY:
		{
			Expr *left = exprptr(expr->binary_expr.left);
			Expr *right = exprptr(expr->binary_expr.right);
			if (expr_is_runtime_constant_recursive(left, false) && expr_is_runtime_constant_recursive(right, false)) return true;
			if (!allow_ref_global || IS_OPTIONAL(expr) || type_flat_is_vector(expr->type)) return false;
			BinaryOp op = expr->binary_expr.operator;
			if (op != BINARYOP_ADD && op != BINARYOP_SUB) return false;
			if (op == BINARYOP_ADD && expr_is_const(left)) return expr_is_address_as_int(right);
			return expr_is_const(right) && expr_is_address_as_int(left);
		}
		case EXPR_BENCHMARK_HOOK:
		case EXPR_BITACCESS:
		case EXPR_BITASSIGN:
		case EXPR_BUILTIN:
		case EXPR_BUILTIN_ACCESS:
		case EXPR_CALL:
		case EXPR_CATCH:
		case EXPR_COND:
		case EXPR_CT_DEFINED:
		case EXPR_CT_EVAL:
		case EXPR_CT_REFLECT:
		case EXPR_DECL:
		case EXPR_FLOAT_TO_INT:
		case EXPR_INT_TO_FLOAT:
		case EXPR_LAMBDA:
		case EXPR_MACRO_BLOCK:
		case EXPR_MAYBE_DEREF:
		case EXPR_MEMBER_GET:
		case EXPR_MEMBER_SET:
		case EXPR_OPERATOR_CHARS:
		case EXPR_POST_UNARY:
		case EXPR_PTR_ACCESS:
		case EXPR_RETVAL:
		case EXPR_SLICE_ASSIGN:
		case EXPR_SLICE_COPY:
		case EXPR_SLICE_LEN:
		case EXPR_SLICE_TO_VEC_ARRAY:
		case EXPR_SPLAT:
		case EXPR_STRINGIFY:
		case EXPR_SWIZZLE:
		case EXPR_TEST_HOOK:
		case EXPR_THROW_HANDLING:
		case EXPR_TRY:
		case EXPR_TRY_UNWRAP_CHAIN:
		case EXPR_TWO:
		case EXPR_TYPECALL:
		case EXPR_TYPEID_INFO:
			return false;
		case EXPR_MACRO_BODY_EXPANSION:
		{
			FOREACH_IDX(i, Decl *, d, expr->body_expansion_expr.declarations)
			{
				switch (d->var.kind)
				{
					case VARDECL_PARAM_CT:
					case VARDECL_PARAM_CT_TYPE:
					case VARDECL_PARAM_EXPR:
						break;
					default:
						return false;
				}
			}
			if (!expr->body_expansion_expr.first_stmt) return true;
			return ast_is_compile_time(astptr(expr->body_expansion_expr.first_stmt));
		}
		case UNRESOLVED_EXPRS:
		case EXPR_DESIGNATOR:
			UNREACHABLE
		case EXPR_PTR_TO_INT:
			if (type_size(expr->type) != type_size(expr->inner_expr->type)) return false;
			FALLTHROUGH;
		case EXPR_VECTOR_FROM_ARRAY:
		case EXPR_RVALUE:
		case EXPR_RECAST:
		case EXPR_ADDR_CONVERSION:
		case EXPR_DISCARD:
		case EXPR_INT_TO_PTR:
		case EXPR_VECTOR_TO_ARRAY:
		case EXPR_SCALAR_TO_VECTOR:
		case EXPR_OPTIONAL:
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_MAKE_SLICE:
			expr = expr->make_slice_expr.ptr;
			if (!expr) return true;
			goto RETRY;
		case EXPR_MAKE_ANY:
			if (!expr_is_runtime_constant_recursive(expr->make_any_expr.typeid, allow_ref_global)) return false;
			expr = expr->make_any_expr.inner;
			goto RETRY;
		case EXPR_ACCESS_RESOLVED:
			if (!sema_cast_const(expr)) return false;
			goto RETRY;
		case EXPR_INT_TO_BOOL:
			allow_ref_global = false;
			expr = expr->int_to_bool_expr.inner;
			goto RETRY;
		case EXPR_ENUM_FROM_ORD:
			allow_ref_global = false;
			expr = expr->inner_expr;
			goto RETRY;
		case EXPR_EXT_TRUNC:
			if (type_size(expr->type) != type_size(expr->ext_trunc_expr.inner->type)) allow_ref_global = false;
			expr = expr->ext_trunc_expr.inner;
			goto RETRY;
		case EXPR_CONST:
			switch (expr->const_expr.const_kind)
			{
				case CONST_REF:
				case CONST_FAULT:
				case CONST_TYPEID:
				case CONST_BYTES:
				case CONST_STRING:
				case CONST_SLICE:
					return allow_ref_global;
				case CONST_INITIALIZER:
					return allow_ref_global || const_init_contains_no_global_ptr(expr->const_expr.initializer);
				case CONST_FLOAT:
				case CONST_INTEGER:
				case CONST_BOOL:
				case CONST_ENUM:
				case CONST_POINTER:
				case CONST_UNTYPED_LIST:
				case CONST_MEMBER:
				case CONST_REFLECTION:
					return true;
			}
		case EXPR_NOP:
			return true;
		case EXPR_IDENTIFIER:
		{
			Decl *ident = decl_flatten(expr->ident_expr);
			if (ident->decl_kind != DECL_VAR) return allow_ref_global;
			if (ident->var.kind == VARDECL_CONST && !ident->is_extern)
			{
				expr = ident->var.init_expr;
				goto RETRY;
			}
			return false;
		}
		case EXPR_EXPRESSION_LIST:
			return expr_list_is_runtime_constant(expr->expression_list, allow_ref_global);
		case EXPR_DEFAULT_ARG:
			expr = expr->default_arg_expr.inner;
			goto RETRY;
		case EXPR_INITIALIZER_LIST:
			return expr_list_is_runtime_constant(expr->initializer_list, allow_ref_global);
		case EXPR_DESIGNATED_INITIALIZER_LIST:
			if (expr->designated_init.splat && !expr_is_const(expr->designated_init.splat)) return false;
			FOREACH(Expr *, designator, expr->designated_init.list)
			{
				Expr *value = designator->designator_expr.value;
				if (IS_OPTIONAL(value) || !expr_is_runtime_constant_recursive(value, allow_ref_global && !expr_designator_points_to_bitstruct(expr->type, designator))) return false;
			}
			return true;
		case EXPR_SLICE:
			if (!expr_is_runtime_constant_recursive(exprptr(expr->slice_expr.expr), allow_ref_global)) return false;
			return expr->slice_expr.range.range_type == RANGE_CONST_RANGE;
		case EXPR_SUBSCRIPT:
			if (!expr_is_const(exprptr(expr->subscript_expr.index.expr))) return false;
			expr = exprptr(expr->subscript_expr.expr);
			switch (type_flatten(expr->type)->type_kind)
			{
				case TYPE_POINTER:
					return false;
				case TYPE_SLICE:
					return expr_is_const_slice_value(expr);
				default:
					goto RETRY;
			}
		case EXPR_SUBSCRIPT_ADDR:
			return allow_ref_global && expr_subscript_addr_is_runtime_constant(expr);
		case EXPR_TERNARY:
			ASSERT(!exprid_is_runtime_const(expr->ternary_expr.cond) && !expr->ternary_expr.is_const);
			return false;
		case EXPR_FORCE_UNWRAP:
		case EXPR_LAST_FAULT:
			return false;
		case EXPR_UNARY:
			switch (expr->unary_expr.operator)
			{
				case UNARYOP_DEREF:
				case UNARYOP_ERROR:
					return false;
				case UNARYOP_ADDR:
					return allow_ref_global && expr_addr_is_runtime_constant(expr->unary_expr.expr);
				case UNARYOP_TADDR:
					if (!allow_ref_global) return false;
					expr = expr->unary_expr.expr;
					if (expr->expr_kind == EXPR_SUBSCRIPT && type_flatten(exprtype(expr->subscript_expr.expr))->type_kind == TYPE_POINTER)
					{
						return expr_subscript_addr_is_runtime_constant(expr);
					}
					goto RETRY;
				case UNARYOP_NEG:
				case UNARYOP_BITNEG:
				case UNARYOP_NOT:
					return expr_is_runtime_constant_recursive(expr->unary_expr.expr, false);
				case UNARYOP_PLUS:
					expr = expr->unary_expr.expr;
					goto RETRY;
				case UNARYOP_INC:
				case UNARYOP_DEC:
					return false;
			}
			UNREACHABLE
		case EXPR_COMPILER_CONST:
			// Not foldable
			return false;
		case EXPR_CT_FEATURE:
		case EXPR_TYPEINFO:
		case EXPR_HASH_IDENT:
		case EXPR_POISONED:
		case EXPR_ASM:
		case EXPR_SUBSCRIPT_ASSIGN:
		case EXPR_NAMED_ARGUMENT:
		case EXPR_NAMED_EVAL_ARGUMENT:
		case EXPR_CONTRACT:
			UNREACHABLE
	}
	UNREACHABLE
}


static inline bool expr_list_is_runtime_constant(Expr **exprs, bool allow_ref_global)
{
	FOREACH(Expr *, expr, exprs)
	{
		if (!expr_is_runtime_constant_recursive(expr, allow_ref_global) || IS_OPTIONAL(expr)) return false;
	}
	return true;
}

static bool expr_subscript_addr_is_runtime_constant(Expr *subscript)
{
	if (!expr_is_const(exprptr(subscript->subscript_expr.index.expr))) return false;
	Expr *parent = exprptr(subscript->subscript_expr.expr);
	switch (type_flatten(parent->type)->type_kind)
	{
		case TYPE_POINTER:
			return expr_is_runtime_const(parent);
		case TYPE_SLICE:
			return false;
		default:
			return expr_addr_is_runtime_constant(parent);
	}
}

static bool expr_addr_is_runtime_constant(Expr *inner)
{
	if (IS_OPTIONAL(inner)) return false;
RETRY:;
	switch (inner->expr_kind)
	{
		case UNRESOLVED_EXPRS:
			UNREACHABLE
		case EXPR_ACCESS_RESOLVED:
			inner = inner->access_resolved_expr.parent;
			goto RETRY;
		case EXPR_SUBSCRIPT:
			return expr_subscript_addr_is_runtime_constant(inner);
		case EXPR_UNARY:
			if (inner->unary_expr.operator != UNARYOP_DEREF) return false;
			return expr_is_runtime_const(inner->unary_expr.expr);
		case EXPR_CONST:
		case EXPR_INITIALIZER_LIST:
		case EXPR_DESIGNATED_INITIALIZER_LIST:
			// We can't create temporaries as const locally or making them into compile time constants.
			return expr_is_runtime_const(inner);
		case EXPR_IDENTIFIER:
		{
			// The address of an identifier is side effect free.
			Decl *decl = inner->ident_expr;
			return decl_is_global_ref(decl);
		}
		default:
			return false;
	}
}

void expr_rewrite_two(Expr *original, Expr *first, Expr *second)
{
	original->expr_kind = EXPR_TWO;
	original->two_expr.first = first;
	original->two_expr.last = second;
	original->resolve_status = RESOLVE_NOT_DONE;
}

Expr *expr_new_two(Expr *first, Expr *second)
{
	Expr *expr = expr_new_expr(EXPR_TWO, first);
	expr->two_expr.first = first;
	expr->two_expr.last = second;
	return expr;
}

void expr_insert_addr(Expr *original)
{
	ASSERT(original->resolve_status == RESOLVE_DONE);
	Type *type = original->type;
	bool optional = type_is_optional(type);
	Type *new_type = type_add_optional(type_get_ptr(type_no_optional(type)), optional);
	if (original->expr_kind == EXPR_UNARY && original->unary_expr.operator == UNARYOP_DEREF)
	{
		*original = *original->unary_expr.expr;
		original->type = new_type;
		return;
	}
	Expr *inner = expr_copy(original);
	original->expr_kind = EXPR_UNARY;
	original->type = new_type;
	original->unary_expr = (ExprUnary) { .operator = UNARYOP_ADDR, .expr = inner, .no_wrap = false, .no_read = false };
}


Expr *expr_generate_decl(Decl *decl, Expr *assign)
{
	ASSERT(decl->decl_kind == DECL_VAR);
	ASSERT(decl->var.init_expr == NULL);
	Expr *expr_decl = expr_new(EXPR_DECL, decl->loc);
	expr_decl->decl_expr = decl;
	if (!assign) decl->var.no_init = true;
	decl->var.init_expr = assign;
	expr_decl->type = decl->type;
	ASSERT(decl->type);
	ASSERT(assign->type);
	return expr_decl;
}

static inline ConstInitializer *initializer_for_index(ConstInitializer *initializer, ArrayIndex index, bool from_back)
{
	switch (initializer->kind)
	{
		case CONST_INIT_ZERO:
		case CONST_INIT_STRUCT:
		case CONST_INIT_UNION:
		case CONST_INIT_VALUE:
			return initializer;
		case CONST_INIT_ARRAY_FULL:
		{
			int len = vec_size(initializer->init_array_full);
			if (from_back)
			{
				if (index > len || !index) return NULL;
				index = len - index;
			}
			return initializer->init_array_full[index];
		}
		case CONST_INIT_ARRAY:
		{
			if (from_back)
			{
				ArrayIndex len = initializer->type->array.len;
				if (index > len || !index) return NULL;
				index = len - index;
			}
			FOREACH(ConstInitializer *, init, initializer->init_array.elements)
			{
				ASSERT(init->kind == CONST_INIT_ARRAY_VALUE);
				if (init->init_array_value.index == index) return init->init_array_value.element;
			}
			return NULL;
		}
		case CONST_INIT_ARRAY_VALUE:
			UNREACHABLE
	}
	UNREACHABLE
}

void expr_rewrite_to_const_zero(Expr *expr, Type *type)
{
	expr->expr_kind = EXPR_CONST;
	Type *canonical = type->canonical;
	switch (canonical->type_kind)
	{
		case TYPE_POISONED:
		case TYPE_VOID:
		case TYPE_INFERRED_VECTOR:
		case TYPE_WILDCARD:
			UNREACHABLE_VOID
		case ALL_INTS:
			expr_rewrite_const_int(expr, type, 0);
			return;
		case ALL_FLOATS:
			expr_rewrite_const_float(expr, type, 0);
			break;
		case TYPE_BOOL:
			expr_rewrite_const_bool(expr, type, false);
			return;
		case TYPE_POINTER:
		case TYPE_ANY:
		case TYPE_INTERFACE:
		case TYPE_TYPEID:
		case TYPE_FUNC_PTR:
			expr_rewrite_const_null(expr, type);
			return;
		case TYPE_ANYFAULT:
			expr->const_expr.const_kind = CONST_FAULT;
			expr->const_expr.fault = NULL;
			expr->resolve_status = RESOLVE_DONE;
			break;
		case TYPE_CONSTSET:
			expr_rewrite_to_const_zero(expr, type_flatten(type));
			cast_no_check(expr, type, false);
			return;
		case TYPE_ENUM:
			expr->const_expr.const_kind = CONST_ENUM;
			ASSERT(canonical->decl->resolve_status == RESOLVE_DONE);
			expr->const_expr.enum_val = canonical->decl->enums.values[0];
			expr->resolve_status = RESOLVE_DONE;
			break;
		case TYPE_FUNC_RAW:
		case TYPE_ALIAS:
		case TYPE_OPTIONAL:
		case TYPE_TYPEINFO:
		case TYPE_MEMBER:
		case TYPE_REFLECTION:
		case TYPE_INFERRED_ARRAY:
		case TYPE_FLEXIBLE_ARRAY:
			UNREACHABLE_VOID
		case TYPE_UNTYPEDLIST:
			expr->const_expr.const_kind = CONST_UNTYPED_LIST;
			expr->const_expr.untyped_list = NULL;
			expr->resolve_status = RESOLVE_DONE;
			break;
		case TYPE_SLICE:
			expr_rewrite_const_empty_slice(expr, type);
			return;
		case TYPE_STRUCT:
		case TYPE_UNION:
		case TYPE_BITSTRUCT:
		case TYPE_ARRAY:
		case VECTORS:
			expr_rewrite_const_initializer(expr, type, const_init_new_zero(type));
			return;
		case TYPE_TYPEDEF:
			expr_rewrite_to_const_zero(expr, canonical->decl->distinct->type);
			break;
	}
	expr->type = type;
}

Expr *expr_from_const_expr_at_index(Expr *expr, ArrayIndex index)
{
	ExprConst *expr_const = &expr->const_expr;
	switch (expr_const->const_kind)
	{
		case CONST_FAULT:
		case CONST_FLOAT:
		case CONST_INTEGER:
		case CONST_BOOL:
		case CONST_ENUM:
		case CONST_POINTER:
		case CONST_TYPEID:
		case CONST_REF:
		case CONST_MEMBER:
		case CONST_REFLECTION:
			UNREACHABLE
		case CONST_BYTES:
		case CONST_STRING:
		{
			uint8_t c = expr_const->bytes.ptr[index];
			Type *indexed = type_get_indexed_type(expr->type);
			return expr_new_const_int(expr->loc, indexed, c);
		}
		case CONST_UNTYPED_LIST:
			return copy_expr_single(expr_const->untyped_list[index]);
		case CONST_SLICE:
		{
			Expr *val = expr_new_expr(EXPR_CONST, expr);
			if (!expr_rewrite_to_const_initializer_index(expr->type, expr_const->slice_init, val, index, false)) return poisoned_expr;
			return val;
		}
		case CONST_INITIALIZER:
		{
			Expr *val = expr_new_expr(EXPR_CONST, expr);
			if (!expr_rewrite_to_const_initializer_index(expr->type, expr_const->initializer, val, index, false)) return poisoned_expr;
			return val;
		}
	}
	UNREACHABLE
}
bool expr_rewrite_to_const_initializer_index(Type *list_type, ConstInitializer *list, Expr *result, int index, bool from_back)
{
	ConstInitializer *initializer = initializer_for_index(list, index, from_back);
	ConstInitType kind = initializer ? initializer->kind : CONST_INIT_ZERO;
	switch (kind)
	{
		case CONST_INIT_ZERO:
		{
			Type *indexed_type = type_get_indexed_type(list_type);
			if (!indexed_type) return false;
			expr_rewrite_to_const_zero(result, indexed_type);
			return true;
		}
		case CONST_INIT_STRUCT:
		case CONST_INIT_UNION:
		case CONST_INIT_ARRAY:
		case CONST_INIT_ARRAY_FULL:
		case CONST_INIT_ARRAY_VALUE:
			return false;
		case CONST_INIT_VALUE:
			assert(initializer);
			expr_replace(result, initializer->init_value);
			return true;
	}
	UNREACHABLE
}

// Determine if the expression has side effects
// Note! This is not the same as it being const.
bool expr_is_pure(Expr *expr)
{
	if (!expr) return true;
	switch (expr->expr_kind)
	{
		case UNRESOLVED_EXPRS:
		case EXPR_CONTRACT:
			UNREACHABLE
		case EXPR_BUILTIN:
		case EXPR_BENCHMARK_HOOK:
		case EXPR_TEST_HOOK:
			return false;
		case EXPR_MAKE_SLICE:
			return expr_is_pure(expr->make_slice_expr.ptr);
		case EXPR_MAKE_ANY:
			return expr_is_pure(expr->make_any_expr.inner) && expr_is_pure(expr->make_any_expr.typeid);
		case EXPR_PTR_ACCESS:
		case EXPR_VECTOR_TO_ARRAY:
		case EXPR_SLICE_TO_VEC_ARRAY:
		case EXPR_SCALAR_TO_VECTOR:
		case EXPR_ENUM_FROM_ORD:
		case EXPR_INT_TO_FLOAT:
		case EXPR_INT_TO_PTR:
		case EXPR_PTR_TO_INT:
		case EXPR_FLOAT_TO_INT:
		case EXPR_SLICE_LEN:
		case EXPR_DISCARD:
		case EXPR_VECTOR_FROM_ARRAY:
		case EXPR_RVALUE:
		case EXPR_RECAST:
		case EXPR_ADDR_CONVERSION:
		case EXPR_MAYBE_DEREF:
			return expr_is_pure(expr->inner_expr);
		case EXPR_INT_TO_BOOL:
			return expr_is_pure(expr->int_to_bool_expr.inner);
		case EXPR_EXT_TRUNC:
			return expr_is_pure(expr->ext_trunc_expr.inner);
		case EXPR_SWIZZLE:
			return exprid_is_pure(expr->swizzle_expr.parent);
		case EXPR_BUILTIN_ACCESS:
			return exprid_is_pure(expr->builtin_access_expr.inner);
		case EXPR_POINTER_OFFSET:
			return exprid_is_pure(expr->pointer_offset_expr.ptr) && exprid_is_pure(expr->pointer_offset_expr.offset);
		case EXPR_COMPILER_CONST:
		case EXPR_CONST:
		case EXPR_TYPECALL:
		case EXPR_CT_FEATURE:
		case EXPR_CT_DEFINED:
		case EXPR_CT_EVAL:
		case EXPR_CT_REFLECT:
		case EXPR_IDENTIFIER:
		case EXPR_LAMBDA:
		case EXPR_NOP:
		case EXPR_OPERATOR_CHARS:
		case EXPR_RETVAL:
		case EXPR_STRINGIFY:
		case EXPR_TYPEINFO:
		case EXPR_LAST_FAULT:
		case EXPR_MEMBER_GET:
		case EXPR_MEMBER_SET:
			return true;
		case EXPR_TWO:
			return expr_is_pure(expr->two_expr.first) && expr_is_pure(expr->two_expr.last);
		case EXPR_BITASSIGN:
			return false;
		case EXPR_BINARY:
			// Anything with assignment is impure, otherwise true if sub expr are pure.
			if (expr->binary_expr.operator >= BINARYOP_ASSIGN) return false;
			return exprid_is_pure(expr->binary_expr.right) && exprid_is_pure(expr->binary_expr.left);
		case EXPR_UNARY:
			switch (expr->unary_expr.operator)
			{
				case UNARYOP_INC:
				case UNARYOP_DEC:
				case UNARYOP_TADDR:
					// ++ -- &&1
					return false;
				case UNARYOP_ERROR:
				case UNARYOP_DEREF:
				case UNARYOP_ADDR:
				case UNARYOP_NEG:
				case UNARYOP_BITNEG:
				case UNARYOP_NOT:
				case UNARYOP_PLUS:
					return expr_is_pure(expr->unary_expr.expr);
			}
			UNREACHABLE
		case EXPR_BITACCESS:
		case EXPR_ACCESS_RESOLVED:
			// All access is pure if the parent is pure.
			return expr_is_pure(expr->access_resolved_expr.parent);
		case EXPR_POISONED:
			UNREACHABLE
		case EXPR_CALL:
		case EXPR_CATCH:
		case EXPR_COND:
		case EXPR_DECL:
		case EXPR_DESIGNATED_INITIALIZER_LIST:
		case EXPR_DESIGNATOR:
		case EXPR_FORCE_UNWRAP:
		case EXPR_HASH_IDENT:
		case EXPR_INITIALIZER_LIST:
		case EXPR_MACRO_BLOCK:
		case EXPR_MACRO_BODY_EXPANSION:
		case EXPR_NAMED_ARGUMENT:
		case EXPR_NAMED_EVAL_ARGUMENT:
		case EXPR_OPTIONAL:
		case EXPR_POST_UNARY:
		case EXPR_SLICE_ASSIGN:
		case EXPR_SLICE_COPY:
		case EXPR_SPLAT:
		case EXPR_SUBSCRIPT_ASSIGN:
		case EXPR_THROW_HANDLING:
		case EXPR_TRY:
		case EXPR_TRY_UNWRAP_CHAIN:
			return false;
		case EXPR_EXPRESSION_LIST:
		{
			FOREACH(Expr *, e, expr->expression_list)
			{
				if (!expr_is_pure(e)) return false;
			}
			return true;
		}
		case EXPR_TYPEID_INFO:
			return exprid_is_pure(expr->typeid_info_expr.parent);
		case EXPR_SLICE:
			if (!exprid_is_pure(expr->slice_expr.expr)) return false;
			switch (expr->slice_expr.range.range_type)
			{
				case RANGE_SINGLE_ELEMENT:
					UNREACHABLE
				case RANGE_CONST_RANGE:
					return true;
				case RANGE_CONST_END:
				case RANGE_CONST_LEN:
					return exprid_is_pure(expr->slice_expr.range.start);
				case RANGE_DYNAMIC:
					return exprid_is_pure(expr->slice_expr.range.start)
					       && exprid_is_pure(expr->slice_expr.range.end);
			}
			UNREACHABLE
		case EXPR_SUBSCRIPT:
		case EXPR_SUBSCRIPT_ADDR:
			return exprid_is_pure(expr->subscript_expr.expr)
				   && exprid_is_pure(expr->subscript_expr.index.expr);
		case EXPR_TERNARY:
			return exprid_is_pure(expr->ternary_expr.cond)
				   && exprid_is_pure(expr->ternary_expr.else_expr)
				   && exprid_is_pure(expr->ternary_expr.then_expr);
		case EXPR_ASM:
			return false;
		case EXPR_DEFAULT_ARG:
			return expr_is_pure(expr->default_arg_expr.inner);
	}
	UNREACHABLE
}


bool expr_is_simple(Expr *expr, bool to_float)
{
	RETRY:
	switch (expr->expr_kind)
	{
		case EXPR_TERNARY:
			return exprid_is_simple(expr->ternary_expr.else_expr, to_float) && exprid_is_simple(expr->ternary_expr.then_expr, to_float);
		case EXPR_THROW_HANDLING:
			expr = expr->throw_handling_expr.inner;
			goto RETRY;
		default:
			return true;
		case EXPR_BINARY:
			switch (expr->binary_expr.operator)
			{
				case BINARYOP_DIV:
					if (to_float) return false;
					FALLTHROUGH;
				case BINARYOP_MOD:
				case BINARYOP_ELSE:
				case BINARYOP_BIT_AND:
				case BINARYOP_BIT_OR:
				case BINARYOP_BIT_XOR:
					return exprid_is_simple(expr->binary_expr.left, to_float) && exprid_is_simple(expr->binary_expr.right, to_float);
				case BINARYOP_AND:
				case BINARYOP_OR:
				case BINARYOP_GT:
				case BINARYOP_GE:
				case BINARYOP_LT:
				case BINARYOP_LE:
				case BINARYOP_NE:
				case BINARYOP_EQ:
				case BINARYOP_VEC_GT:
				case BINARYOP_VEC_GE:
				case BINARYOP_VEC_LT:
				case BINARYOP_VEC_LE:
				case BINARYOP_VEC_NE:
				case BINARYOP_VEC_EQ:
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
					return true;
				case BINARYOP_SHL:
				case BINARYOP_SHR:
					return to_float;
				default:
					return false;
			}
			UNREACHABLE
		case EXPR_UNARY:
			switch (expr->unary_expr.operator)
			{
				case UNARYOP_BITNEG:
					return to_float;
				case UNARYOP_NEG:
					return false;
				default:
					return true;
			}
			UNREACHABLE
	}
	UNREACHABLE
}

Expr *expr_new_binary(SourceLocId loc, Expr *left, Expr *right, BinaryOp op)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = EXPR_BINARY;
	expr->loc = loc;
	expr->binary_expr.operator = op;
	expr->binary_expr.left = exprid(left);
	expr->binary_expr.right = exprid(right);
	return expr;
}

Expr *expr_new_cond(Expr *expr)
{
	Expr *cond = expr_new(EXPR_COND, expr->loc);
	vec_add(cond->cond_expr, expr);
	return cond;
}

Expr *expr_new_loc(ExprKind kind, SourceLoc *start)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = kind;
	expr->loc = make_loc(*start);
	return expr;
}
Expr *expr_new(ExprKind kind, SourceLocId start)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = kind;
	expr->loc = start;
	return expr;
}

Expr *expr_new_const_int(SourceLocId loc, Type *type, uint64_t v)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = EXPR_CONST;
	expr->loc = loc;
	expr->type = type;
	TypeKind kind = type_flatten(type)->type_kind;
	expr->const_expr.ixx.i.high = 0;
	if (type_kind_is_signed(kind))
	{
		if (v > (uint64_t)INT64_MAX) expr->const_expr.ixx.i.high = UINT64_MAX;
	}
	expr->const_expr.ixx.i.low = v;
	expr->const_expr.ixx.type = kind;
	expr->const_expr.is_character = false;
	expr->const_expr.const_kind = CONST_INTEGER;
	expr->resolve_status = RESOLVE_DONE;
	return expr;
}

Expr *expr_new_const_float(SourceLocId loc, Type *type, Real v)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = EXPR_CONST;
	expr->loc = loc;
	expr->type = type;
	TypeKind kind = type_flatten(type)->type_kind;
	expr->const_expr.fxx.f = v;
	expr->const_expr.fxx.type = kind;
	expr->const_expr.const_kind = CONST_FLOAT;
	expr->resolve_status = RESOLVE_DONE;
	return expr;
}

Expr *expr_new_const_typeid(SourceLocId loc, Type *type)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = EXPR_CONST;
	expr->loc = loc;
	expr->type = type_typeid;
	expr->const_expr.const_kind = CONST_TYPEID;
	expr->const_expr.typeid = type;
	expr->resolve_status = RESOLVE_DONE;
	return expr;
}

Expr *expr_new_expr_list_resolved(SourceLocId loc, Type *type, Expr **expressions)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = EXPR_EXPRESSION_LIST;
	expr->loc = loc;
	expr->type = type;
	expr->resolve_status = RESOLVE_DONE;
	expr->expression_list = expressions;
	return expr;
}
Expr *expr_new_const_initializer(SourceLocId loc, Type *type, ConstInitializer *initializer)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = EXPR_CONST;
	expr->loc = loc;
	expr->type = type;
	expr->const_expr.initializer = initializer;
	expr->const_expr.const_kind = CONST_INITIALIZER;
	expr->resolve_status = RESOLVE_DONE;
	return expr;
}

Expr *expr_new_const_bool(SourceLocId loc, Type *type, bool value)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = EXPR_CONST;
	expr->loc = loc;
	expr->type = type;
	ASSERT(type_flatten(type)->type_kind == TYPE_BOOL);
	expr->const_expr.b = value;
	expr->const_expr.const_kind = CONST_BOOL;
	expr->resolve_status = RESOLVE_DONE;
	return expr;
}



Expr *expr_new_const_null(SourceLocId loc, Type *type)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = EXPR_CONST;
	expr->loc = loc;
	expr->type = type;
	ASSERT(type_flatten(type)->type_kind == TYPE_POINTER);
	expr->const_expr.ptr = 0;
	expr->const_expr.const_kind = CONST_POINTER;
	expr->resolve_status = RESOLVE_DONE;
	return expr;
}

Expr *expr_new_const_string(SourceLocId loc, const char *string)
{
	Expr *expr = expr_calloc();
	expr->expr_kind = EXPR_CONST;
	expr->loc = loc;
	expr->type = type_string;
	expr->const_expr.const_kind = CONST_STRING;
	expr->const_expr.bytes.ptr = string;
	expr->const_expr.bytes.len = strlen(string);
	expr->resolve_status = RESOLVE_DONE;
	return expr;
}

void expr_rewrite_to_builtin_access(Expr *expr, Expr *parent, BuiltinAccessKind kind, Type *type)
{
	expr->expr_kind = EXPR_BUILTIN_ACCESS;
	expr->builtin_access_expr.kind = kind;
	expr->builtin_access_expr.inner = exprid(parent);
	expr->type = type_add_optional(type, IS_OPTIONAL(parent));
	expr->resolve_status = RESOLVE_DONE;
}


Expr *expr_variable(Decl *decl)
{
	if (decl->resolve_status == RESOLVE_DONE)
	{
		Expr *expr = expr_new(EXPR_IDENTIFIER, decl->loc);
		expr_resolve_ident(expr, decl);
		return expr;
	}
	Expr *expr = expr_new(EXPR_UNRESOLVED_IDENTIFIER, decl->loc);
	expr->unresolved_ident_expr = (ExprUnresolvedIdentifier) { .ident = decl->name };
	expr->resolve_status = RESOLVE_NOT_DONE;
	return expr;
}

void expr_rewrite_const_ref(Expr *expr_to_rewrite, Decl *decl)
{
	expr_to_rewrite->const_expr = (ExprConst) {
			.global_ref = decl,
			.const_kind = CONST_REF
	};
	expr_to_rewrite->expr_kind = EXPR_CONST;
}

void expr_rewrite_const_string(Expr *expr_to_rewrite, const char *string, ArrayIndex len)
{
	expr_to_rewrite->expr_kind = EXPR_CONST;
	expr_to_rewrite->const_expr.const_kind = CONST_STRING;
	expr_to_rewrite->const_expr.bytes.ptr = (char *)string;
	expr_to_rewrite->const_expr.bytes.len = len;
	expr_to_rewrite->resolve_status = RESOLVE_DONE;
	expr_to_rewrite->type = type_string;
}

void expr_rewrite_const_string_from_raw(Expr *expr_to_rewrite, const char *string)
{
	expr_rewrite_const_string(expr_to_rewrite, string, (ArrayIndex)strlen(string));
}

void expr_rewrite_to_binary(Expr *expr_to_rewrite, Expr *left, Expr *right, BinaryOp op)
{
	expr_to_rewrite->binary_expr = (ExprBinary) { .operator = op, .left = exprid(left), .right = exprid(right), .grouped = false };
	expr_to_rewrite->expr_kind = EXPR_BINARY;
}
