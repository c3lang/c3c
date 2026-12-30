// Copyright (c) 2019-2025 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by the GNU LGPLv3.0 license
// a copy of which can be found in the LICENSE file.

#include "llvm_codegen_internal.h"
#include <math.h>


static LLVMValueRef llvm_emit_coerce_alignment(GenContext *c, BEValue *be_value, AlignSize target_alignment, AlignSize *resulting_alignment);
static inline LLVMValueRef llvm_const_low_bitmask(GenContext *c, LLVMTypeRef type, int type_bits, int low_bits);
static inline LLVMValueRef llvm_update_vector(GenContext *c, LLVMValueRef vector, LLVMValueRef value, ArrayIndex index);
static inline void llvm_emit_expression_list_expr(GenContext *c, BEValue *be_value, Expr *expr);
static void llvm_emit_call_contracts(GenContext *c, Expr *expr);
static LLVMValueRef llvm_emit_dynamic_search(GenContext *c, LLVMValueRef type_id_ptr, const char *selector);
static inline void llvm_emit_bitassign_array(GenContext *c, LLVMValueRef result, BEValue parent, Decl *parent_decl, Decl *member);
static inline void llvm_emit_builtin_access(GenContext *c, BEValue *be_value, Expr *expr);
static inline void llvm_emit_const_initialize_reference(GenContext *c, BEValue *ref, Expr *expr);
static void llvm_emit_swizzle_from_value(GenContext *c, LLVMValueRef vector_value, BEValue *value, Expr *expr);
static inline void llvm_emit_optional(GenContext *c, BEValue *be_value, Expr *expr);
static inline void llvm_emit_inc_dec_change(GenContext *c, BEValue *addr, BEValue *after, BEValue *before, Expr *expr, int diff,
                         bool allow_wrap);
static inline void llvm_emit_initialize_reference(GenContext *c, BEValue *ref, Expr *expr);
static inline void llvm_emit_initialize_reference_bitstruct(GenContext *c, BEValue *ref, Decl *bitstruct, Expr** elements);
static inline void llvm_emit_initialize_reference_list(GenContext *c, BEValue *ref, Expr *expr);
static inline void llvm_emit_initialize_reference_vector(GenContext *c, BEValue *ref, Type *real_type, Expr **elements);
static inline void llvm_emit_initializer_list_expr(GenContext *c, BEValue *value, Expr *expr);
static inline void llvm_emit_macro_block(GenContext *c, BEValue *be_value, Expr *expr);
static inline void llvm_emit_post_inc_dec(GenContext *c, BEValue *value, Expr *expr, int diff, bool allow_wrap);
static inline void llvm_emit_pre_inc_dec(GenContext *c, BEValue *value, Expr *expr, int diff, bool allow_wrap);
static inline void llvm_emit_return_block(GenContext *c, BEValue *be_value, Type *type, AstId current, BlockExit **block_exit);
static inline void llvm_emit_subscript_addr_with_base(GenContext *c, BEValue *result, BEValue *parent, BEValue *index, SourceLocId loc);
static inline void llvm_emit_try_unwrap(GenContext *c, BEValue *value, Expr *expr);
static inline void llvm_emit_vector_initializer_list(GenContext *c, BEValue *value, Expr *expr);
static inline void llvm_extract_bitvalue_from_array(GenContext *c, BEValue *be_value, Decl *member, Decl *parent_decl);
static inline void llvm_emit_type_from_any(GenContext *c, BEValue *be_value);
static void llvm_convert_vector_comparison(GenContext *c, BEValue *be_value, LLVMValueRef val,
                                           bool is_equals);
static void llvm_emit_vec_comp(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs, BinaryOp binary_op, Type *type);
static void llvm_emit_any_pointer(GenContext *c, BEValue *any, BEValue *pointer);
static void llvm_emit_binary(GenContext *c, BEValue *be_value, Expr *expr, BEValue *lhs_loaded, BinaryOp binary_op);
static void llvm_emit_call_expr(GenContext *c, BEValue *result_value, Expr *expr, BEValue *target);
static void llvm_emit_const_expr(GenContext *c, BEValue *be_value, Expr *expr);
static void llvm_emit_initialize_designated_element(GenContext *c, BEValue *ref, Type *type, AlignSize offset, DesignatorElement** current, DesignatorElement **last, Expr *expr, BEValue *emitted_value);
static void llvm_emit_macro_body_expansion(GenContext *c, BEValue *value, Expr *body_expr);
static void llvm_emit_post_unary_expr(GenContext *context, BEValue *be_value, Expr *expr);
static void llvm_emit_unary_expr(GenContext *c, BEValue *value, Expr *expr);
static inline void llvm_emit_memcmp(GenContext *c, BEValue *be_value, LLVMValueRef ptr, LLVMValueRef other_ptr, LLVMValueRef size);
static LLVMTypeRef llvm_find_inner_struct_type_for_coerce(GenContext *c, LLVMTypeRef type, ByteSize dest_size);
static void llvm_expand_type_to_args(GenContext *context, Type *param_type, LLVMValueRef expand_ptr, LLVMValueRef *args, int *arg_count_ref, AlignSize alignment);
static inline void llvm_emit_initialize_reference_designated_bitstruct(GenContext *c, BEValue *ref, Decl *bitstruct, Expr **elements, Expr *splat);
INLINE LLVMValueRef llvm_emit_bitstruct_value_update(GenContext *c, LLVMValueRef current_val, TypeSize bits, LLVMTypeRef bitstruct_type, Decl *member, LLVMValueRef val);
INLINE void llvm_emit_initialize_reference_bitstruct_array(GenContext *c, BEValue *ref, Decl *bitstruct, Expr** elements);
#define MAX_AGG 16

INLINE LLVMValueRef llvm_const_size(GenContext *c, uint64_t size)
{
	return LLVMConstInt(c->size_type, size, false);
}

/**
 * Emit an expression into a value (as opposed to the address)
 * @param c the current context
 * @param expr the expression to emit
 * @return the LLVM value.
 */
LLVMValueRef llvm_emit_expr_to_rvalue(GenContext *c, Expr *expr)
{
	BEValue value;
	llvm_emit_expr(c, &value, expr);
	llvm_value_rvalue(c, &value);
	return llvm_value_raw(value);
}

LLVMValueRef llvm_emit_exprid_to_rvalue(GenContext *c, ExprId expr_id)
{
	BEValue value;
	llvm_emit_exprid(c, &value, expr_id);
	llvm_value_rvalue(c, &value);
	return llvm_value_raw(value);
}

void llvm_emit_assume_true(GenContext *c, BEValue *assume_true)
{
	ASSERT(llvm_value_is_bool(assume_true));
	LLVMValueRef value = llvm_value_raw(*assume_true);
	llvm_emit_call_intrinsic(c, intrinsic_id.assume, NULL, 0, &value, 1);
}

LLVMValueRef llvm_emit_expect_false(GenContext *c, BEValue *expect_false)
{
	ASSERT(llvm_value_is_bool(expect_false));
	LLVMValueRef values[2] = { llvm_value_raw(*expect_false), LLVMConstNull(c->bool_type) };
	return llvm_emit_call_intrinsic(c, intrinsic_id.expect, &c->bool_type, 1, values, 2);
}

LLVMValueRef llvm_emit_expect_raw(GenContext *c, LLVMValueRef expect_true)
{
	LLVMValueRef values[2] = { expect_true, LLVMConstInt(c->bool_type, 1, false) };
	return llvm_emit_call_intrinsic(c, intrinsic_id.expect, &c->bool_type, 1, values, 2);
}

static Expr *expr_remove_recast(Expr *expr)
{
	Type *main_type = type_lowering(expr->type);
	while (expr->expr_kind == EXPR_RECAST && main_type == type_lowering(expr->inner_expr->type))
	{
		expr = expr->inner_expr;
	}
	return expr;
}

BEValue llvm_emit_assign_expr(GenContext *c, BEValue *ref, Expr *ref_expr, Expr *expr, LLVMValueRef optional, bool is_init)
{
	ASSERT(ref_expr || llvm_value_is_addr(ref));

	expr = expr_remove_recast(expr);

	// Special optimization of handling of optional
	if (expr->expr_kind == EXPR_OPTIONAL)
	{
		assert(!ref_expr);
		PUSH_CLEAR_CATCH();

		BEValue result;
		// Emit the fault type.
		llvm_emit_expr(c, &result, expr->inner_expr);

		llvm_value_rvalue(c, &result);

		assert((optional || !IS_OPTIONAL(expr)) && "Assumed an optional address if it's an optional expression.");


		LLVMValueRef err_val = llvm_value_raw(result);
		// Store it in the optional
		llvm_store_to_ptr(c, optional, &result);
		// Set the result to an undef value
		llvm_value_set(&result, llvm_get_undef(c, ref->type), ref->type);

		POP_CATCH();

		// If we had a catch block outside then we want to jump to that exit.
		if (c->catch.block) llvm_emit_jump_to_optional_exit(c, err_val);

		// This return value will not be used.
		return result;
	}

	PUSH_CATCH();

	LLVMBasicBlockRef assign_block = NULL;
	LLVMBasicBlockRef rejump_block = NULL;

	if (IS_OPTIONAL(expr))
	{
		assert(!ref_expr);
		assign_block = llvm_basic_block_new(c, "after_assign");
		ASSERT(optional);
		if (c->catch.fault)
		{
			c->catch.block = rejump_block = llvm_basic_block_new(c, "optional_assign_jump");
		}
		else
		{
			c->catch.block = assign_block;
		}
		c->catch.fault = optional;
	}
	else
	{
		c->catch = NO_CATCH;
	}

	BEValue value;
	if (type_flat_is_vector(expr->type))
	{
		llvm_emit_expr(c, &value, expr);
		if (ref_expr) llvm_emit_expr(c, ref, ref_expr);
		llvm_store(c, ref, &value);
	}
	else if (expr_is_const_initializer(expr))
	{
		if (ref_expr) llvm_emit_expr(c, ref, ref_expr);
		llvm_emit_const_initialize_reference(c, ref, expr);
		value = *ref;
	}
	else if (expr_is_init_list(expr))
	{
		if (is_init)
		{
			assert(!ref_expr);
			llvm_emit_initialize_reference(c, ref, expr);
		}
		else
		{
			Type *type = ref_expr ? type_lowering(ref_expr->type) : ref->type;

			BEValue val = llvm_emit_alloca_b(c, type, ".assign_list");
			llvm_emit_initialize_reference(c, &val, expr);
			if (ref_expr) llvm_emit_expr(c, ref, ref_expr);
			ASSERT(!llvm_is_global_eval(c));
			if (!c->current_block)
			{
				llvm_value_set_empty(ref);
				return *ref;
			}
			llvm_store(c, ref, &val);
		}
		value = *ref;
	}
	else
	{
		if (expr->expr_kind == EXPR_CALL)
		{
			llvm_emit_call_expr(c, &value, expr, ref_expr ? NULL : ref);
			if (ref_expr) llvm_emit_expr(c, ref, ref_expr);
		}
		else
		{
			llvm_emit_expr(c, &value, expr);
			if (ref_expr && c->current_block) llvm_emit_expr(c, ref, ref_expr);
		}
		if (!c->current_block) goto AFTER_STORE;
		if (value.type == type_void)
		{
			value = *ref;
		}
		else
		{
			llvm_store(c, ref, &value);
		}
	}

	if (optional && c->current_block)
	{
		llvm_store_to_ptr_raw(c, optional, llvm_get_zero(c, type_fault), type_fault);
	}
AFTER_STORE:;
	POP_CATCH();

	if (assign_block)
	{
		assert(!ref_expr);
		llvm_emit_br(c, assign_block);
		if (rejump_block)
		{
			llvm_emit_block(c, rejump_block);
			LLVMValueRef error = llvm_load_abi_alignment(c, type_fault, optional, "reload_err");
			llvm_store_to_ptr_raw(c, c->catch.fault, error, type_fault);
			llvm_emit_br(c, c->catch.block);
		}
		llvm_emit_block(c, assign_block);
	}

	return value;
}

static void llvm_convert_vector_comparison(GenContext *c, BEValue *be_value, LLVMValueRef val,
                                           bool is_equals)
{
	LLVMTypeRef llvm_type = LLVMTypeOf(val);
	unsigned intrinsic = is_equals ? intrinsic_id.vector_reduce_and : intrinsic_id.vector_reduce_or;
	LLVMValueRef result = llvm_emit_call_intrinsic(c, intrinsic, &llvm_type, 1, &val, 1);
	llvm_value_set(be_value, result, type_bool);
}

static LLVMValueRef llvm_emit_coerce_alignment(GenContext *c, BEValue *be_value, AlignSize target_alignment, AlignSize *resulting_alignment)
{
	// If we are loading something with greater alignment than what we have, we cannot directly memcpy.
	if (!llvm_value_is_addr(be_value) || be_value->alignment < target_alignment)
	{
		// COERCE UPDATE bitcast removed, check for ways to optimize
		BEValue target = llvm_emit_alloca_b_realign(c, be_value->type, target_alignment, "coerce");
		llvm_store(c, &target, be_value);
		*resulting_alignment = target_alignment;
		return llvm_value_raw(target);
	}
	*resulting_alignment = be_value->alignment;
	return llvm_value_raw(*be_value);
}

/**
 * Emit a two value aggregate { value1, value2 }. If the values are constant, emit this
 * as a constant, otherwise generate two inserts.
 *
 * @param c the context
 * @param type the type of the aggregate
 * @param value1 the first value
 * @param value2 the second value
 * @return the resulting aggregate
 */
LLVMValueRef llvm_emit_aggregate_two(GenContext *c, Type *type, LLVMValueRef value1, LLVMValueRef value2)
{
	bool is_constant = llvm_is_const(value1) && llvm_is_const(value2);
	if (is_constant)
	{
		LLVMValueRef two[2] = { value1, value2 };
		return llvm_get_struct_of_type(c, type, two, 2);
	}
	LLVMValueRef result = llvm_get_undef(c, type);
	result = llvm_emit_insert_value(c, result, value1, 0);
	return llvm_emit_insert_value(c, result, value2, 1);
}

/**
 * Return a value as an aggregate,
 * @param c the context
 * @param value the BEValue to set.
 * @param type the type of the aggregate
 * @param value1 the first value
 * @param value2 the second value
 * @return the resulting aggregate
 */
void llvm_value_aggregate_two(GenContext *c, BEValue *value, Type *type, LLVMValueRef value1, LLVMValueRef value2)
{
	if (llvm_is_const(value1) && llvm_is_const(value2))
	{
		llvm_value_set(value, llvm_emit_aggregate_two(c, type, value1, value2), type);
		return;
	}
	llvm_value_set_pair(value, value1, value2, type);
}

static inline LLVMValueRef llvm_const_low_bitmask(GenContext *c, LLVMTypeRef type, int type_bits, int low_bits)
{
	if (low_bits < 1) return llvm_get_zero_raw(type);
	if (type_bits <= low_bits) return llvm_get_ones_raw(type);
	return llvm_emit_lshr_fixed(c, llvm_get_ones_raw(type), (type_bits - low_bits));
}


/**
 * Given an integer value, return the n lowest bits. This function is
 * valid even for low_bits == 0.
 *
 * @param c the context
 * @param value the value to mask
 * @param low_bits the number of bits to retain
 * @return the resulting masked value.
 */
static inline LLVMValueRef llvm_mask_low_bits(GenContext *c, LLVMValueRef value, int low_bits)
{
	LLVMTypeRef type = LLVMTypeOf(value);
	if (low_bits < 1) return llvm_get_zero_raw(type);
	BitSize type_bits = llvm_bitsize(c, type);
	if (type_bits <= low_bits) return value;
	ASSERT(type_bits <= INT_MAX);
	LLVMValueRef mask = llvm_emit_lshr_fixed(c, llvm_get_ones_raw(type), (int)type_bits - low_bits);
	return llvm_emit_and_raw(c, mask, value);
}

/**
 * Return the desired padding type for n number of bytes, returning an i8 for size = 1
 * otherwise returning [i8 x size] for
 * larger padding. The size must be at least 1.
 *
 * @param c the context
 * @param size the size of the padding 1 or higher
 * @return the resulting padding type
 */
LLVMTypeRef llvm_const_padding_type(GenContext *c, TypeSize size)
{
	ASSERT(size > 0 && (unsigned long long)size <= UINT_MAX);
	if (size == 1) return c->byte_type;
	return LLVMArrayType(c->byte_type, (unsigned)size);
}

/**
 * Return an undefined constant with a given padding.
 *
 * @param c the context
 * @param size the size of the padding, must be 1 or more.
 * @return the resulting padding.
 */
LLVMValueRef llvm_emit_const_padding(GenContext *c, AlignSize size)
{
	return llvm_get_undef_raw(llvm_const_padding_type(c, size));
}

// Lower a + b
static inline LLVMValueRef llvm_emit_add_int(GenContext *c, Type *type, LLVMValueRef left, LLVMValueRef right, SourceLocId loc)
{
	// Implement trap on integer wrap (not recommended!)
	if (compiler.build.feature.trap_on_wrap && !llvm_is_global_eval(c) && !type_kind_is_real_vector(type->type_kind))
	{
		LLVMTypeRef type_to_use = llvm_get_type(c, type->canonical);
		LLVMValueRef args[2] = { left, right };
		ASSERT(type->canonical == type);
		LLVMValueRef add_res;
		if (type_is_unsigned(type))
		{
			add_res = llvm_emit_call_intrinsic(c, intrinsic_id.uadd_overflow, &type_to_use, 1, args, 2);
		}
		else
		{
			add_res = llvm_emit_call_intrinsic(c, intrinsic_id.sadd_overflow, &type_to_use, 1, args, 2);
		}
		LLVMValueRef result = llvm_emit_extract_value(c, add_res, 0);
		LLVMValueRef ok = llvm_emit_extract_value(c, add_res, 1);
		llvm_emit_panic_on_true(c, ok, PANIC_FN_ADD_OVERFLOW, loc, NULL, NULL, NULL);
		return result;
	}
	// Normal wrapping add.
	return LLVMBuildAdd(c->builder, left, right, "add");
}

/**
 * Recursively find the largest, non-trivial inner type that is the dest_size or smaller.
 *
 * @param c context
 * @param type the LLVM type to step into
 * @param dest_size the min size
 * @return the type containing this inner type.
 */
static LLVMTypeRef llvm_find_inner_struct_type_for_coerce(GenContext *c, LLVMTypeRef type, ByteSize dest_size)
{
	ByteSize container_size = llvm_store_size(c, type);
	while (1)
	{
		if (LLVMGetTypeKind(type) != LLVMStructTypeKind) break;
		// This should strictly speaking never happen because we don't have zero size elements.
		if (!LLVMCountStructElementTypes(type)) break;

		LLVMTypeRef first_element = LLVMStructGetTypeAtIndex(type, 0);
		ByteSize first_element_size = llvm_store_size(c, first_element);
		// If the size is smaller than the desired size, the previous type is what we wanted.
		// then we're done if this type is actually smaller than our previous.
		// The reason for the second check is to avoid the case when one isn't stepping into the sub
		// structs, e.g. struct { struct { int } }. Here, even if dest_size > 4, we want struct { int }.
		if (first_element_size < dest_size && first_element_size < container_size) break;
		type = first_element;
		container_size = first_element_size;
	}
	return type;
}

LLVMTypeRef llvm_coerce_expand_hi_offset(GenContext *c, LLVMValueRef *addr, ABIArgInfo *info, AlignSize *align)
{
	LLVMTypeRef type2 = llvm_get_type(c, info->coerce_expand.hi);
	if (info->coerce_expand.packed)
	{
		*align = type_min_alignment(*align, *align + info->coerce_expand.offset_hi);
		*addr = llvm_emit_const_ptradd_inbounds_raw(c, *addr, info->coerce_expand.offset_hi);
		return type2;
	}
	*align = type_min_alignment(*align, *align + llvm_store_size(c, type2) * info->coerce_expand.offset_hi);
	*addr = llvm_emit_const_ptradd_inbounds_raw(c, *addr, type_size(info->coerce_expand.hi) * info->coerce_expand.offset_hi);
	return type2;
}
/**
 * General functionality to convert ptr <-> int
 */
LLVMValueRef llvm_coerce_int_ptr(GenContext *c, LLVMValueRef value, LLVMTypeRef from, LLVMTypeRef to)
{
	// 1. Are they the same?
	if (from == to) return value;

	// 2. If the source is a pointer, then.
	bool to_is_pointer = LLVMGetTypeKind(to) == LLVMPointerTypeKind;
	if (LLVMGetTypeKind(from) == LLVMPointerTypeKind)
	{
		ASSERT(!to_is_pointer && "ptr<->ptr should never happen in LLVM 15+");
		from = llvm_get_type(c, type_uptr);
		value = LLVMBuildPtrToInt(c->builder, value, from, "");
	}

	// 3. Find the "to" int type to convert to.
	LLVMTypeRef to_int_type = to_is_pointer ? llvm_get_type(c, type_uptr) : to;

	// 4. Are int types not matching?
	if (to_int_type != from)
	{
		if (compiler.platform.big_endian)
		{
			// Big endian, preserve the high bits.
			ByteSize to_size = llvm_abi_size(c, to_int_type);
			ByteSize from_size = llvm_abi_size(c, from);
			if (from_size > to_size)
			{
				value = llvm_emit_lshr_fixed(c, value, (from_size - to_size) * 8);
				value = LLVMBuildTrunc(c->builder, value, to_int_type, "");
			}
			else
			{
				value = LLVMBuildZExt(c->builder, value, to_int_type, "");
				value = llvm_emit_shl_fixed(c, value, (to_size - from_size) * 8);
			}
		}
		else
		{
			// Little-endian targets preserve the low bits. No shifts required.
			value = LLVMBuildIntCast2(c->builder, value, to_int_type, false, "");
		}
	}
	if (to_is_pointer)
	{
		value = LLVMBuildIntToPtr(c->builder, value, to, "");
	}
	return value;
}

LLVMValueRef llvm_emit_coerce(GenContext *c, LLVMTypeRef coerced, BEValue *value)
{
	LLVMTypeRef llvm_source_type = llvm_get_type(c, value->type);

	// 1. If the types match then we're done, just load.
	if (llvm_source_type == coerced)
	{
		return llvm_load_value(c, value);
	}

	// 2. Both are integer types and values, then just truncate / extend
	if (!llvm_value_is_addr(value)
		&& LLVMGetTypeKind(coerced) == LLVMIntegerTypeKind
		&& LLVMGetTypeKind(llvm_source_type) == LLVMIntegerTypeKind)
	{
		return llvm_zext_trunc(c, llvm_value_raw(*value), coerced);
	}
	// Optimize struct with N same sized elements -> array with N elements
	if (value->kind == BE_VALUE && LLVMIsConstant(llvm_value_raw(*value))
		&& LLVMGetTypeKind(llvm_source_type) == LLVMStructTypeKind
		&& LLVMGetTypeKind(coerced) == LLVMArrayTypeKind)
	{
		LLVMTypeRef elem = LLVMGetElementType(coerced);
		unsigned count = LLVMCountStructElementTypes(llvm_source_type);
		LLVMTypeKind kind = LLVMGetTypeKind(elem);
		if (kind != LLVMIntegerTypeKind || count != LLVMGetArrayLength2(coerced) || count > 4) goto SKIP_OPT;
		ByteSize elem_size = llvm_alloc_size(c, elem);
		LLVMValueRef elements[4];
		for (int i = 0; i < (int)count; i++)
		{
			LLVMTypeRef field_type = LLVMStructGetTypeAtIndex(llvm_source_type, i);
			LLVMTypeKind struct_kind = LLVMGetTypeKind(field_type);
			if (llvm_alloc_size(c, field_type) != elem_size) goto SKIP_OPT;
			LLVMValueRef field = LLVMGetAggregateElement(llvm_value_raw(*value), i);
			switch (struct_kind)
			{
				case LLVMPointerTypeKind:
					elements[i] = LLVMConstPtrToInt(field, elem);
					break;
				case LLVMIntegerTypeKind:
					if (field_type != elem) goto SKIP_OPT;
					elements[i] = field;
					break;
				default:
					goto SKIP_OPT;
			}
		}
		return LLVMConstArray2(elem, elements, count);
		SKIP_OPT:;
	}

	// 2. From now on we need the address.
	llvm_value_addr(c, value);
	LLVMValueRef addr = llvm_value_raw(*value);

	ByteSize target_size = llvm_alloc_size(c, coerced);

	// 3. If this is a struct, we index into it.
	if (LLVMGetTypeKind(llvm_source_type) == LLVMStructTypeKind)
	{
		llvm_source_type = llvm_find_inner_struct_type_for_coerce(c, llvm_source_type, target_size);
	}
	// --> from now on we only use LLVM types.

	ByteSize source_size = llvm_alloc_size(c, llvm_source_type);

	LLVMTypeKind source_type_kind = LLVMGetTypeKind(llvm_source_type);
	LLVMTypeKind coerced_type_kind = LLVMGetTypeKind(coerced);

	if ((coerced_type_kind == LLVMPointerTypeKind || coerced_type_kind == LLVMIntegerTypeKind)
		&& (source_type_kind == LLVMPointerTypeKind || source_type_kind == LLVMIntegerTypeKind))
	{
		LLVMValueRef val = llvm_load(c, llvm_source_type, addr, value->alignment, "");
		return llvm_coerce_int_ptr(c, val, llvm_source_type, coerced);
	}

	if (source_size >= target_size && source_type_kind != LLVMScalableVectorTypeKind && coerced_type_kind != LLVMScalableVectorTypeKind)
	{
		// COERCE UPDATE bitcast removed, check for ways to optimize
		return llvm_load(c, coerced, addr, value->alignment, "");
	}

	if (coerced_type_kind == LLVMScalableVectorTypeKind)
	{
		UNSUPPORTED;
	}

	// Otherwise, do it through memory.
	AlignSize max_align = type_max_alignment(value->alignment, llvm_abi_alignment(c, coerced));
	LLVMValueRef temp = llvm_emit_alloca(c, coerced, max_align, "tempcoerce");
	llvm_emit_memcpy(c, temp, max_align, addr, value->alignment, source_size);
	return llvm_load(c, coerced, temp, max_align, "");
}


void llvm_emit_coerce_store(GenContext *c, LLVMValueRef addr, AlignSize alignment, LLVMTypeRef coerced, LLVMValueRef value, LLVMTypeRef target_type)
{

	// 1. Simplest case, the underlying types match.
	if (coerced == target_type)
	{
		llvm_store_to_ptr_raw_aligned(c, addr, value, alignment);
		return;
	}

	ByteSize src_size = llvm_alloc_size(c, coerced);

	// 3. Enter into a struct in case the result is a struct.
	if (LLVMGetTypeKind(target_type) == LLVMStructTypeKind)
	{
		target_type = llvm_find_inner_struct_type_for_coerce(c, target_type, src_size);
	}

	// 4. If we are going from int/ptr <-> ptr/int
	LLVMTypeKind source_type_kind = LLVMGetTypeKind(target_type);
	LLVMTypeKind coerced_type_kind = LLVMGetTypeKind(coerced);
	if ((coerced_type_kind == LLVMPointerTypeKind || coerced_type_kind == LLVMIntegerTypeKind)
		&& (source_type_kind == LLVMPointerTypeKind || source_type_kind == LLVMIntegerTypeKind))
	{
		value = llvm_coerce_int_ptr(c, value, coerced, target_type);
		llvm_store_to_ptr_raw_aligned(c, addr, value, alignment);
		return;
	}

	ASSERT(coerced_type_kind != LLVMScalableVectorTypeKind && "Scalable vectors are not supported.");

	ByteSize target_size = llvm_alloc_size(c, target_type);
	if (src_size <= target_size && coerced_type_kind != LLVMScalableVectorTypeKind && source_type_kind != LLVMScalableVectorTypeKind)
	{
		// COERCE UPDATE bitcast removed, check for ways to optimize
		llvm_store_to_ptr_raw_aligned(c, addr, value, alignment);
		return;
	}

	// Otherwise, do it through memory.
	AlignSize coerce_align = llvm_abi_alignment(c, coerced);
	LLVMValueRef temp = llvm_emit_alloca(c, coerced, coerce_align, "tempcoerce");
	llvm_store_to_ptr_raw_aligned(c, temp, value, coerce_align);
	llvm_emit_memcpy(c, addr, alignment, temp, coerce_align, target_size);
}

void llvm_emit_convert_value_from_coerced(GenContext *c, BEValue *result, LLVMTypeRef coerced, LLVMValueRef value, Type *original_type)
{
	LLVMTypeRef target_type = llvm_get_type(c, original_type);
	LLVMValueRef addr = llvm_emit_alloca(c, target_type, type_alloca_alignment(original_type), "result");
	llvm_emit_coerce_store(c, addr, type_alloca_alignment(original_type), coerced, value, target_type);
	llvm_value_set_address_abi_aligned(c, result, addr, original_type);
}

static inline LLVMValueRef llvm_emit_sub_int(GenContext *c, Type *type, LLVMValueRef left, LLVMValueRef right, SourceLocId loc)
{
	if (compiler.build.feature.trap_on_wrap && !llvm_is_global_eval(c) && !type_kind_is_real_vector(type->type_kind))
	{
		LLVMTypeRef type_to_use = llvm_get_type(c, type);
		LLVMValueRef args[2] = { left, right };
		ASSERT(type_lowering(type) == type);
		LLVMValueRef add_res;
		if (type_is_unsigned(type))
		{
			add_res = llvm_emit_call_intrinsic(c, intrinsic_id.usub_overflow, &type_to_use, 1, args, 2);
		}
		else
		{
			add_res = llvm_emit_call_intrinsic(c, intrinsic_id.ssub_overflow, &type_to_use, 1, args, 2);
		}
		LLVMValueRef result = llvm_emit_extract_value(c, add_res, 0);
		LLVMValueRef ok = llvm_emit_extract_value(c, add_res, 1);
		llvm_emit_panic_on_true(c, ok, PANIC_FN_SUB_OVERFLOW, loc, NULL, NULL, NULL);
		return result;
	}

	return LLVMBuildSub(c->builder, left, right, "sub");
}


static void llvm_emit_alignment_check(GenContext *c, LLVMValueRef ptr, AlignSize alignment, SourceLocId loc)
{
	LLVMValueRef as_int = LLVMBuildPtrToInt(c->builder, ptr, c->size_type, "");
	// The alignment is a power of two.
	LLVMValueRef rem = LLVMBuildAnd(c->builder, as_int, llvm_const_size(c, alignment - 1), "");
	LLVMValueRef is_not_zero = LLVMBuildICmp(c->builder, LLVMIntNE, rem, LLVMConstNull(c->size_type), "");
	c->emitting_load_store_check = true;
	BEValue value1;
	BEValue value2;
	llvm_value_set(&value1, llvm_const_size(c, alignment), type_sz);
	llvm_value_set(&value2, rem, type_sz);
	llvm_emit_panic_on_true(c, is_not_zero, PANIC_FN_UNALIGNED, loc, NULL, &value1, &value2);
	c->emitting_load_store_check = false;
}

static bool llvm_emit_panic_index_check(GenContext *c, BEValue *index, LLVMValueRef len, SourceLocId loc)
{
	if (!llvm_panic_functions_available(c)) return false;
	LLVMValueRef failed = LLVMBuildICmp(c->builder, LLVMIntUGE, llvm_value_raw(*index), len, "");
	LLVMValueRef args[2] = { llvm_value_raw(*index), len };
	llvm_emit_panic_function_check(c, failed, PANIC_FN_INDEX, index->type, loc, NULL, args);
	return true;
}

static void llvm_emit_array_bounds_check(GenContext *c, BEValue *index, LLVMValueRef array_max_index, SourceLocId loc)
{
	BEValue result;
	llvm_value_rvalue(c, index);
	Type *index_type = index->type;
	if (type_is_signed(index_type))
	{
		// Optimized check for both bounds
		if (llvm_emit_panic_index_check(c, index, array_max_index, loc)) return;
		// Negative vals not allowed.
		llvm_emit_int_comp_raw(c, &result, index_type, index_type, llvm_value_raw(*index), llvm_get_zero(c, index_type), BINARYOP_LT);
		llvm_emit_panic_if_true(c, &result, PANIC_FN_INDEX_NEGATIVE, loc, NULL, index, NULL);
	}

	llvm_emit_int_comp_raw(c, &result, index_type, index_type, llvm_value_raw(*index), array_max_index, BINARYOP_GE);
	BEValue max;
	llvm_value_set(&max, array_max_index, index_type);
	llvm_emit_panic_if_true(c, &result, PANIC_FN_INDEX_BOUNDS, loc, NULL, &max, index);
}

static LLVMValueRef llvm_emit_vector_index(GenContext *c, Expr *subscript, BEValue *index, ArrayIndex len)
{
	llvm_value_rvalue(c, index);
	bool is_safe = safe_mode_enabled() && !subscript->subscript_expr.no_check && !llvm_is_global_eval(c);
	if (subscript->subscript_expr.index.start_from_end)
	{
		LLVMValueRef len_value = llvm_const_int(c, index->type, len);
		llvm_value_set_raw(index, is_safe ? LLVMBuildSub(c->builder, len_value, llvm_value_raw(*index), "") : LLVMBuildNUWSub(c->builder, len_value, llvm_value_raw(*index), ""));
	}
	if (is_safe && !LLVMIsAConstantInt(llvm_value_raw(*index)))
	{
		llvm_emit_array_bounds_check(c, index, llvm_const_int(c, index->type, len), exprptr(subscript->subscript_expr.index.expr)->loc);
	}
	return llvm_value_raw(*index);
}

static inline void llvm_emit_subscript_addr_with_base(GenContext *c, BEValue *result, BEValue *parent, BEValue *index, SourceLocId loc)
{
	ASSERT(llvm_value_is_addr(parent));
	Type *type = type_lowering(parent->type);
	switch (type->type_kind)
	{
		case TYPE_POINTER:

			llvm_value_set_address_from_pointer(c, result,
				llvm_emit_pointer_inbounds_gep_raw(c, llvm_value_raw(*parent), llvm_value_raw(*index), type_size(type->pointer)),
				type->pointer, 0);
			return;
		case TYPE_ARRAY:
		case TYPE_FLEXIBLE_ARRAY:
		case VECTORS:
			*result = llvm_emit_array_gep_index(c, parent, index);
			return;
		case TYPE_SLICE:
			{
				LLVMValueRef ptr = llvm_emit_pointer_inbounds_gep_raw(c, llvm_value_raw(*parent), llvm_value_raw(*index), type_size(type->array.base));
				llvm_value_set_address(c, result, ptr, type->array.base, type_abi_alignment(type->array.base));
			}
			return;
		default:
			UNREACHABLE_VOID

	}
}

static inline void llvm_emit_vector_subscript(GenContext *c, BEValue *value, Expr *expr)
{
	if (!llvm_emit_rvalue_in_block(c, value, exprptr(expr->subscript_expr.expr))) RETURN_EMPTY_BLOCK(value);
	Type *vec = value->type;
	ASSERT(type_kind_is_real_vector(vec->type_kind));
	Type *element = vec->array.base;
	LLVMValueRef vector = llvm_value_raw(*value);
	if (!llvm_emit_rvalue_in_block(c, value, exprptr(expr->subscript_expr.index.expr))) RETURN_EMPTY_BLOCK(value);
	LLVMValueRef index = llvm_emit_vector_index(c, expr, value, vec->array.len);
	llvm_value_set(value, LLVMBuildExtractElement(c->builder, vector, index, ""), element);
}


/**
 * Expand &foo[123] or &someCall()[n] or some such.
 * Evaluation order is left to right.
 */
static inline void llvm_emit_subscript_addr(GenContext *c, BEValue *value, Expr *expr)
{
	Expr *parent_expr = exprptr(expr->subscript_expr.expr);
	Expr *index_expr = exprptr(expr->subscript_expr.index.expr);
	Type *parent_type = type_lowering(parent_expr->type);

	bool is_safe = !expr->subscript_expr.no_check && safe_mode_enabled();

	// First, get thing being subscripted.
	llvm_emit_expr(c, value, parent_expr);
	RETURN_ON_EMPTY_BLOCK(value);
	BEValue len = { .value = NULL };
	TypeKind parent_type_kind = parent_type->type_kind;

	// See if we need the length.
	bool needs_len = false;
	bool start_from_end = expr->subscript_expr.index.start_from_end;
	if (parent_type_kind == TYPE_SLICE)
	{
		needs_len = (is_safe && !llvm_is_global_eval(c)) || start_from_end;
		if (needs_len)
		{
			if (llvm_is_global_eval(c) && LLVMIsAGlobalVariable(llvm_value_raw(*value)))
			{
				llvm_value_set(&len, LLVMGetInitializer(llvm_value_raw(*value)), parent_type);
				llvm_emit_slice_len(c, &len, &len);
			}
			else
			{
				llvm_emit_slice_len(c, value, &len);
				llvm_value_rvalue(c, &len);
			}
		}
	}
	else if (parent_type_kind == TYPE_ARRAY || type_kind_is_real_vector(parent_type_kind))
	{
		// From back should always be folded.
		ASSERT(!expr_is_const(expr) || !start_from_end);
		needs_len = (is_safe && !expr_is_const(expr)) || start_from_end;
		if (needs_len)
		{
			llvm_value_set_int(c, &len, type_sz, value->type->array.len);
		}
	}

	llvm_emit_ptr_from_array(c, value);
	llvm_value_addr(c, value);
	// Now calculate the index:
	BEValue index;
	if (!llvm_emit_rvalue_in_block(c, &index, index_expr)) RETURN_EMPTY_BLOCK(value);

	if (start_from_end)
	{
		ASSERT(needs_len);
		LLVMValueRef len_value = llvm_zext_trunc(c, llvm_value_raw(len), llvm_get_type(c, index.type));
		llvm_value_set_raw(&index, is_safe ? LLVMBuildSub(c->builder, len_value, llvm_value_raw(index), "") : LLVMBuildNUWSub(c->builder, len_value, llvm_value_raw(index), ""));
	}
	if (needs_len && is_safe && !llvm_is_global_eval(c))
	{
		llvm_emit_array_bounds_check(c, &index, llvm_value_raw(len), index_expr->loc);
	}
	llvm_emit_subscript_addr_with_base(c, value, value, &index, index_expr->loc);
	ASSERT(llvm_value_is_addr(value));
	llvm_value_fold_optional(c, value);
}

/**
 * Expand foo[123] or someCall()[n] or some such.
 * Evaluation order is left to right.
 */
static inline void llvm_emit_subscript(GenContext *c, BEValue *value, Expr *expr)
{
	Expr *parent_expr = exprptr(expr->subscript_expr.expr);
	Type *parent_type = type_lowering(parent_expr->type);
	if (type_kind_is_real_vector(parent_type->type_kind))
	{
		llvm_emit_vector_subscript(c, value, expr);
		return;
	}
	llvm_emit_subscript_addr(c, value, expr);
	RETURN_ON_EMPTY_BLOCK(value);

	if (!llvm_is_global_eval(c) && safe_mode_enabled() && value->alignment > 1 && !c->emitting_load_store_check && parent_type->type_kind != TYPE_ARRAY)
	{
		llvm_emit_alignment_check(c, llvm_value_raw(*value), value->alignment, parent_expr->loc);
	}

}

static inline void llvm_emit_pointer_offset(GenContext *c, BEValue *value, Expr *expr)
{
	Expr *pointer = exprptr(expr->pointer_offset_expr.ptr);
	Expr *offset_expr = exprptr(expr->pointer_offset_expr.offset);

	// Emit the pointer
	if (!llvm_emit_rvalue_in_block(c, value, pointer)) RETURN_EMPTY_BLOCK(value);

	// Now calculate the offset:
	BEValue offset;
	if (!llvm_emit_rvalue_in_block(c, &offset, offset_expr)) RETURN_EMPTY_BLOCK(value);

	Type *element = type_is_vec(value->type) ? value->type->array.base->pointer : value->type->pointer;
	llvm_value_set_raw(value, llvm_emit_pointer_gep_raw(c, llvm_value_raw(*value), llvm_value_raw(offset), type_size(element)));
}


static void llvm_emit_member_addr(GenContext *c, BEValue *value, Decl *parent, Decl *member)
{
	ASSERT(member->resolve_status == RESOLVE_DONE);
	Decl *found = NULL; // NOLINT

	do
	{
		ArrayIndex index = find_member_index(parent, member);
		ASSERT(index > -1);
		found = parent->strukt.members[index];
		switch (parent->type->canonical->type_kind)
		{
			case TYPE_UNION:
				llvm_value_addr(c, value);
				llvm_value_bitcast(c, value, found->type);
				break;
			case TYPE_STRUCT:
				llvm_value_addr(c, value);
				llvm_value_struct_gep(c, value, value, (int)index);
				break;
			default:
				UNREACHABLE_VOID
		}
		parent = found;
	} while (found != member);
}

static Decl *llvm_emit_bitstruct_member(GenContext *c, BEValue *value, Decl *parent, Decl *member)
{
	ASSERT(member->resolve_status == RESOLVE_DONE);
	Decl *found = parent;
	Decl *last = NULL;
	do
	{
		ArrayIndex index = find_member_index(parent, member);
		ASSERT(index > -1);
		last = found;
		found = parent->strukt.members[index];
		switch (parent->type->canonical->type_kind)
		{
			case TYPE_UNION:
				llvm_value_addr(c, value);
				llvm_value_bitcast(c, value, found->type);
				break;
			case TYPE_STRUCT:
				llvm_value_struct_gep(c, value, value, index);
				break;
			case TYPE_BITSTRUCT:
				break;
			default:
				UNREACHABLE
		}
		parent = found;
	} while (found != member);
	return last ? last : parent;
}

static LLVMValueRef llvm_emit_bswap(GenContext *c, LLVMValueRef value)
{
	if (llvm_is_const(value))
	{
		return LLVMConstBswap(value);
	}
	LLVMTypeRef type = LLVMTypeOf(value);
	ASSERT(type != c->byte_type);
	return llvm_emit_call_intrinsic(c, intrinsic_id.bswap, &type, 1, &value, 1);
}




/**
 * The super simple case is extracting a bool from a char array:
 * 1. Grab the byte
 * 2. Rightshift
 * 3. Truncate to 1 bit
 */
static inline void llvm_extract_bool_bit_from_array(GenContext *c, BEValue *be_value, Decl *member)
{
	AlignSize alignment;
	LLVMValueRef array_ptr = llvm_value_raw(*be_value);
	LLVMTypeRef array_type = llvm_get_type(c, type_char);
	int start_bit = member->var.start_bit;
	// Grab the byte
	LLVMValueRef byte_ptr = llvm_emit_array_gep_raw(c, array_ptr, type_char,
													start_bit / 8, be_value->alignment, &alignment);
	LLVMValueRef element = llvm_load(c, array_type, byte_ptr, alignment, "");
	// Shift the bit to the zero position.
	element = llvm_emit_lshr_fixed(c, element, start_bit % 8);
	// Truncate to i1.
	element = LLVMBuildTrunc(c->builder, element, c->bool_type, "");
	// Done!
	llvm_value_set(be_value, element, type_bool);
}

static inline void llvm_extract_bitvalue_from_array(GenContext *c, BEValue *be_value, Decl *member, Decl *parent_decl)
{
	llvm_value_addr(c, be_value);
	if (type_lowering(member->type) == type_bool)
	{
		llvm_extract_bool_bit_from_array(c, be_value, member);
		return;
	}
	bool bswap = bitstruct_requires_byteswap(parent_decl);
	int start = (int)member->var.start_bit;
	int end = (int)member->var.end_bit;
	LLVMValueRef array_ptr = llvm_value_raw(*be_value);
	LLVMTypeRef array_type = llvm_get_type(c, type_char);
	Type *member_type = type_lowering(member->type);
	LLVMTypeRef llvm_member_type = llvm_get_type(c, member_type);
	BitSize bitsize = (BitSize)type_size(member_type) * 8;
	int bit_size = end - start + 1;
	bool is_signed = type_is_signed(member_type);

	// Reverse storage if the result would be big endian.
	bool reverse = bswap ^ compiler.platform.big_endian;

	LLVMValueRef res = llvm_get_zero_raw(llvm_member_type);
	for (int bits_done = 0; bits_done < bit_size; )
	{
		int src_bit = start + bits_done;
		int byte_index = src_bit / 8;
		int bit_in_byte = src_bit % 8;
		int bits_this_step = MIN(bit_size - bits_done, 8 - bit_in_byte);
		int live_bits = 8 - bit_in_byte;

		AlignSize alignment;
		LLVMValueRef byte_ptr = llvm_emit_array_gep_raw(c, array_ptr, type_char, (int)byte_index, be_value->alignment, &alignment);
		LLVMValueRef piece = llvm_load(c, array_type, byte_ptr, alignment, "");
		piece = llvm_zext_trunc(c, piece, llvm_member_type);
		if (bit_in_byte > 0)
		{
			piece = llvm_emit_lshr_fixed(c, piece, bit_in_byte);
		}
		int dest_shift = reverse ? bit_size - bits_done - bits_this_step : bits_done;
		// If the extra loaded bits would only land above the field width, the final
		// sign-extension or low-bit mask removes them. Only mask when they could
		// become part of the field value.
		if (bits_this_step < live_bits && dest_shift + bits_this_step < bit_size)
		{
			piece = llvm_mask_low_bits(c, piece, bits_this_step);
		}
		if (dest_shift > 0)
		{
			piece = llvm_emit_shl_fixed(c, piece, dest_shift);
		}
		res = llvm_emit_or_raw(c, res, piece);
		bits_done += bits_this_step;
	}

	if (is_signed)
	{
		BitSize top_bits_to_clear = bitsize - end + start - 1;
		if (top_bits_to_clear)
		{
			LLVMValueRef shift = LLVMConstInt(llvm_member_type, top_bits_to_clear, false);
			res = llvm_emit_shl(c, res, shift);
			res = llvm_emit_ashr(c, res, shift);
		}
	}
	else
	{
		res = llvm_mask_low_bits(c, res, end - start + 1);
	}
	llvm_value_set(be_value, res, member_type);
}


static inline void llvm_extract_bitvalue(GenContext *c, BEValue *be_value, Decl *parent_decl, Decl *member)
{
	if (be_value->type->type_kind == TYPE_ARRAY)
	{
		llvm_extract_bitvalue_from_array(c, be_value, member, parent_decl);
		return;
	}
	LLVMValueRef value = llvm_load_value_store(c, be_value);
	if (bitstruct_requires_byteswap(parent_decl)) value = llvm_emit_bswap(c, value);
	BitSize container_size = type_size(be_value->type);
	BitSize container_bit_size = container_size * 8;
	int start = member->var.start_bit;
	int end = member->var.end_bit;
	Type *member_type = type_lowering(member->type);
	if (type_is_signed(member_type))
	{
		// Shift all the way left, so top bit is to the top.
		uint64_t left_shift = container_bit_size - end - 1;
		if (left_shift)
		{
			value = llvm_emit_shl_fixed(c, value, left_shift);
		}
		uint64_t right_shift = left_shift + start;
		if (right_shift)
		{
			value = llvm_emit_ashr_fixed(c, value, right_shift);
		}
		value = llvm_sext_trunc(c, value, llvm_get_type(c, member_type));
	}
	else
	{
		// Shift away bottom:
		if (start)
		{
			value = llvm_emit_lshr_fixed(c, value, start);
		}
		TypeSize bits_needed = end - start + 1;
		value = llvm_mask_low_bits(c, value, bits_needed);
		value = llvm_zext_trunc(c, value, llvm_get_type(c, member_type));
	}
	llvm_value_set(be_value, value, member_type);
}

static inline void llvm_emit_update_bitstruct_array(GenContext *c,
													LLVMValueRef array_ptr,
													AlignSize array_alignment,
													bool need_byteswap,
													Decl *member,
													LLVMValueRef value)
{
	int start_bit = (int)member->var.start_bit;
	int end_bit = (int)member->var.end_bit;

	Type *member_type = type_flatten(member->type);
	if (member_type == type_bool)
	{
		ASSERT(start_bit == end_bit);
		value = llvm_emit_shl_fixed(c, value, start_bit % 8);
		AlignSize alignment;
		LLVMValueRef byte_ptr = llvm_emit_array_gep_raw(c, array_ptr, type_char, start_bit / 8, array_alignment, &alignment);
		LLVMValueRef current = llvm_load(c, c->byte_type, byte_ptr, alignment, "");
		LLVMValueRef bit = llvm_emit_shl_fixed(c, LLVMConstInt(c->byte_type, 1, 0), start_bit % 8);
		current = llvm_emit_and_raw(c, current, LLVMBuildNot(c->builder, bit, ""));
		current = llvm_emit_or_raw(c, current, value);
		llvm_store_to_ptr_raw_aligned(c, byte_ptr, current, alignment);
		return;
	}

	int bit_size = end_bit - start_bit + 1;
	ASSERT(bit_size > 0 && bit_size <= 128);

	// Reverse storage if the result would be big endian.
	bool reverse = need_byteswap ^ compiler.platform.big_endian;

	for (int bits_done = 0; bits_done < bit_size; )
	{
		int dest_bit = start_bit + bits_done;
		int dest_byte = dest_bit / 8;
		int bit_in_byte = dest_bit % 8;
		int bits_this_step = MIN(bit_size - bits_done, 8 - bit_in_byte);
		int src_shift = reverse ? bit_size - bits_done - bits_this_step : bits_done;

		AlignSize alignment;
		LLVMValueRef byte_ptr = llvm_emit_array_gep_raw(c, array_ptr, type_char, dest_byte, array_alignment, &alignment);

		LLVMValueRef chunk = src_shift ? llvm_emit_lshr_fixed(c, value, src_shift) : value;
		chunk = llvm_zext_trunc(c, chunk, c->byte_type);

		if (bit_in_byte == 0 && bits_this_step == 8)
		{
			llvm_store_to_ptr_raw_aligned(c, byte_ptr, chunk, alignment);
		}
		else
		{
			LLVMValueRef mask = llvm_const_low_bitmask(c, c->byte_type, 8, bits_this_step);
			if (bit_in_byte + bits_this_step < 8)
			{
				chunk = llvm_emit_and_raw(c, chunk, mask);
			}
			if (bit_in_byte > 0)
			{
				chunk = llvm_emit_shl_fixed(c, chunk, bit_in_byte);
				mask = llvm_emit_shl_fixed(c, mask, bit_in_byte);
			}
			LLVMValueRef current = llvm_load(c, c->byte_type, byte_ptr, alignment, "");
			current = llvm_emit_and_raw(c, current, LLVMBuildNot(c->builder, mask, ""));
			current = llvm_emit_or_raw(c, current, chunk);
			llvm_store_to_ptr_raw_aligned(c, byte_ptr, current, alignment);
		}
		bits_done += bits_this_step;
	}
}

static inline void llvm_emit_bitassign_array(GenContext *c, LLVMValueRef result, BEValue parent, Decl *parent_decl, Decl *member)
{
	llvm_value_addr(c, &parent);
	llvm_emit_update_bitstruct_array(c, llvm_value_raw(parent), parent.alignment,
									 	bitstruct_requires_byteswap(parent_decl), member, result);
}

INLINE LLVMValueRef llvm_emit_bitstruct_value_update(GenContext *c, LLVMValueRef current_val, TypeSize bits, LLVMTypeRef bitstruct_type, Decl *member, LLVMValueRef val)
{
	// We now need to create a mask, a very naive algorithm:
	LLVMValueRef mask = llvm_get_ones_raw(bitstruct_type);
	int start_bit = (int)member->var.start_bit;
	int end_bit = (int)member->var.end_bit;
	// Let's say we want to create 00111000 => start: 3 end: 5
	int left_shift = (int)bits - end_bit - 1;
	mask = llvm_emit_shl_fixed(c, mask, left_shift);
	// => shift 2: 11111100
	mask = llvm_emit_lshr_fixed(c, mask, left_shift + start_bit);
	// => shift 5: 00000111
	mask = llvm_emit_shl_fixed(c, mask, start_bit);
	// => shift 3: 00111000

	val = llvm_zext_trunc(c, val, bitstruct_type);
	// Shift to the correct location.
	val = llvm_emit_shl_fixed(c, val, start_bit);
	// And combine using ((current_value & ~mask) | (value & mask))
	val = llvm_emit_and_raw(c, val, mask);
	current_val = llvm_emit_and_raw(c, current_val, LLVMBuildNot(c->builder, mask, ""));
	// Skip this op for LLVM14 if zero.
	current_val = llvm_emit_or_raw(c, current_val, val);
	return current_val;
}

static inline void llvm_emit_bitassign_expr(GenContext *c, BEValue *be_value, Expr *expr)
{
	Expr *lhs = exprptr(expr->binary_expr.left);
	Expr *parent_expr = lhs->access_resolved_expr.parent;

	if (expr->binary_expr.operator == BINARYOP_ASSIGN)
	{
		llvm_emit_expr(c, be_value, exprptr(expr->binary_expr.right));
		RETURN_ON_EMPTY_BLOCK(be_value);
	}

	// Grab the parent
	BEValue parent;
	Decl *member = lhs->access_resolved_expr.ref;
	llvm_emit_expr(c, &parent, parent_expr);
	RETURN_ON_EMPTY_BLOCK(be_value);
	Decl *parent_decl = llvm_emit_bitstruct_member(c, &parent, type_flatten(parent_expr->type)->decl, member);

	// If we have assign + op, load the current value, perform the operation.
	if (expr->binary_expr.operator != BINARYOP_ASSIGN)
	{
		// Grab the current value.
		BEValue value = parent;
		llvm_extract_bitvalue(c, &value, parent_decl, member);
		// Perform the operation and place it in be_value
		llvm_emit_binary(c, be_value, expr, &value, binaryop_assign_base_op(expr->binary_expr.operator));
		RETURN_ON_EMPTY_BLOCK(be_value);
	}

	Type *parent_type = parent_decl->strukt.container_type->type;
	if (type_lowering(parent_type)->type_kind == TYPE_ARRAY)
	{
		llvm_emit_bitassign_array(c, llvm_load_value_store(c, be_value), parent, parent_decl, member);
		return;
	}

	// To start the assign, pull out the current value.
	LLVMValueRef current_value = llvm_load_value_store(c, &parent);
	bool bswap = bitstruct_requires_byteswap(parent_decl);
	if (bswap) current_value = llvm_emit_bswap(c, current_value);
	LLVMValueRef value = llvm_load_value_store(c, be_value);
	current_value = llvm_emit_bitstruct_value_update(c, current_value, type_size(parent_decl->type) * 8, LLVMTypeOf(current_value), member, value);
	if (bswap) current_value = llvm_emit_bswap(c, current_value);
	llvm_store_raw(c, &parent, current_value);
}
static inline void llvm_emit_bitaccess(GenContext *c, BEValue *be_value, Expr *expr)
{
	Expr *parent = expr->access_resolved_expr.parent;
	llvm_emit_expr(c, be_value, parent);

	Decl *member = expr->access_resolved_expr.ref;
	ASSERT(be_value && be_value->type);

	Decl *parent_decl = llvm_emit_bitstruct_member(c, be_value, type_flatten(parent->type)->decl, member);
	llvm_extract_bitvalue(c, be_value, parent_decl, expr->access_resolved_expr.ref);
}

static inline void llvm_emit_access_addr(GenContext *c, BEValue *be_value, Expr *expr)
{
	Expr *parent = expr->access_resolved_expr.parent;
	Type *flat_type = type_flatten(parent->type);
	if (flat_type->type_kind == TYPE_ENUM)
	{
		llvm_emit_expr(c, be_value, parent);
		Decl *member = expr->access_resolved_expr.ref;

		llvm_value_rvalue(c, be_value);
		llvm_get_typeid(c, flat_type);
		ASSERT(llvm_decl_current_ref(member));
		AlignSize align = LLVMGetAlignment(member->backend_ref);
		AlignSize alignment;
		ByteSize size = llvm_abi_size(c, llvm_get_type(c, member->type));
		LLVMValueRef ptr = llvm_emit_array_gep_raw_index(c, member->backend_ref, be_value, align, &alignment, size);
		llvm_value_set_address(c, be_value, ptr, member->type, alignment);
		return;
	}
	if (expr_is_deref(parent))
	{
		llvm_emit_expr(c, be_value, parent->unary_expr.expr);
		llvm_value_rvalue(c, be_value);
		llvm_value_set_address_from_pointer(c, be_value, llvm_value_raw(*be_value), parent->type, 0);
	}
	else
	{
		llvm_emit_expr(c, be_value, parent);
	}
	Decl *member = expr->access_resolved_expr.ref;

	llvm_emit_member_addr(c, be_value, type_lowering(parent->type)->decl, member);
}

void llvm_set_phi(LLVMValueRef phi, LLVMValueRef val1, LLVMBasicBlockRef block1, LLVMValueRef val2, LLVMBasicBlockRef block2)
{
	ASSERT(!llvm_basic_block_is_unused(block1));
	ASSERT(!llvm_basic_block_is_unused(block2));
	LLVMValueRef vals[2] = { val1, val2 };
	LLVMBasicBlockRef blocks[2] = { block1, block2 };
	LLVMAddIncoming(phi, vals, blocks, 2);
}

void llvm_new_phi(GenContext *c, BEValue *value, const char *name, Type *type, LLVMValueRef val1, LLVMBasicBlockRef block1, LLVMValueRef val2, LLVMBasicBlockRef block2)
{
	LLVMTypeRef ret_type = LLVMTypeOf(val1);
	LLVMTypeRef other_type = LLVMTypeOf(val2);
	if (ret_type != other_type)
	{
		if (ret_type == c->bool_type)
		{
			val2 = LLVMBuildTrunc(c->builder, val2, ret_type, "");
		}
		else
		{
			assert(other_type == c->bool_type);
			val2 = LLVMBuildZExt(c->builder, val2, ret_type, "");
		}
	}
	if (llvm_basic_block_is_unused(block1))
	{
		if (llvm_basic_block_is_unused(block2))
		{
			llvm_value_set(value, llvm_get_zero_raw(ret_type), type);
			return;
		}
		llvm_value_set(value, val2, type);
		return;
	}
	if (llvm_basic_block_is_unused(block2))
	{
		llvm_value_set(value, val1, type);
		return;
	}
	LLVMValueRef phi = LLVMBuildPhi(c->builder, ret_type, name);
	llvm_set_phi(phi, val1, block1, val2, block2);
	llvm_value_set(value, phi, type);
}


static inline void llvm_emit_initialize_reference(GenContext *c, BEValue *ref, Expr *expr);


// Prune the common occurrence where the optional is not used.
static void llvm_prune_optional(GenContext *c, LLVMBasicBlockRef discard_fail)
{
	// Replace discard with the current block,
	// this removes the jump in the case:
	// br i1 %not_err, label %after_check, label %voiderr
	//after_check:
	// br label %voiderr
	//voiderr:
	// <insert point>
	LLVMValueRef block_value = LLVMBasicBlockAsValue(c->current_block);
	LLVMReplaceAllUsesWith(LLVMBasicBlockAsValue(discard_fail), block_value);

	// We now have:
	// br i1 %not_err, label %after_check, label %after_check
	//after_check:
	// <insert point>

	// Find the use of this block.
	LLVMUseRef use = LLVMHasUseList(block_value) ? LLVMGetFirstUse(block_value) : NULL;
	if (!use) return;

	LLVMValueRef maybe_br = LLVMGetUser(use);
	// Expect a br instruction.

#if LLVM_VERSION_MAJOR >= 23
	if (!LLVMIsAInstruction(maybe_br) || LLVMGetInstructionOpcode(maybe_br) != LLVMCondBr) return;
#else
	if (!LLVMIsAInstruction(maybe_br) || LLVMGetInstructionOpcode(maybe_br) != LLVMBr) return;
	if (LLVMGetNumOperands(maybe_br) != 3) return;
#endif
	// We expect a single user.
	LLVMUseRef other_use = LLVMGetNextUse(use);
	while (other_use)
	{
		if (LLVMGetUser(other_use) != maybe_br) return;
		other_use = LLVMGetNextUse(other_use);
	}
	// Both operands same block value
	if (LLVMGetOperand(maybe_br, 1) != block_value || LLVMGetOperand(maybe_br, 2) != block_value) return;

	// Grab the compared value
	LLVMValueRef compared = LLVMGetOperand(maybe_br, 0);

	// Remove the block and the br
	LLVMBasicBlockRef prev_block = LLVMGetInstructionParent(maybe_br);
	LLVMRemoveBasicBlockFromParent(c->current_block);
	LLVMInstructionEraseFromParent(maybe_br);

	// Optionally remove the comparison

	if (LLVMHasUseList(compared) && !LLVMGetFirstUse(compared))
	{
		LLVMValueRef operand = NULL;
		if (LLVMGetInstructionOpcode(compared) == LLVMCall)
		{
			operand = LLVMGetOperand(compared, 0);
		}
		LLVMInstructionEraseFromParent(compared);
		if (operand) LLVMInstructionEraseFromParent(operand);
	}
	// Update the context
	c->current_block = prev_block;
	LLVMPositionBuilderAtEnd(c->builder, prev_block);
}

void llvm_emit_ignored_expr(GenContext *c, Expr *expr)
{
	BEValue value;
	// For a standalone catch, we can ignore storing the value.
	if (IS_OPTIONAL(expr))
	{
		LLVMBasicBlockRef discard_fail = llvm_basic_block_new(c, "voiderr");
		PUSH_CATCH_VAR_BLOCK(NULL, discard_fail);
		llvm_emit_expr(c, &value, expr);
		EMIT_EXPR_LOC(c, expr);
		// We only optimize if there is no instruction the current block
		if (c->current_block && !LLVMGetFirstInstruction(c->current_block))
		{
			llvm_prune_optional(c, discard_fail);
		}
		else if (!llvm_basic_block_is_unused(discard_fail))
		{
			llvm_emit_br(c, discard_fail);
			llvm_emit_block(c, discard_fail);
		}
		POP_CATCH();
		return;
	}
	llvm_emit_expr(c, &value, expr);

}

void llvm_emit_initialize_reference_temporary_const(GenContext *c, BEValue *ref, ConstInitializer *initializer)
{
	// First create the constant value.

	LLVMValueRef value = llvm_emit_const_initializer(c, initializer, false);

	// Create a global const.
	AlignSize alignment = type_alloca_alignment(initializer->type);
	LLVMTypeRef type = LLVMTypeOf(value);
	LLVMValueRef global_copy = llvm_add_global_raw(c, ".__const", type, alignment);
	llvm_set_private_declaration(global_copy);

	// Set the value and make it constant
	LLVMSetInitializer(global_copy, value);
	LLVMSetGlobalConstant(global_copy, true);

	// Ensure we have a reference.
	llvm_value_addr(c, ref);

	// Perform the memcpy.
	llvm_emit_memcpy(c, llvm_value_raw(*ref), ref->alignment, global_copy, alignment, type_size(initializer->type));
}

static inline void llvm_emit_const_initialize_bitstruct_ref(GenContext *c, BEValue *ref, ConstInitializer *initializer)
{
	if (initializer->kind == CONST_INIT_ZERO)
	{
		llvm_store_zero(c, ref);
		return;
	}
	llvm_store_no_fault(c, ref);
	if (initializer->kind == CONST_INIT_VALUE)
	{
		BEValue value;
		llvm_emit_expr(c, &value, initializer->init_value);
		llvm_store(c, ref, &value);
		return;
	}
	ASSERT(initializer->kind == CONST_INIT_STRUCT);
	llvm_store_raw(c, ref, llvm_emit_const_bitstruct(c, initializer));
}

static bool llvm_should_use_const_copy(ConstInitializer *const_init)
{
	if (type_size(const_init->type) <= 32) return true;
	switch (const_init->kind)
	{
		case CONST_INIT_ZERO:
		case CONST_INIT_STRUCT:
		case CONST_INIT_UNION:
		case CONST_INIT_ARRAY_VALUE:
		case CONST_INIT_VALUE:
			return false;
		case CONST_INIT_ARRAY:
			return vec_size(const_init->init_array.elements) >= 16;
		case CONST_INIT_ARRAY_FULL:
			return true;
	}
	UNREACHABLE
}
static void llvm_emit_const_init_ref(GenContext *c, BEValue *ref, ConstInitializer *const_init, bool top)
{
	// If optional, make into a plain address and store empty fault.
	if (ref->kind == BE_ADDRESS_OPTIONAL)
	{
		llvm_store_no_fault(c, ref);
		ref->kind = BE_ADDRESS;
	}

	if (type_kind_is_real_vector(const_init->type->type_kind))
	{
		LLVMValueRef val = llvm_emit_const_initializer(c, const_init, !top);
		llvm_store_raw(c, ref, val);
		return;
	}
	if (const_init->type->type_kind == TYPE_BITSTRUCT)
	{
		llvm_emit_const_initialize_bitstruct_ref(c, ref, const_init);
		return;
	}
	if (const_init->kind == CONST_INIT_ZERO)
	{
		// In case of a zero, optimize.
		llvm_store_zero(c, ref);
		return;
	}
	// In case of small const initializers, or full arrays - use copy.
	if (llvm_should_use_const_copy(const_init))
	{
		if (top && const_init_local_init_may_be_global(const_init))
		{
			llvm_emit_initialize_reference_temporary_const(c, ref, const_init);
			return;
		}
	}

	// Make sure we have an address.
	llvm_value_addr(c, ref);

	switch (const_init->kind)
	{
		case CONST_INIT_ZERO:
			if (type_is_builtin(ref->type->type_kind) || ref->type->type_kind == TYPE_ARRAY)
			{
				llvm_store_raw(c, ref, llvm_get_zero(c, ref->type));
				return;
			}
			llvm_store_zero(c, ref);
			return;
		case CONST_INIT_ARRAY_VALUE:
			UNREACHABLE_VOID
		case CONST_INIT_ARRAY_FULL:
		{
			ArrayIndex size = const_init->type->array.len;
			for (ArrayIndex i = 0; i < size; i++)
			{
				BEValue value = llvm_emit_array_gep(c, ref, i);
				llvm_emit_const_init_ref(c, &value, const_init->init_array_full[i], false);
			}
			return;
		}
		case CONST_INIT_ARRAY:
		{
			llvm_store_zero(c, ref);
			ConstInitializer **elements = const_init->init_array.elements;
			FOREACH(ConstInitializer *, element, elements)
			{
				ASSERT(element->kind == CONST_INIT_ARRAY_VALUE);
				ArrayIndex element_index = element->init_array_value.index;
				BEValue value = llvm_emit_array_gep(c, ref, element_index);
				llvm_emit_const_init_ref(c, &value, element->init_array_value.element, false);
			}
			return;
		}
		case CONST_INIT_UNION:
		{
			Decl *decl = const_init->type->decl;
			ArrayIndex index = const_init->init_union.index;
			Type *type = decl->strukt.members[index]->type->canonical;
			if (type_size(type) < type_size(const_init->type)) llvm_store_zero(c, ref);
			// Bitcast.
			BEValue value = *ref;
			llvm_value_bitcast(c, &value, type);
//			llvm_value_set_address_abi_aligned(&value, llvm_emit_bitcast_ptr(c, ref->value, type), type);
			// Emit our value.
			llvm_emit_const_init_ref(c, &value, const_init->init_union.element, false);
			return;
		}
		case CONST_INIT_STRUCT:
		{
			Decl *decl = const_init->type->decl;
			ASSERT(vec_size(decl->strukt.members) == vec_size(const_init->init_struct));
			FOREACH_IDX(i, ConstInitializer *, init, const_init->init_struct)
			{
				BEValue value;
				llvm_value_struct_gep(c, &value, ref, i);
				llvm_emit_const_init_ref(c, &value, init, false);
			}
			return;
		}
		case CONST_INIT_VALUE:
		{
			BEValue value;
			llvm_emit_expr(c, &value, const_init->init_value);
			llvm_store(c, ref, &value);
			return;
		}
	}
	UNREACHABLE_VOID
}

static inline void llvm_emit_initialize_reference_vector(GenContext *c, BEValue *ref, Type *real_type, Expr **elements)
{
	llvm_value_addr(c, ref);
	LLVMTypeRef llvm_type = llvm_get_type(c, real_type);
	LLVMValueRef vector_val = LLVMGetUndef(llvm_type);
	BEValue element_val;
	FOREACH_IDX(i, Expr *, element, elements)
	{
		llvm_emit_expr(c, &element_val, element);
		llvm_value_rvalue(c, &element_val);
		vector_val = LLVMBuildInsertElement(c->builder, vector_val, llvm_value_raw(element_val), llvm_const_size(c, i), "");
	}
	llvm_store_raw(c, ref, vector_val);
}

INLINE void llvm_emit_initialize_reference_bitstruct_array(GenContext *c, BEValue *ref, Decl *bitstruct, Expr** elements)
{
	bool is_byteswap = bitstruct_requires_byteswap(bitstruct);
	llvm_value_addr(c, ref);
	llvm_store_zero(c, ref);
	AlignSize alignment = ref->alignment;
	LLVMValueRef array_ptr = llvm_value_raw(*ref);
	// Now walk through the elements.
	FOREACH_IDX(i, Expr *, init, elements)
	{
		Decl *member = bitstruct->strukt.members[i];
		BEValue val;
		llvm_emit_expr(c, &val, init);
		RETURN_ON_EMPTY_BLOCK(ref);
		llvm_emit_update_bitstruct_array(c, array_ptr, alignment, is_byteswap, member,
		                                 llvm_load_value_store(c, &val));
	}
}

static inline void llvm_emit_initialize_reference_bitstruct(GenContext *c, BEValue *ref, Decl *bitstruct, Expr** elements)
{
	Type *underlying_type = type_lowering(ref->type);
	if (underlying_type->type_kind == TYPE_ARRAY)
	{
		llvm_emit_initialize_reference_bitstruct_array(c, ref, bitstruct, elements);
		return;
	}
	LLVMTypeRef type = llvm_get_type(c, underlying_type);
	LLVMValueRef data = LLVMConstNull(type);
	TypeSize bits = type_bit_size(underlying_type);

	// Now walk through the elements.
	FOREACH_IDX(i, Expr *, init, elements)
	{
		Decl *member = bitstruct->strukt.members[i];
		BEValue val;
		llvm_emit_expr(c, &val, init);
		RETURN_ON_EMPTY_BLOCK(ref);
		data = llvm_emit_bitstruct_value_update(c, data, bits, type, member, llvm_load_value_store(c, &val));
	}
	if (bitstruct_requires_byteswap(bitstruct))
	{
		data = llvm_emit_bswap(c, data);
	}
	llvm_store_raw(c, ref, data);
}

static inline void llvm_emit_initialize_reference_list(GenContext *c, BEValue *ref, Expr *expr)
{
	Type *type = type_flatten(expr->type);
	Expr **elements = expr->initializer_list;
	ASSERT(type->type_kind != TYPE_SLICE);

	if (type->type_kind == TYPE_BITSTRUCT)
	{
		llvm_emit_initialize_reference_bitstruct(c, ref, type->decl, elements);
		return;
	}
	// Getting ready to initialize, get the real type.
	Type *real_type = type_lowering(ref->type);

	if (type_kind_is_real_vector(real_type->type_kind))
	{
		llvm_emit_initialize_reference_vector(c, ref, real_type, elements);
		return;
	}

	// Make sure we have an address.
	llvm_value_addr(c, ref);
	LLVMValueRef value = llvm_value_raw(*ref);

	bool is_struct = type_is_union_or_strukt(real_type);
	bool is_array = real_type->type_kind == TYPE_ARRAY;

	// Now walk through the elements.
	FOREACH_IDX(i, Expr *, element, elements)
	{
		RETURN_ON_EMPTY_BLOCK(ref);
		BEValue pointer;
		if (is_struct)
		{
			llvm_value_struct_gep(c, &pointer, ref, i);
		}
		else if (is_array)
		{
			REMINDER("Optimize array reference list init");
			pointer = llvm_emit_array_gep(c, ref, i);
		}
		else
		{
			llvm_value_set_address(c, &pointer, value, element->type, ref->alignment);
		}
		// If this is an initializer, we want to actually run the initialization recursively.
		if (expr_is_const_initializer(element))
		{
			llvm_emit_const_initialize_reference(c, &pointer, element);
			continue;
		}
		if (expr_is_init_list(element))
		{
			llvm_emit_initialize_reference(c, &pointer, element);
			continue;
		}
		BEValue init_value;
		llvm_emit_expr(c, &init_value, element);
		RETURN_ON_EMPTY_BLOCK(ref);
		llvm_store(c, &pointer, &init_value);
	}
}

static void llvm_emit_designated_bitstruct_field(GenContext *c, BEValue *ref, Decl *bitstruct, Decl *member, Expr *expr, BEValue *emitted_value)
{
	ASSERT(llvm_value_is_addr(ref));
	Type *underlying_type = ref->type;
	BEValue exprval;
	if (!emitted_value)
	{
		llvm_emit_expr(c, &exprval, expr);
		emitted_value = &exprval;
	}
	LLVMValueRef val = llvm_load_value_store(c, emitted_value);
	bool is_byteswap = bitstruct_requires_byteswap(bitstruct);
	if (underlying_type->type_kind == TYPE_ARRAY)
	{
		llvm_emit_update_bitstruct_array(c, llvm_value_raw(*ref), ref->alignment, is_byteswap, member, val);
		return;
	}
	LLVMValueRef current_val = llvm_load_value(c, ref);
	if (is_byteswap) current_val = llvm_emit_bswap(c, current_val);
	current_val = llvm_emit_bitstruct_value_update(c, current_val, type_bit_size(underlying_type), llvm_get_type(c, underlying_type), member, val);
	if (is_byteswap) current_val = llvm_emit_bswap(c, current_val);
	llvm_store_raw(c, ref, current_val);
}

static void llvm_emit_initialize_designated_const_range(GenContext *c, BEValue *ref, Type *type, AlignSize offset, DesignatorElement** current, DesignatorElement **last, Expr *expr, BEValue *emitted_value)
{
	DesignatorElement *curr = current[0];
	llvm_value_addr(c, ref);

	ASSERT(curr->kind == DESIGNATOR_RANGE);

	BEValue emitted_local;
	if (!emitted_value)
	{
		llvm_emit_expr(c, &emitted_local, expr);
		emitted_value = &emitted_local;
	}
	ASSERT(type_is_arraylike(ref->type));
	Type *base = type_flatten(type->array.base);
	for (ArrayIndex i = curr->index; i <= curr->index_end; i++)
	{
		BEValue new_ref = llvm_emit_array_gep(c, ref, i);
		llvm_emit_initialize_designated_element(c, &new_ref, base, offset, current + 1, last, expr, emitted_value);
	}
}

static void llvm_emit_initialize_designated_element(GenContext *c, BEValue *ref, Type *type, AlignSize offset, DesignatorElement** current,
                                                    DesignatorElement **last, Expr *expr, BEValue *emitted_value)
{
	BEValue value;
	if (current > last)
	{
		if (emitted_value)
		{
			llvm_store(c, ref, emitted_value);
			return;
		}
		if (expr_is_const_initializer(expr))
		{
			llvm_emit_const_initialize_reference(c, ref, expr);
			return;
		}
		if (expr_is_init_list(expr))
		{
			llvm_emit_initialize_reference(c, ref, expr);
			return;
		}
		BEValue val;
		RETURN_ON_EMPTY_BLOCK(ref);
		llvm_emit_expr(c, &val, expr);
		RETURN_ON_EMPTY_BLOCK(ref);
		llvm_store(c, ref, &val);
		return;
	}
	DesignatorElement *curr = current[0];
	switch (curr->kind)
	{
		case DESIGNATOR_FIELD:
		{
			Decl *decl = type->decl->strukt.members[curr->index];
			if (type->type_kind == TYPE_BITSTRUCT)
			{
				llvm_emit_designated_bitstruct_field(c, ref, type->decl, decl, expr, emitted_value);
				break;
			}
			offset += decl->offset;
			Type *member_type = type_flatten(decl->type);
			int decl_alignment = decl->alignment;
			if (type->type_kind == TYPE_UNION)
			{
				llvm_value_set_address(c,
				                       &value,
				                       llvm_value_raw(*ref),
				                       member_type, type_min_alignment(ref->alignment, decl_alignment));
			}
			else
			{
				llvm_value_struct_gep(c, &value, ref, curr->index);
			}
			llvm_emit_initialize_designated_element(c, &value, member_type, offset, current + 1, last, expr, emitted_value);
			break;
		}
		case DESIGNATOR_ARRAY:
		{
			Type *base = type_flatten(type->array.base);
			offset += curr->index * type_size(base);
			value = llvm_emit_array_gep(c, ref, curr->index);
			llvm_emit_initialize_designated_element(c, &value, base, offset, current + 1, last, expr, emitted_value);
			break;
		}
		case DESIGNATOR_RANGE:
			llvm_emit_initialize_designated_const_range(c, ref, type, offset, current, last, expr, emitted_value);
			break;
		default:
			UNREACHABLE_VOID
	}
}

static inline void llvm_emit_initialize_reference_designated_bitstruct_array(GenContext *c, BEValue *ref, Decl *bitstruct, Expr **elements, Expr *splat)
{
	bool is_byteswap = bitstruct_requires_byteswap(bitstruct);
	llvm_value_addr(c, ref);
	if (splat)
	{
		BEValue splat_val;
		llvm_emit_expr(c, &splat_val, splat);
		RETURN_ON_EMPTY_BLOCK(ref);
		llvm_store(c, ref, &splat_val);
	}
	else
	{
		llvm_store_zero(c, ref);
	}
	AlignSize alignment = ref->alignment;
	LLVMValueRef array_ptr = llvm_value_raw(*ref);
	// Now walk through the elements.
	FOREACH(Expr *, designator, elements)
	{
		ASSERT(vec_size(designator->designator_expr.path) == 1);
		DesignatorElement *element = designator->designator_expr.path[0];
		ASSERT(element->kind == DESIGNATOR_FIELD);
		Decl *member = bitstruct->strukt.members[element->index];
		BEValue val;
		llvm_emit_expr(c, &val, designator->designator_expr.value);
		RETURN_ON_EMPTY_BLOCK(ref);
		llvm_emit_update_bitstruct_array(c, array_ptr, alignment, is_byteswap, member, llvm_load_value_store(c, &val));
	}
}

static inline void llvm_emit_initialize_reference_designated_bitstruct(GenContext *c, BEValue *ref, Decl *bitstruct, Expr **elements, Expr *splat)
{
	Type *underlying_type = type_lowering(ref->type);
	if (underlying_type->type_kind == TYPE_ARRAY)
	{
		llvm_emit_initialize_reference_designated_bitstruct_array(c, ref, bitstruct, elements, splat);
		return;
	}
	LLVMTypeRef type = llvm_get_type(c, underlying_type);
	bool is_byteswap = bitstruct_requires_byteswap(bitstruct);
	LLVMValueRef data;
	if (!splat)
	{
		data = LLVMConstNull(type);
	}
	else
	{
		BEValue splat_val;
		llvm_emit_expr(c, &splat_val, splat);
		RETURN_ON_EMPTY_BLOCK(ref);
		llvm_value_rvalue(c, &splat_val);
		data = llvm_value_raw(splat_val);
		if (is_byteswap) data = llvm_emit_bswap(c, data);
	}
	TypeSize bits = type_bit_size(underlying_type);

	// Now walk through the elements.
	FOREACH(Expr *, designator, elements)
	{
		ASSERT(vec_size(designator->designator_expr.path) == 1);
		DesignatorElement *element = designator->designator_expr.path[0];
		ASSERT(element->kind == DESIGNATOR_FIELD);
		Decl *member = bitstruct->strukt.members[element->index];
		BEValue val;
		llvm_emit_expr(c, &val, designator->designator_expr.value);
		RETURN_ON_EMPTY_BLOCK(ref);
		data = llvm_emit_bitstruct_value_update(c, data, bits, type, member, llvm_load_value_store(c, &val));
	}
	if (is_byteswap) data = llvm_emit_bswap(c, data);
	llvm_store_raw(c, ref, data);
}

static inline void llvm_emit_initialize_reference_designated(GenContext *c, BEValue *ref, Expr *expr)
{

	Expr **elements = expr->designated_init.list;
	Expr *splat = expr->designated_init.splat;
	ASSERT(vec_size(elements));
	Type *type = type_flatten(expr->type);
	ASSERT(type->type_kind != TYPE_SLICE);
	if (type->type_kind == TYPE_BITSTRUCT)
	{
		llvm_emit_initialize_reference_designated_bitstruct(c, ref, type->decl, elements, splat);
		return;
	}

	// Make sure we have an address.
	llvm_value_addr(c, ref);

	// Clear the memory
	if (splat)
	{
		BEValue splat_value;
		llvm_emit_expr(c, &splat_value, splat);
		RETURN_ON_EMPTY_BLOCK(ref);
		llvm_store(c, ref, &splat_value);
	}
	else
	{
		llvm_store_zero(c, ref);
	}

	// Now walk through the elements.
	FOREACH(Expr *, designator, elements)
	{
		DesignatorElement **last_element = designator->designator_expr.path + vec_size(designator->designator_expr.path) - 1;
		llvm_emit_initialize_designated_element(c, ref, type, 0, designator->designator_expr.path, last_element,
		                                        designator->designator_expr.value, NULL);
		RETURN_ON_EMPTY_BLOCK(ref);
	}
}


LLVMValueRef llvm_emit_const_bitstruct_array(GenContext *c, ConstInitializer *initializer)
{
	Decl *decl = initializer->type->decl;
	Type *base_type = decl->strukt.container_type->type;
	int elements = base_type->array.len;
	LLVMValueRef stack_data[MAX_AGG];
	LLVMValueRef* slots = elements > MAX_AGG ? MALLOC(elements * sizeof(LLVMValueRef)) : stack_data;
	for (int i = 0; i < elements; i++)
	{
		slots[i] = llvm_get_zero_raw(c->byte_type);
	}
	Decl **members = decl->strukt.members;
	ASSERT(vec_size(members) == vec_size(initializer->init_struct));
	FOREACH_IDX(i, ConstInitializer *, init, initializer->init_struct)
	{
		Decl *member = members[i];
		int start_bit = (int)member->var.start_bit;
		int end_bit = (int)member->var.end_bit;
		Type *member_type = type_flatten(member->type);
		if (init->kind == CONST_INIT_ZERO) continue;
		ASSERT(init->kind == CONST_INIT_VALUE);
		Expr *expr = init->init_value;

		// Special case for bool
		if (member_type == type_bool)
		{
			ASSERT(expr_is_const_bool(expr));
			ASSERT(start_bit == end_bit);

			// Completely skip zero.
			if (!expr->const_expr.b) continue;

			LLVMValueRef bit = llvm_emit_shl_fixed(c, LLVMConstInt(c->byte_type, 1, 0), start_bit % 8);
			int byte = start_bit / 8;
			LLVMValueRef current_value = slots[byte];
			slots[byte] = llvm_emit_or_raw(c, current_value, bit);
			continue;
		}
		int bit_size = end_bit - start_bit + 1;
		ASSERT(bit_size > 0 && bit_size <= 128);
		BEValue val;
		llvm_emit_const_expr(c, &val, init->init_value);
		ASSERT(val.kind == BE_VALUE);
		LLVMValueRef value = llvm_value_raw(val);
		value = llvm_mask_low_bits(c, value, bit_size);

		// Run in reverse on BE
		bool reverse = bitstruct_is_big_endian(decl);

		for (int bits_done = 0; bits_done < bit_size; )
		{
			int dest_bit = start_bit + bits_done;
			int dest_byte = dest_bit / 8;
			int bit_in_byte = dest_bit % 8;
			int bits_this_step = MIN(bit_size - bits_done, 8 - bit_in_byte);
			int src_shift = reverse ? bit_size - bits_done - bits_this_step : bits_done;

			LLVMValueRef chunk = src_shift ? llvm_emit_lshr_fixed(c, value, src_shift) : value;
			chunk = llvm_zext_trunc(c, chunk, c->byte_type);
			if (bits_this_step < 8)
			{
				chunk = llvm_emit_and_raw(c, chunk, llvm_const_low_bitmask(c, c->byte_type, 8, bits_this_step));
			}
			if (bit_in_byte > 0)
			{
				chunk = llvm_emit_shl_fixed(c, chunk, bit_in_byte);
			}
			slots[dest_byte] = llvm_emit_or_raw(c, slots[dest_byte], chunk);
			bits_done += bits_this_step;
		}
	}
	return llvm_get_array(c->byte_type, slots, elements);
}

LLVMValueRef llvm_emit_const_bitstruct(GenContext *c, ConstInitializer *initializer)
{
	Decl *decl = initializer->type->decl;
	Type *base_type = decl->strukt.container_type->type;
	if (initializer->kind == CONST_INIT_ZERO) return llvm_get_zero(c, base_type);
	bool char_array = base_type->type_kind == TYPE_ARRAY;
	if (char_array)
	{
		return llvm_emit_const_bitstruct_array(c, initializer);
	}
	LLVMTypeRef llvm_base_type = llvm_get_type(c, base_type);
	LLVMValueRef result = llvm_get_zero_raw(llvm_base_type);
	Decl **members = decl->strukt.members;
	TypeSize base_type_size = type_size(base_type);
	TypeSize base_type_bitsize = base_type_size * 8;
	ASSERT(vec_size(members) == vec_size(initializer->init_struct));
	FOREACH_IDX(i, ConstInitializer *, val, initializer->init_struct)
	{
		Decl *member = members[i];
		int start_bit = member->var.start_bit;
		int end_bit = member->var.end_bit;
		int bit_size = end_bit - start_bit + 1;
		ASSERT(bit_size > 0 && bit_size <= 128);
		LLVMValueRef value;
		if (val->kind == CONST_INIT_ZERO)
		{
			value = val->type == type_bool ? llvm_get_zero_raw(c->byte_type) : llvm_get_zero(c, val->type);
		}
		else
		{
			BEValue entry;
			ASSERT(val->kind == CONST_INIT_VALUE);
			llvm_emit_const_expr(c, &entry, val->init_value);
			value = llvm_load_value_store(c, &entry);
		}
		value = llvm_zext_trunc(c, value, llvm_base_type);
		if (bit_size < base_type_bitsize)
		{
			LLVMValueRef mask = llvm_emit_lshr_fixed(c, llvm_get_ones_raw(llvm_base_type), base_type_bitsize - bit_size);
			value = llvm_emit_and_raw(c, mask, value);
		}
		if (start_bit > 0)
		{
			value = llvm_emit_shl_fixed(c, value, start_bit);
		}
		result = llvm_emit_or_raw(c, value, result);
	}
	if (bitstruct_requires_byteswap(decl))
	{
		return LLVMConstBswap(result);
	}
	return result;
}


/**
 * Initialize a constant aggregate type.
 */
static inline void llvm_emit_const_initialize_reference(GenContext *c, BEValue *ref, Expr *expr)
{
	ASSERT(expr_is_const_initializer(expr));
	ASSERT(type_flatten(expr->type)->type_kind != TYPE_SLICE);
	llvm_emit_const_init_ref(c, ref, expr->const_expr.initializer, true);
}

/**
 * Initialize an aggregate type.
 *
 * There are three methods:
 * 1. Create a constant and store it in a global, followed by a memcopy from this global.
 *    this is what Clang does for elements up to 4 pointers wide.
 * 2. For empty elements, we do a memclear.
 * 3. For the rest use GEP into the appropriate elements.
 */
static inline void llvm_emit_initialize_reference(GenContext *c, BEValue *ref, Expr *expr)
{
	switch (expr->expr_kind)
	{
		case EXPR_INITIALIZER_LIST:
			llvm_emit_initialize_reference_list(c, ref, expr);
			break;
		case EXPR_DESIGNATED_INITIALIZER_LIST:
			llvm_emit_initialize_reference_designated(c, ref, expr);
			break;
		default:
			UNREACHABLE_VOID
	}
}

INLINE LLVMValueRef llvm_emit_add_inc_int(GenContext *c, SourceLocId span, BEValue *original, int diff, bool allow_wrap, Type *type, LLVMValueRef diff_value)
{
	LLVMValueRef orignal_val = llvm_value_raw(*original);
	if (!allow_wrap)
	{
		if (type_is_signed_any(type))
		{
			return diff > 0
				   ? LLVMBuildNSWAdd(c->builder, orignal_val, diff_value, "addnsw")
				   : LLVMBuildNSWSub(c->builder, orignal_val, diff_value, "subnsw");
		}
		return diff > 0
			   ? LLVMBuildNUWAdd(c->builder, orignal_val, diff_value, "addnuw")
			   : LLVMBuildNUWSub(c->builder, orignal_val, diff_value, "subnuw");
	}
	return diff > 0
		   ? llvm_emit_add_int(c, original->type, orignal_val, diff_value, span)
		   : llvm_emit_sub_int(c, original->type, orignal_val, diff_value, span);

}
static inline LLVMValueRef llvm_emit_inc_dec_value(GenContext *c, SourceLocId span, BEValue *original, int diff, bool allow_wrap, int enum_size)
{
	ASSERT(!llvm_value_is_addr(original));
	LLVMValueRef orignal_val = llvm_value_raw(*original);
	Type *type = original->type;
	switch (type->type_kind)
	{
		case TYPE_POINTER:
		{
			// Use byte here, we don't need a big offset.
			LLVMValueRef add = LLVMConstInt(c->size_type, (unsigned long long)diff, diff < 0);
			return llvm_emit_pointer_gep_raw(c, orignal_val, add, type_size(type->pointer));
		}
		case ALL_FLOATS:
		{
			// We allow inc/dec on floats, which is same as f += 1.0 or f -= 1.0
			LLVMTypeRef llvm_type = llvm_get_type(c, type);
			LLVMValueRef add = LLVMConstReal(llvm_type, (double)diff);
			return LLVMBuildFAdd(c->builder, orignal_val, add, "fincdec");
		}
		case ALL_INTS:
		{
			// Instead of negative numbers do dec/inc with a positive number.
			LLVMTypeRef llvm_type = llvm_get_type(c, type);
			LLVMValueRef diff_value = LLVMConstInt(llvm_type, 1, false);
			LLVMValueRef after_value = llvm_emit_add_inc_int(c, span, original, diff, allow_wrap && !enum_size, type, diff_value);
			if (!enum_size) return after_value;
			LLVMValueRef comp_value = LLVMConstInt(llvm_type, diff < 0 ? 0 : enum_size - 1, false);
			LLVMValueRef result_value = LLVMConstInt(llvm_type, diff < 0 ? enum_size - 1 : 0, false);
			return LLVMBuildSelect(c->builder, LLVMBuildICmp(c->builder, LLVMIntEQ, orignal_val, comp_value, ""), result_value, after_value, "enumwrap");
		}
		case VECTORS:
		{
			Type *element = type_lowering(type->array.base);
			LLVMValueRef diff_value;
			bool is_integer = type_kind_is_any_integer(element->type_kind);
			bool is_ptr = false;
			if (is_integer)
			{
				diff_value = LLVMConstInt(llvm_get_type(c, element), 1, false);
			}
			else if ((is_ptr = element->type_kind == TYPE_POINTER))
			{
				diff_value = llvm_const_int(c, type_sz, diff);
			}
			else
			{
				ASSERT_AT(span, type_is_float(element));
				diff_value = LLVMConstReal(llvm_get_type(c, element), diff);
			}
			ArrayIndex width = type->array.len;
			LLVMValueRef val = llvm_const_vec(c, diff_value, width);
			if (is_integer)
			{
				LLVMValueRef after_value = diff > 0
					   ? llvm_emit_add_int(c, original->type, orignal_val, val, span)
					   : llvm_emit_sub_int(c, original->type, orignal_val, val, span);
				if (!enum_size) return after_value;
				LLVMTypeRef diff_type = LLVMTypeOf(diff_value);
				LLVMValueRef comp_value = llvm_const_vec(c, LLVMConstInt(diff_type, diff < 0 ? 0 : enum_size - 1, false), width);
				LLVMValueRef result_value = llvm_const_vec(c, LLVMConstInt(diff_type, diff < 0 ? enum_size - 1 : 0, false), width);
				return LLVMBuildSelect(c->builder, LLVMBuildICmp(c->builder, LLVMIntEQ, orignal_val, comp_value, ""), result_value, after_value, "enumwrap");
			}
			if (is_ptr)
			{
				return llvm_emit_ptradd_raw(c, orignal_val, val, type_size(element->pointer));
			}
			return LLVMBuildFAdd(c->builder, orignal_val, val, "fincdec");
		}
		default:
			UNREACHABLE
	}
}


static void llvm_emit_vec_comp(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs, BinaryOp binary_op,
                               Type *type)
{
	LLVMValueRef res;
	LLVMValueRef lhs_val = llvm_value_raw(*lhs);
	LLVMValueRef rhs_val = llvm_value_raw(*rhs);
	if (type_flat_is_floatlike(lhs->type))
	{
		switch (binary_op)
		{
			case BINARYOP_VEC_EQ: res = LLVMBuildFCmp(c->builder, LLVMRealOEQ, lhs_val, rhs_val, "eq"); break;
			case BINARYOP_VEC_NE: res = LLVMBuildFCmp(c->builder, LLVMRealUNE, lhs_val, rhs_val, "ne"); break;
			case BINARYOP_VEC_GE: res = LLVMBuildFCmp(c->builder, LLVMRealOGE, lhs_val, rhs_val, "ge"); break;
			case BINARYOP_VEC_GT: res = LLVMBuildFCmp(c->builder, LLVMRealOGT, lhs_val, rhs_val, "gt"); break;
			case BINARYOP_VEC_LE: res = LLVMBuildFCmp(c->builder, LLVMRealOLE, lhs_val, rhs_val, "le"); break;
			case BINARYOP_VEC_LT: res = LLVMBuildFCmp(c->builder, LLVMRealOLT, lhs_val, rhs_val, "lt"); break;
			default: UNREACHABLE_VOID
		}
	}
	else
	{
		bool is_signed = type_is_signed(lhs->type->array.base);
		switch (binary_op)
		{
			case BINARYOP_VEC_EQ: res = LLVMBuildICmp(c->builder, LLVMIntEQ, lhs_val, rhs_val, "eq"); break;
			case BINARYOP_VEC_NE: res = LLVMBuildICmp(c->builder, LLVMIntNE, lhs_val, rhs_val, "ne"); break;
			case BINARYOP_VEC_GE: res = LLVMBuildICmp(c->builder, is_signed ? LLVMIntSGE : LLVMIntUGE, lhs_val, rhs_val, "ge"); break;
			case BINARYOP_VEC_GT: res = LLVMBuildICmp(c->builder, is_signed ? LLVMIntSGT : LLVMIntUGT, lhs_val, rhs_val, "gt"); break;
			case BINARYOP_VEC_LE: res = LLVMBuildICmp(c->builder, is_signed ? LLVMIntSLE : LLVMIntULE, lhs_val, rhs_val, "le"); break;
			case BINARYOP_VEC_LT: res = LLVMBuildICmp(c->builder, is_signed ? LLVMIntSLT : LLVMIntULT, lhs_val, rhs_val, "lt"); break;
			default: UNREACHABLE_VOID
		}
	}
	llvm_value_set(result, res, type);
}

static inline void llvm_emit_inc_dec_change(GenContext *c, BEValue *addr, BEValue *after, BEValue *before,
											Expr *expr, int diff, bool allow_wrap)
{
	EMIT_EXPR_LOC(c, expr);

	// Copy the address and make it a value.
	BEValue value = *addr;
	llvm_value_rvalue(c, &value);

	// Store the original value if we want it
	if (before) *before = value;

	Type *flat = type_flatten(expr->type);
	int enum_values = 0;
	while (true)
	{
		switch (flat->type_kind)
		{
			case TYPE_ENUM:
				enum_values = vec_size(flat->decl->enums.values);
				break;
			case TYPE_VECTOR:
				flat = type_flatten(flat->array.base);
				continue;
			default:
				break;
		}
		break;
	}

	LLVMValueRef after_value = llvm_emit_inc_dec_value(c, expr->loc, &value, diff, allow_wrap, enum_values);

	// Store the result aligned.
	llvm_store_raw(c, addr, after_value);
	if (after) llvm_value_set(after, after_value, addr->type);
}

static inline bool expr_is_vector_subscript(Expr *expr)
{
	if (expr->expr_kind != EXPR_SUBSCRIPT) return false;
	Type *type = type_lowering(exprptr(expr->subscript_expr.expr)->type);
	return type_kind_is_real_vector(type->type_kind);
}

/**
 * This method implements the common ++x and --x operators on bitstructs
 */
static inline void llvm_emit_pre_post_inc_dec_bitstruct(GenContext *c, BEValue *be_value, Expr *lhs, int diff, bool pre)
{
	Expr *parent_expr = lhs->access_resolved_expr.parent;

	// Grab the parent
	BEValue parent;
	Decl *member = lhs->access_resolved_expr.ref;
	llvm_emit_expr(c, &parent, parent_expr);
	Decl *parent_decl = llvm_emit_bitstruct_member(c, &parent, type_flatten(parent_expr->type)->decl, member);

	BEValue value = parent;
	llvm_extract_bitvalue(c, &value, parent_decl, member);
	LLVMValueRef value_start = llvm_load_value_store(c, &value);
	LLVMValueRef result = diff < 0
		? llvm_emit_sub_int(c, value.type, value_start, llvm_const_int(c, value.type, -diff), lhs->loc)
		: llvm_emit_add_int(c, value.type, value_start, llvm_const_int(c, value.type, diff), lhs->loc);

	llvm_value_set(be_value, pre ? result : value_start, value.type);

	if (type_lowering(parent_decl->type)->type_kind == TYPE_ARRAY)
	{
		llvm_emit_bitassign_array(c, result, parent, parent_decl, member);
		return;
	}

	// To start the assign, pull out the current value.
	LLVMValueRef current_value = llvm_load_value_store(c, &parent);
	bool bswap = bitstruct_requires_byteswap(parent_decl);
	if (bswap) current_value = llvm_emit_bswap(c, current_value);
	current_value = llvm_emit_bitstruct_value_update(c, current_value, type_size(parent_decl->type) * 8, LLVMTypeOf(current_value), member, result);
	if (bswap) current_value = llvm_emit_bswap(c, current_value);
	llvm_store_raw(c, &parent, current_value);
}

/**
 * This method implements the common ++x and --x operators on vector elements
 */
static inline void llvm_emit_pre_post_inc_dec_vector(GenContext *c, BEValue *value, Expr *expr, int diff, bool pre)
{
	// First grab the address
	BEValue addr;
	llvm_emit_exprid(c, &addr, expr->subscript_expr.expr);
	llvm_value_addr(c, &addr);
	Type *vec = addr.type;
	ASSERT(type_kind_is_real_vector(vec->type_kind));
	Type *element = vec->array.base;

	// Now let's get the subscript and store it in value
	llvm_emit_exprid(c, value, expr->subscript_expr.index.expr);
	LLVMValueRef index = llvm_emit_vector_index(c, expr, value, vec->array.len);

	// But we also want the value (of the full vector)
	*value = addr;
	llvm_value_rvalue(c, value);
	LLVMValueRef vector = llvm_value_raw(*value);

	// We're now done, we can extract the current value:
	BEValue current_res;
	llvm_value_set(&current_res, LLVMBuildExtractElement(c->builder, vector, index, ""), element);

	Type *flat = type_flatten(element);
	int enum_values = flat->type_kind == TYPE_ENUM ? vec_size(flat->decl->enums.values) : 0;

	// Calculate the new value.
	LLVMValueRef new_value = llvm_emit_inc_dec_value(c, expr->loc, &current_res, diff, false, enum_values);

	// We update the vector value.
	vector = LLVMBuildInsertElement(c->builder, vector, new_value, index, "");

	// And store it.
	llvm_store_raw(c, &addr, vector);

	// And set the return value.
	llvm_value_set(value, pre ? new_value : llvm_value_raw(current_res), element);
}

static inline void llvm_emit_pre_post_inc_dec_swizzle(GenContext *c, BEValue *value, Expr *expr, int diff, bool pre)
{
	BEValue addr;
	llvm_emit_exprid(c, &addr, expr->swizzle_expr.parent);
	llvm_value_addr(c, &addr);
	LLVMValueRef vector = llvm_load_value_store(c, &addr);

	BEValue current_res;
	llvm_emit_swizzle_from_value(c, vector, &current_res, expr);

	Type *flat = type_flatten(current_res.type->array.base);
	int enum_values = flat->type_kind == TYPE_ENUM ? vec_size(flat->decl->enums.values) : 0;
	LLVMValueRef new_value = llvm_emit_inc_dec_value(c, expr->loc, &current_res, diff, false, enum_values);

	const char *sw_ptr = expr->swizzle_expr.swizzle;
	int vec_len = current_res.type->array.len;
	for (int i = 0; i < vec_len; i++)
	{
		LLVMValueRef val = llvm_emit_extract_value(c, new_value, i);
		vector = llvm_emit_insert_value(c, vector, val, SWIZZLE_INDEX(sw_ptr[i]));
	}
	llvm_store_raw(c, &addr, vector);

	llvm_value_set(value, pre ? new_value : llvm_value_raw(current_res), current_res.type);
}

/**
 * This method implements the common ++x and --x operators
 */
static inline void llvm_emit_pre_inc_dec(GenContext *c, BEValue *value, Expr *expr, int diff, bool allow_wrap)
{
	if (expr_is_vector_subscript(expr))
	{
		llvm_emit_pre_post_inc_dec_vector(c, value, expr, diff, true);
		return;
	}
	if (expr->expr_kind == EXPR_SWIZZLE)
	{
		llvm_emit_pre_post_inc_dec_swizzle(c, value, expr, diff, true);
		return;
	}
	if (expr->expr_kind == EXPR_BITACCESS)
	{
		llvm_emit_pre_post_inc_dec_bitstruct(c, value, expr, diff, true);
		return;
	}
	// Pull out the address, also allowing temporaries.
	BEValue addr;
	llvm_emit_expr(c, &addr, expr);
	llvm_value_addr(c, &addr);

	// Set the value to the new value.
	llvm_emit_inc_dec_change(c, &addr, value, NULL, expr, diff, allow_wrap);
}

static void llvm_emit_panic_deref_check(GenContext *c, LLVMValueRef ptr, AlignSize alignment, Expr *inner)
{
	scratch_buffer_clear();
	loc_to_scratch(inner->loc);
	const char *text = scratch_buffer_to_string();
	AlignSize check_alignment = c->emitting_load_store_check ? 1 : alignment;
	if (!llvm_panic_functions_available(c))
	{
		LLVMValueRef check = LLVMBuildICmp(c->builder, LLVMIntEQ, ptr, llvm_get_zero(c, inner->type), "checknull");
		llvm_emit_panic_on_true(c, check, PANIC_FN_NULL_POINTER, inner->loc, text, NULL, NULL);
		if (check_alignment > 1) llvm_emit_alignment_check(c, ptr, alignment, inner->loc);
		return;
	}

	LLVMValueRef as_int = LLVMBuildPtrToInt(c->builder, ptr, c->size_type, "");
	LLVMValueRef failed = LLVMBuildICmp(c->builder, LLVMIntEQ, as_int, LLVMConstNull(c->size_type), "checknull");
	if (check_alignment > 1)
	{
		LLVMValueRef rem = LLVMBuildAnd(c->builder, as_int, LLVMConstInt(c->size_type, alignment - 1, false), "");
		LLVMValueRef unaligned = LLVMBuildICmp(c->builder, LLVMIntNE, rem, LLVMConstNull(c->size_type), "");
		failed = LLVMBuildOr(c->builder, failed, unaligned, "");
	}
	LLVMValueRef args[2] = { as_int, LLVMConstInt(c->size_type, alignment, false) };
	llvm_emit_panic_function_check(c, failed, PANIC_FN_DEREF, type_sz, inner->loc, text, args);
}

static inline void llvm_emit_deref(GenContext *c, BEValue *value, Expr *inner, Type *type)
{
	switch (inner->expr_kind)
	{
		case EXPR_UNARY:
			switch (inner->unary_expr.operator)
			{
				case UNARYOP_ADDR:
					llvm_emit_expr(c, value, inner->unary_expr.expr);
					return;
				case UNARYOP_TADDR:
					llvm_emit_expr(c, value, inner->unary_expr.expr);
					llvm_value_addr(c, value);
					return;
				default:
					break;
			}
			break;
		case EXPR_SUBSCRIPT_ADDR:
			llvm_emit_subscript_addr(c, value, inner);
			return;
		default:
			break;
	}
	if (!llvm_emit_rvalue_in_block(c, value, inner)) RETURN_EMPTY_BLOCK(value);
	AlignSize alignment = type_abi_alignment(type);
	bool is_const = expr_is_const_pointer(inner);
	if (is_const) alignment = type_min_alignment_size((ByteSize)inner->const_expr.ptr, alignment);
	if (safe_mode_enabled() && !is_const && !llvm_is_global_eval(c)) llvm_emit_panic_deref_check(c, llvm_value_raw(*value), alignment, inner);
	llvm_value_set_address_from_pointer(c, value, llvm_value_raw(*value), type, alignment);
}

/**
 * Emit the common x++ and x-- operations.
 */
static inline void llvm_emit_post_inc_dec(GenContext *c, BEValue *value, Expr *expr, int diff, bool allow_wrap)
{
	if (expr_is_vector_subscript(expr))
	{
		llvm_emit_pre_post_inc_dec_vector(c, value, expr, diff, false);
		return;
	}
	if (expr->expr_kind == EXPR_SWIZZLE)
	{
		llvm_emit_pre_post_inc_dec_swizzle(c, value, expr, diff, false);
		return;
	}
	if (expr->expr_kind == EXPR_BITACCESS)
	{
		llvm_emit_pre_post_inc_dec_bitstruct(c, value, expr, diff, false);
		return;
	}

	// Retrieve the address, creating a temp in case this is
	// a temporary value (this gives us a lot of flexibility for temporaries)
	BEValue addr;
	if (!llvm_emit_folded_in_block(c, &addr, expr)) RETURN_EMPTY_BLOCK(value);
	llvm_value_addr(c, &addr);

	// Perform the actual dec/inc to generate the new value.
	llvm_emit_inc_dec_change(c, &addr, NULL, value, expr, diff, allow_wrap);
}

static void llvm_emit_dynamic_method_addr(GenContext *c, BEValue *value, Expr *expr)
{
	if (!llvm_emit_rvalue_in_block(c, value, expr->access_resolved_expr.parent)) RETURN_EMPTY_BLOCK(value);
	llvm_emit_type_from_any(c, value);
	LLVMValueRef introspect = LLVMBuildIntToPtr(c->builder, llvm_value_raw(*value), c->ptr_type, "");

	Decl *dyn_fn = expr->access_resolved_expr.ref;
	LLVMValueRef func = llvm_emit_dynamic_search(c, introspect, dyn_fn->name);

	llvm_value_set(value, func, type_get_func_ptr(dyn_fn->type));
}

static void llvm_emit_unary_expr(GenContext *c, BEValue *value, Expr *expr)
{
	Type *type = type_lowering(expr->unary_expr.expr->type);
	Expr *inner = expr->unary_expr.expr;

	switch (expr->unary_expr.operator)
	{
		case UNARYOP_ERROR:
			FATAL_ERROR("Illegal unary op %d", expr->unary_expr.operator);
		case UNARYOP_PLUS:
			// Folded
			UNREACHABLE_VOID
		case UNARYOP_NOT:
			if (!llvm_emit_rvalue_in_block(c, value, inner)) RETURN_EMPTY_BLOCK(value);
			if (type_flat_is_vector(type))
			{
				Type *vec_type = type_vector_type(type);
				LLVMValueRef llvm_value;
				if (type_is_float(vec_type))
				{
					llvm_value = LLVMBuildFCmp(c->builder, LLVMRealOEQ, llvm_value_raw(*value), LLVMConstNull(LLVMTypeOf(llvm_value_raw(*value))), "not");
				}
				else
				{
					llvm_value = LLVMBuildICmp(c->builder, LLVMIntEQ, llvm_value_raw(*value), LLVMConstNull(LLVMTypeOf(llvm_value_raw(*value))), "not");
				}
				llvm_value_set(value, llvm_value, type_lowering(expr->type));
				return;
			}
			llvm_value_set_raw(value, LLVMBuildNot(c->builder, llvm_value_raw(*value), "not"));
			return;
		case UNARYOP_BITNEG:
			if (!llvm_emit_folded_in_block(c, value, inner)) RETURN_EMPTY_BLOCK(value);
			if (value->type->type_kind == TYPE_ARRAY)
			{
				llvm_value_addr(c, value);
				LLVMTypeRef big_int = LLVMIntTypeInContext(c->context, type_size(value->type) * 8);
				LLVMValueRef val = llvm_load(c, big_int, llvm_value_raw(*value), value->alignment, "");
				val = LLVMBuildNot(c->builder, val, "bnot");
				LLVMValueRef store = llvm_emit_alloca(c, big_int, value->alignment, "");
				llvm_store_to_ptr_raw_aligned(c, store, val, value->alignment);
				llvm_value_set_address(c, value, store, value->type, value->alignment);
				return;
			}
			llvm_value_rvalue(c, value);
			llvm_value_set_raw(value, LLVMBuildNot(c->builder, llvm_value_raw(*value), "bnot"));
			return;
		case UNARYOP_NEG:
			if (!llvm_emit_rvalue_in_block(c, value, inner)) RETURN_EMPTY_BLOCK(value);
			if (type_is_floatlike(type))
			{
				llvm_value_set_raw(value, LLVMBuildFNeg(c->builder, llvm_value_raw(*value), "fneg"));
				return;
			}
			ASSERT(type->canonical != type_bool);
			if (compiler.build.feature.trap_on_wrap && !type_flat_is_vector(value->type))
			{
				LLVMValueRef zero = llvm_get_zero(c, expr->unary_expr.expr->type);
				LLVMTypeRef type_to_use = llvm_get_type(c, type->canonical);
				LLVMValueRef args[2] = { zero, llvm_value_raw(*value) };
				LLVMValueRef call_res = llvm_emit_call_intrinsic(c, intrinsic_id.ssub_overflow,
																 &type_to_use, 1, args, 2);
				llvm_value_set_raw(value, llvm_emit_extract_value(c, call_res, 0));
				LLVMValueRef ok = llvm_emit_extract_value(c, call_res, 1);
				llvm_emit_panic_on_true(c, ok, PANIC_FN_NEG_OVERFLOW, expr->loc, NULL, NULL, NULL);
				return;
			}
			llvm_value_set_raw(value, LLVMBuildNeg(c->builder, llvm_value_raw(*value), "neg"));
			return;
		case UNARYOP_ADDR:
			if (inner->expr_kind == EXPR_ACCESS_RESOLVED && inner->access_resolved_expr.ref->decl_kind == DECL_FUNC)
			{
				llvm_emit_dynamic_method_addr(c, value, inner);
				return;
			}
			FALLTHROUGH;
		case UNARYOP_TADDR:
			if (!llvm_emit_folded_in_block(c, value, inner)) RETURN_EMPTY_BLOCK(value);
			// Create an addr
			llvm_value_addr(c, value);
			// Transform to value
			value->kind = BE_VALUE;
			value->type = type_lowering(expr->type);
			return;
		case UNARYOP_DEREF:
			llvm_emit_deref(c, value, inner, expr->type);
			return;
		case UNARYOP_INC:
			llvm_emit_pre_inc_dec(c, value, inner, 1, !expr->unary_expr.no_wrap);
			return;
		case UNARYOP_DEC:
			llvm_emit_pre_inc_dec(c, value, inner, -1, !expr->unary_expr.no_wrap);
			return;
	}
	UNREACHABLE_VOID
}


static void llvm_emit_trap_negative(GenContext *c, Expr *expr, BEValue *index_val)
{
	if (!safe_mode_enabled()) return;
	if (type_is_integer_unsigned(expr->type->canonical)) return;

	LLVMValueRef zero = llvm_const_int(c, expr->type, 0);
	LLVMValueRef ok = LLVMBuildICmp(c->builder, LLVMIntSLT, llvm_value_raw(*index_val), zero, "underflow");
	llvm_emit_panic_on_true(c, ok, PANIC_FN_SLICE_START_NEGATIVE, expr->loc, NULL, index_val, NULL);
}

static void llvm_emit_trap_zero(GenContext *c, Type *type, LLVMValueRef value, PanicFunction id, SourceLocId loc)
{
	if (!safe_mode_enabled() || llvm_is_global_eval(c)) return;

	ASSERT(type == type_flatten(type));

	if (type_flat_is_vector(type))
	{
		Type *base_type = type->array.base;
		LLVMTypeRef llvm_type = llvm_get_type(c, type);
		if (type_is_float(base_type))
		{
			value = llvm_emit_call_intrinsic(c, intrinsic_id.fabs, &llvm_type, 1, &value, 1);
			value = llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_fmin, &llvm_type, 1, &value, 1);
		}
		else
		{
			value = llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_umin, &llvm_type, 1, &value, 1);
		}
		// Set the value to the base type.
		type = base_type;
	}

	LLVMValueRef zero = llvm_get_zero(c, type);
	LLVMValueRef ok = type_is_integer(type) ? LLVMBuildICmp(c->builder, LLVMIntEQ, value, zero, "zero") : LLVMBuildFCmp(c->builder, LLVMRealOEQ, value, zero, "zero");
	llvm_emit_panic_on_true(c, ok, id, loc, NULL, NULL, NULL);
}


static void llvm_emit_trap_invalid_shift(GenContext *c, LLVMValueRef value, Type *type, bool is_signed_amount, SourceLocId loc)
{
	if (!safe_mode_enabled() || llvm_is_global_eval(c)) return;
	BEValue val;
	type = type_flatten(type);
	BitSize amount_bits = type_size(type_flat_is_vector(type) ? type->array.base : type) * 8;
	Type *amount_type = is_signed_amount ? type_int_signed_by_bitsize(amount_bits) : type_int_unsigned_by_bitsize(amount_bits);
	if (type_flat_is_vector(type))
	{
		Type *vec_base = type->array.base;
		int type_bit_size = type_size(vec_base) * 8;
		LLVMTypeRef llvm_type = llvm_get_type(c, type);
		LLVMValueRef max = llvm_const_int(c, vec_base, type_bit_size);
		if (type_is_unsigned(vec_base))
		{
			LLVMValueRef flat_max = llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_umax, &llvm_type, 1, &value, 1);
			LLVMValueRef equal_or_greater = LLVMBuildICmp(c->builder, LLVMIntUGE, flat_max, max, "shift_exceeds");
			llvm_value_set(&val, flat_max, amount_type);
			llvm_emit_panic_on_true(c, equal_or_greater, PANIC_FN_SHIFT, loc, NULL, &val, NULL);
			return;
		}
		LLVMValueRef flat_min = llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_smin, &llvm_type, 1, &value, 1);
		LLVMValueRef zero = llvm_const_int(c, vec_base, 0);
		LLVMValueRef negative = LLVMBuildICmp(c->builder, LLVMIntSLT, flat_min, zero, "shift_underflow");
		llvm_value_set(&val, flat_min, amount_type);
		llvm_emit_panic_on_true(c, negative, PANIC_FN_SHIFT, loc, NULL, &val, NULL);
		LLVMValueRef flat_max = llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_smax, &llvm_type, 1, &value, 1);
		LLVMValueRef equal_or_greater = LLVMBuildICmp(c->builder, LLVMIntSGE, flat_max, max, "shift_exceeds");
		llvm_value_set(&val, flat_max, amount_type);
		llvm_emit_panic_on_true(c, equal_or_greater, PANIC_FN_SHIFT, loc, NULL, &val, NULL);
		return;
	}
	llvm_value_set(&val, value, amount_type);
	int type_bit_size = type_size(type) * 8;
	LLVMValueRef max = llvm_const_int(c, type, type_bit_size);
	if (type_is_unsigned(type))
	{
		LLVMValueRef equal_or_greater = LLVMBuildICmp(c->builder, LLVMIntUGE, value, max, "shift_exceeds");
		llvm_emit_panic_on_true(c, equal_or_greater, PANIC_FN_SHIFT, loc, NULL, &val, NULL);
		return;
	}
	LLVMValueRef zero = llvm_const_int(c, type, 0);
	LLVMValueRef negative = LLVMBuildICmp(c->builder, LLVMIntSLT, value, zero, "shift_underflow");
	llvm_emit_panic_on_true(c, negative, PANIC_FN_SHIFT, loc, NULL, &val, NULL);
	LLVMValueRef equal_or_greater = LLVMBuildICmp(c->builder, LLVMIntSGE, value, max, "shift_exceeds");
	llvm_emit_panic_on_true(c, equal_or_greater, PANIC_FN_SHIFT, loc, NULL, &val, NULL);
}

static LLVMValueRef llvm_emit_shift_amount(GenContext *c, LLVMValueRef amount, Type *amount_type, LLVMValueRef lhs_value, Type *lhs_type, SourceLocId loc)
{
	bool is_signed = type_is_signed(type_kind_is_real_vector(amount_type->type_kind) ? amount_type->array.base : amount_type);
	LLVMTypeRef type = LLVMTypeOf(lhs_value);
	LLVMValueRef result = is_signed ? llvm_sext_trunc(c, amount, type) : llvm_zext_trunc(c, amount, type);
	llvm_emit_trap_invalid_shift(c, result, lhs_type, is_signed, loc);
	return result;
}

static LLVMValueRef llvm_or(GenContext *c, LLVMValueRef left, LLVMValueRef right)
{
	return left ? LLVMBuildOr(c->builder, left, right, "") : right;
}

static void llvm_emit_panic_slice_check(GenContext *c, SliceCheck checks, BEValue *start, BEValue *end, BEValue *len, SourceLocId loc)
{
	if (!checks || !c->current_block) return;
	Type *type = start->type;
	bool is_signed = type_is_signed(type);
	LLVMIntPredicate gt = is_signed ? LLVMIntSGT : LLVMIntUGT;
	LLVMIntPredicate ge = is_signed ? LLVMIntSGE : LLVMIntUGE;
	LLVMTypeRef int_type = llvm_get_type(c, type);
	LLVMValueRef start_val = llvm_value_raw(*start);
	LLVMValueRef end_val = end ? llvm_value_raw(*end) : LLVMGetUndef(int_type);
	LLVMValueRef len_val = len && llvm_value_raw(*len) ? llvm_value_raw(*len) : LLVMGetUndef(int_type);
	LLVMValueRef failed = NULL;
	if ((checks & SLICE_CHECK_START_GT_LEN) && (checks & SLICE_CHECK_START_NEGATIVE))
	{
		// Since len is never negative, 0 <= start <= len is a single unsigned compare.
		failed = LLVMBuildICmp(c->builder, LLVMIntUGT, start_val, len_val, "");
	}
	else if (checks & SLICE_CHECK_START_GT_LEN)
	{
		failed = LLVMBuildICmp(c->builder, gt, start_val, len_val, "");
	}
	else if (checks & SLICE_CHECK_START_NEGATIVE)
	{
		failed = LLVMBuildICmp(c->builder, LLVMIntSLT, start_val, LLVMConstNull(int_type), "");
	}
	if (checks & SLICE_CHECK_LEN_NEGATIVE)
	{
		failed = llvm_or(c, failed, LLVMBuildICmp(c->builder, gt, start_val, end_val, ""));
	}
	if (checks & SLICE_CHECK_LEN_END)
	{
		failed = llvm_or(c, failed, LLVMBuildICmp(c->builder, gt, end_val, len_val, ""));
	}
	if (checks & SLICE_CHECK_RANGE_NEGATIVE)
	{
		LLVMValueRef end_plus_one = LLVMBuildAdd(c->builder, end_val, LLVMConstInt(int_type, 1, false), "");
		failed = llvm_or(c, failed, LLVMBuildICmp(c->builder, gt, start_val, end_plus_one, ""));
	}
	if (checks & SLICE_CHECK_RANGE_END)
	{
		failed = llvm_or(c, failed, LLVMBuildICmp(c->builder, ge, end_val, len_val, ""));
	}
	LLVMValueRef args[4] = { llvm_const_int(c, type, checks), start_val, end_val, len_val };
	llvm_emit_panic_function_check(c, failed, PANIC_FN_SLICE, type, loc, NULL, args);
}


static void llvm_emit_slice_values(GenContext *c, Expr *slice, BEValue *parent_ref, BEValue *start_ref, BEValue *end_ref, bool *is_exclusive)
{
	ASSERT(slice->expr_kind == EXPR_SLICE);

	Expr *parent_expr = exprptr(slice->subscript_expr.expr);
	Type *parent_type = type_flatten(parent_expr->type);
	parent_type = type_no_optional(parent_type);
	BEValue parent_addr_x;
	llvm_emit_expr(c, &parent_addr_x, parent_expr);
	RETURN_ON_EMPTY_BLOCK_VOID();
	LLVMValueRef parent_len = NULL;
	LLVMValueRef parent_base = NULL;
	LLVMValueRef parent_addr = NULL;
	if (parent_type->type_kind == TYPE_POINTER)
	{
		llvm_value_rvalue(c, &parent_addr_x);
		RETURN_ON_EMPTY_BLOCK_VOID();
		parent_base = llvm_value_raw(parent_addr_x);
	}
	else
	{
		llvm_value_addr(c, &parent_addr_x);
		parent_addr = llvm_value_raw(parent_addr_x);
	}
	switch (parent_type->type_kind)
	{
		case TYPE_POINTER:
			break;
		case TYPE_SLICE:
		{
			BEValue slice_val = parent_addr_x;
			llvm_value_rvalue(c, &slice_val);
			parent_base = llvm_value_first(slice_val);
			parent_len = llvm_value_second(slice_val);
			break;
		}
		case TYPE_FLEXIBLE_ARRAY:
		case TYPE_ARRAY:
		case VECTORS:
			parent_base = parent_addr;
			break;
		default:
			UNREACHABLE_VOID
	}

	// Emit the start and end

	Type *start_type = (Type*)INVALID_PTR; // NOLINT
	Range range = slice->slice_expr.range;
	BEValue start_index;
	switch (range.range_type)
	{
		case RANGE_SINGLE_ELEMENT:
			UNREACHABLE_VOID
		case RANGE_DYNAMIC:
		case RANGE_CONST_LEN:
		case RANGE_CONST_END:
			if (!llvm_emit_rvalue_id_in_block(c, &start_index, range.start)) return;
			start_type = start_index.type;
			break;
		case RANGE_CONST_RANGE:
			start_type = type_sz;
			llvm_value_set_int(c, &start_index, type_sz, range.start_index);
			break;
	}

	BEValue len = { .value = NULL };
	bool check_end = true;
	bool start_from_end = range.start_from_end;
	bool end_from_end = range.end_from_end;
	bool has_end = range.range_type != RANGE_DYNAMIC || range.end;
	if (!has_end || start_from_end || end_from_end || safe_mode_enabled())
	{
		switch (parent_type->type_kind)
		{
			case TYPE_POINTER:
			case TYPE_FLEXIBLE_ARRAY:
				llvm_value_set_raw(&len, NULL);
				check_end = false;
				break;
			case TYPE_SLICE:
				ASSERT(parent_len);
				llvm_value_set(&len, parent_len, start_type);
				break;
			case TYPE_ARRAY:
			case VECTORS:
				llvm_value_set_int(c, &len, start_type, parent_type->array.len);
				break;
			default:
				UNREACHABLE_VOID
		}
	}

	// Walk from end if it is a slice from the back.
	if (start_from_end)
	{
		llvm_value_set_raw(&start_index, llvm_emit_sub_int(c, start_index.type, llvm_value_raw(len), llvm_value_raw(start_index), slice->loc));
	}

	bool merge_checks = safe_mode_enabled() && !compiler.build.feature.trap_on_wrap && llvm_panic_functions_available(c);
	SliceCheck checks = 0;

	// Check that index does not extend beyond the length.
	if (check_end && safe_mode_enabled())
	{
		if (merge_checks)
		{
			checks |= SLICE_CHECK_START_GT_LEN;
		}
		else
		{
			ASSERT(llvm_value_raw(len));
			BEValue exceeds_size;
			llvm_emit_int_comp(c, &exceeds_size, &start_index, &len, BINARYOP_GT);
			RETURN_ON_EMPTY_BLOCK_VOID();
			llvm_emit_panic_if_true(c, &exceeds_size, PANIC_FN_SLICE_START, slice->loc, NULL, &len, &start_index);
		}
	}

	// Insert trap for negative start offset for non pointers.
	if (parent_type->type_kind != TYPE_POINTER && range.range_type != RANGE_CONST_RANGE)
	{
		if (!merge_checks)
		{
			llvm_emit_trap_negative(c, exprptr(range.start), &start_index);
		}
		else if (!type_is_integer_unsigned(exprptr(range.start)->type))
		{
			checks |= SLICE_CHECK_START_NEGATIVE;
		}
	}

	// The end expression may have side effects, so the start is checked before it is evaluated.
	if (!has_end || range.range_type == RANGE_DYNAMIC)
	{
		llvm_emit_panic_slice_check(c, checks, &start_index, NULL, &len, slice->loc);
		RETURN_ON_EMPTY_BLOCK_VOID();
		checks = 0;
	}

	BEValue end_index;
	bool is_len_range = *is_exclusive = range.is_len;
	Type *end_type = start_type;
	if (has_end)
	{
		// Get the index.
		switch (range.range_type)
		{
			case RANGE_SINGLE_ELEMENT:
				UNREACHABLE_VOID
			case RANGE_DYNAMIC:
				llvm_emit_exprid(c, &end_index, range.end);
				llvm_value_rvalue(c, &end_index);
				end_type = end_index.type;
				break;
			case RANGE_CONST_LEN:
				ASSERT(range.is_len);
				llvm_value_set_int(c, &end_index, end_type, range.const_end);
				break;
			case RANGE_CONST_END:
				ASSERT(!range.is_len);
				llvm_value_set_int(c, &end_index, end_type, range.const_end);
				break;
			case RANGE_CONST_RANGE:
				llvm_value_set_int(c, &end_index, end_type, range.len_index);
				break;
		}

		// Reverse if it is "from back"
		if (end_from_end)
		{
			ASSERT(range.range_type == RANGE_DYNAMIC);
			llvm_value_set_raw(&end_index, llvm_emit_sub_int(c, end_index.type, llvm_value_raw(len), llvm_value_raw(end_index), slice->loc));
			llvm_value_rvalue(c, &end_index);
		}
		if (is_len_range)
		{
			llvm_value_set_raw(&end_index, llvm_emit_add_int(c, end_index.type, llvm_value_raw(start_index), llvm_value_raw(end_index), slice->loc));
		}

		// This will trap any bad negative index, so we're fine.
		if (merge_checks && end_index.type == start_type)
		{
			checks |= is_len_range ? SLICE_CHECK_LEN_NEGATIVE : SLICE_CHECK_RANGE_NEGATIVE;
			if (llvm_value_raw(len)) checks |= is_len_range ? SLICE_CHECK_LEN_END : SLICE_CHECK_RANGE_END;
			llvm_emit_panic_slice_check(c, checks, &start_index, &end_index, &len, slice->loc);
			RETURN_ON_EMPTY_BLOCK_VOID();
		}
		else if (safe_mode_enabled() && !llvm_is_global_eval(c))
		{
			// Start and end of different types are checked one by one.
			llvm_emit_panic_slice_check(c, checks, &start_index, NULL, &len, slice->loc);
			RETURN_ON_EMPTY_BLOCK_VOID();
			BEValue excess;
			if (is_len_range)
			{
				llvm_emit_int_comp(c, &excess, &start_index, &end_index, BINARYOP_GT);
				RETURN_ON_EMPTY_BLOCK_VOID();
				BEValue actual_end_len = end_index;
				llvm_value_set_raw(&actual_end_len, llvm_emit_sub_int(c, end_index.type, llvm_value_raw(end_index), llvm_value_raw(start_index), slice->loc));
				actual_end_len.type = type_sz;
				llvm_emit_panic_if_true(c, &excess, PANIC_FN_SLICE_LEN_NEGATIVE, slice->loc, NULL, &actual_end_len, NULL);
				if (llvm_value_raw(len))
				{
					llvm_emit_int_comp(c, &excess, &len, &end_index, BINARYOP_LT);
					RETURN_ON_EMPTY_BLOCK_VOID();
					BEValue actual_end_index = end_index;
					llvm_value_set_raw(&actual_end_index, llvm_emit_sub_int(c, end_index.type, llvm_value_raw(end_index), llvm_const_size(c, 1), slice->loc));
					llvm_emit_panic_if_true(c, &excess, PANIC_FN_SLICE_END, slice->loc, NULL, &actual_end_index, &len);
				}
			}
			else
			{
				llvm_value_rvalue(c, &start_index);
				llvm_value_rvalue(c, &end_index);
				RETURN_ON_EMPTY_BLOCK_VOID();
				LLVMValueRef val = llvm_emit_add_int(c, end_index.type, llvm_value_raw(end_index), llvm_const_int(c, end_index.type, 1), slice->loc);
				BEValue plus_one_end_index;
				llvm_value_set(&plus_one_end_index, val, end_index.type);
				llvm_emit_int_comp(c, &excess, &start_index, &plus_one_end_index, BINARYOP_GT);
				RETURN_ON_EMPTY_BLOCK_VOID();
				llvm_emit_panic_if_true(c, &excess, PANIC_FN_SLICE_RANGE_NEGATIVE, slice->loc, NULL, &start_index, &end_index);

				if (llvm_value_raw(len))
				{
					llvm_emit_int_comp(c, &excess, &len, &end_index, BINARYOP_LE);
					RETURN_ON_EMPTY_BLOCK_VOID();
					llvm_emit_panic_if_true(c, &excess, PANIC_FN_SLICE_END, slice->loc, NULL, &end_index, &len);
				}
			}
		}
	}
	else
	{
		ASSERT(llvm_value_raw(len) && "Pointer should never end up here.");
		end_type = start_type;
		llvm_value_set(&end_index, llvm_value_raw(len), end_type);
		// Use "len-range" when implicit, this avoids len - 1 here.
		*is_exclusive = true;
	}

	llvm_value_set(end_ref, llvm_value_raw(end_index), end_type);
	llvm_value_set(start_ref, llvm_value_raw(start_index), end_type);
	llvm_value_set_address(c, parent_ref, parent_base, parent_type, type_abi_alignment(parent_type));
}

static void gencontext_emit_slice(GenContext *c, BEValue *be_value, Expr *expr)
{
	// Use general function to get all the values we need (a lot!)
	BEValue parent;
	BEValue start;
	BEValue end;
	bool is_exclusive;
	llvm_emit_slice_values(c, expr, &parent, &start, &end, &is_exclusive);
	RETURN_ON_EMPTY_BLOCK(be_value);
	llvm_value_rvalue(c, &start);
	llvm_value_rvalue(c, &end);
	RETURN_ON_EMPTY_BLOCK(be_value);

	// Calculate the size
	LLVMValueRef size;
	if (is_exclusive)
	{
		size = LLVMBuildSub(c->builder, llvm_value_raw(end), llvm_value_raw(start), "size");
	}
	else
	{
		size = LLVMBuildSub(c->builder, LLVMBuildAdd(c->builder, llvm_value_raw(end), llvm_const_int(c, start.type, 1), ""), llvm_value_raw(start), "size");
	}
	LLVMValueRef start_pointer;
	Type *type = type_lowering(parent.type);
	switch (type->type_kind)
	{
		case TYPE_FLEXIBLE_ARRAY:
		case TYPE_ARRAY:
		case VECTORS:
		{
			// Move pointer
			AlignSize alignment;
			start_pointer = llvm_emit_array_gep_raw_index(c, llvm_value_raw(parent), &start, type_abi_alignment(parent.type), &alignment, type_size(type->array.base));
			break;
		}
		case TYPE_SLICE:
			start_pointer = llvm_emit_pointer_inbounds_gep_raw(c, llvm_value_raw(parent), llvm_value_raw(start), type_size(type->array.base));
			break;
		case TYPE_POINTER:
			start_pointer = llvm_emit_pointer_inbounds_gep_raw(c, llvm_value_raw(parent), llvm_value_raw(start), type_size(type->pointer));
			break;
		default:
			UNREACHABLE_VOID
	}

	// Create a new slice type
	llvm_value_aggregate_two(c, be_value, type_lowering(expr->type), start_pointer, size);
}

static void llvm_emit_slice_copy(GenContext *c, BEValue *value, Expr *expr)
{
	if (!llvm_emit_rvalue_id_in_block(c, value, expr->slice_assign_expr.right)) RETURN_EMPTY_BLOCK(value);

	BEValue assigned_to;
	if (!llvm_emit_rvalue_id_in_block(c, &assigned_to, expr->slice_assign_expr.left)) RETURN_EMPTY_BLOCK(value);

	BEValue to_pointer;
	llvm_emit_slice_pointer(c, &assigned_to, &to_pointer);
	llvm_value_rvalue(c, &to_pointer);
	RETURN_ON_EMPTY_BLOCK(value);

	BEValue from_pointer;
	BEValue from_len;
	llvm_emit_slice_pointer(c, value, &from_pointer);
	llvm_value_rvalue(c, &from_pointer);
	llvm_emit_slice_len(c, value, &from_len);
	llvm_value_rvalue(c, &from_len);

	if (safe_mode_enabled())
	{
		BEValue to_len;
		llvm_emit_slice_len(c, &assigned_to, &to_len);
		BEValue comp;
		llvm_emit_int_comp(c, &comp, &to_len, &from_len, BINARYOP_NE);
		RETURN_ON_EMPTY_BLOCK_VOID();
		llvm_emit_panic_if_true(c, &comp, PANIC_FN_SLICE_COPY, expr->loc, NULL, &to_len, &from_len);
	}


	Type *pointer_type = to_pointer.type->pointer;
	int alignment = type_abi_alignment(pointer_type);
	LLVMValueRef bytes = LLVMBuildMul(c->builder, llvm_value_raw(from_len), llvm_const_int(c, from_len.type, type_size(pointer_type)), "");
	LLVMBuildMemMove(c->builder, llvm_value_raw(to_pointer), alignment, llvm_value_raw(from_pointer), alignment, bytes);
}


static void llvm_emit_slice_assign(GenContext *c, BEValue *be_value, Expr *expr)
{
	// We will be replacing the slice assign with code that roughly looks like this:
	// size_t end = slice_end;
	// size_t slice_current = slice_start;
	// while (slice_current <= end) pointer[slice_current++] = value;

	// First, find the value assigned.
	Expr *assigned_value = exprptr(expr->slice_assign_expr.right);
	llvm_emit_expr(c, be_value, assigned_value);
	RETURN_ON_EMPTY_BLOCK(be_value);
	ASSERT(!IS_OPTIONAL(assigned_value));
	// If this is copying a big value, then first store it in a variable, this is to
	// ensure value semantics even in special cases.
	if (llvm_value_is_addr(be_value) && type_size(assigned_value->type) > 16)
	{
		LLVMValueRef address = llvm_emit_alloca(c, llvm_get_type(c, be_value->type), be_value->alignment, "tempval");
		llvm_store_to_ptr(c, address, be_value);
		// Replace the old value with this temp
		llvm_value_set_address(c, be_value, address, be_value->type, be_value->alignment);
	}
	else
	{
		llvm_value_rvalue(c, be_value);
	}

	BEValue parent;
	BEValue start;
	BEValue end;
	// Use general function to get all the values we need (a lot!)
	bool is_exclusive;
	llvm_emit_slice_values(c, exprptr(expr->slice_assign_expr.left), &parent, &start, &end, &is_exclusive);
	RETURN_ON_EMPTY_BLOCK(be_value);
	llvm_value_rvalue(c, &start);
	llvm_value_rvalue(c, &end);

	LLVMValueRef start_llvm_val = llvm_value_raw(start);
	LLVMValueRef end_llvm_val = llvm_value_raw(end);
	if (llvm_is_const(start_llvm_val) && llvm_is_const(end_llvm_val))
	{
		ASSERT(type_is_integer(start.type) && type_is_integer(end.type));
		bool signed_start = type_is_signed(start.type);
		bool signed_end = type_is_signed(end.type);
		uint64_t start_val = signed_start ? (uint64_t)LLVMConstIntGetSExtValue(start_llvm_val)
										  : (uint64_t)LLVMConstIntGetZExtValue(start_llvm_val);
		uint64_t end_val = signed_end ? (uint64_t)LLVMConstIntGetSExtValue(end_llvm_val)
									  : (uint64_t)LLVMConstIntGetZExtValue(end_llvm_val);
		if (start_val >= INT64_MAX || end_val >= INT64_MAX) return;
		ASSERT(start_val <= INT64_MAX);
		ASSERT(end_val <= INT64_MAX);
		if (start_val > end_val) return;
		if (is_exclusive)
		{
			if (start_val == end_val) return;
			end_val--;
		}
		if (end_val - start_val < SLICE_MAX_UNROLL)
		{
			BEValue addr;
			BEValue offset_val;
			for (uint64_t i = start_val; i <= end_val; i++)
			{
				llvm_value_set_int(c, &offset_val, type_sz, i);
				llvm_emit_subscript_addr_with_base(c, &addr, &parent, &offset_val, expr->loc);

				// And store the value.
				llvm_store(c, &addr, be_value);
			}
			return;
		}
	}

	// We will need to iterate for the general case.
	LLVMBasicBlockRef start_block = c->current_block;
	LLVMBasicBlockRef cond_block = llvm_basic_block_new(c, "cond");
	LLVMBasicBlockRef exit_block = llvm_basic_block_new(c, "exit");
	LLVMBasicBlockRef assign_block = llvm_basic_block_new(c, "assign");

	// First jump to the cond block.
	llvm_emit_br(c, cond_block);
	llvm_emit_block(c, cond_block);

	// We emit a phi here: value is either the start value (start_offset) or the next value (next_offset)
	// but we haven't generated the latter yet, so we defer that.
	EMIT_EXPR_LOC(c, expr);
	LLVMValueRef offset = LLVMBuildPhi(c->builder, llvm_get_type(c, start.type), "");
	BEValue offset_val;
	llvm_value_set(&offset_val, offset, start.type);

	// Check if we're not at the end.
	BEValue value;
	BinaryOp op = is_exclusive ? BINARYOP_LT : BINARYOP_LE;
	llvm_emit_int_comp_raw(c, &value, start.type, end.type, offset, end_llvm_val, op);

	// If jump to the assign block if we're not at the end index.
	EMIT_EXPR_LOC(c, expr);
	llvm_emit_cond_br(c, &value, assign_block, exit_block);

	// Emit the assign.
	llvm_emit_block(c, assign_block);
	// Reuse this calculation
	BEValue addr;
	llvm_emit_subscript_addr_with_base(c, &addr, &parent, &offset_val, expr->loc);

	// And store the value.
	llvm_store(c, &addr, be_value);

	// Create the new offset
	LLVMValueRef next_offset = llvm_emit_add_int(c, start.type, offset, llvm_const_int(c, start.type, 1), expr->loc);
	LLVMBasicBlockRef assign_block_end = llvm_get_current_block_if_in_use(c);

	// And jump back
	llvm_emit_br(c, cond_block);

	// Finally set up our phi
	if (assign_block_end)
	{
		llvm_set_phi(offset, start_llvm_val, start_block, next_offset, assign_block_end);
	}

	// And emit the exit block.
	llvm_emit_block(c, exit_block);

}

static void llvm_emit_logical_and_or(GenContext *c, BEValue *be_value, Expr *expr, BinaryOp op)
{
	// Generate left-hand condition and conditional branch
	llvm_emit_expr(c, be_value, exprptr(expr->binary_expr.left));
	llvm_value_rvalue(c, be_value);

	if (llvm_is_global_eval(c))
	{
		BEValue rhs;
		llvm_emit_expr(c, &rhs, exprptr(expr->binary_expr.right));
		llvm_value_rvalue(c, &rhs);
		LLVMValueRef left_value = llvm_value_raw(*be_value);
		LLVMValueRef right_value = llvm_value_raw(rhs);
		llvm_value_set(be_value, op == BINARYOP_AND
			? LLVMBuildAnd(c->builder, left_value, right_value, "")
			: LLVMBuildOr(c->builder, left_value, right_value, ""), type_bool);
		return;
	}

	LLVMBasicBlockRef lhs_end_block = llvm_get_current_block_if_in_use(c);

	LLVMValueRef result_on_skip = LLVMConstInt(c->bool_type, op == BINARYOP_AND ? 0 : 1, 0);

	// We might end this with a jump, eg (foo()~ || bar()) where foo() is a macro and guaranteed not to exit.
	if (!lhs_end_block)
	{
		// Just set any value.
		llvm_value_set(be_value, result_on_skip, type_bool);
		return;
	}

	// Set up basic blocks, following Cone
	LLVMBasicBlockRef phi_block = llvm_basic_block_new(c, op == BINARYOP_AND ? "and.phi" : "or.phi");
	LLVMBasicBlockRef rhs_block = llvm_basic_block_new(c, op == BINARYOP_AND ? "and.rhs" : "or.rhs");

	if (op == BINARYOP_AND)
	{
		llvm_emit_cond_br(c, be_value, rhs_block, phi_block);
	}
	else
	{
		llvm_emit_cond_br(c, be_value, phi_block, rhs_block);
	}

	llvm_emit_block(c, rhs_block);
	BEValue rhs_value;
	llvm_emit_expr(c, &rhs_value, exprptr(expr->binary_expr.right));
	llvm_value_rvalue(c, &rhs_value);

	LLVMBasicBlockRef rhs_end_block = llvm_get_current_block_if_in_use(c);

	if (rhs_end_block)
	{
		if (!llvm_emit_br(c, phi_block)) rhs_end_block = NULL;
	}

	// Generate phi
	llvm_emit_block(c, phi_block);

	// One possibility here is that a return happens inside of the expression.
	if (!rhs_end_block)
	{
		llvm_value_set(be_value, result_on_skip, type_bool);
		return;
	}
	llvm_new_phi(c, be_value, "val", type_bool, result_on_skip, lhs_end_block, llvm_value_raw(rhs_value), rhs_end_block);
}

void llvm_emit_int_comp_zero(GenContext *c, BEValue *result, BEValue *lhs, BinaryOp binary_op)
{
	BEValue zero;
	llvm_value_set_int(c, &zero, lhs->type, 0);
	llvm_emit_int_comp(c, result, lhs, &zero, binary_op);
	RETURN_ON_EMPTY_BLOCK_VOID();
}

void llvm_emit_int_comp(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs, BinaryOp binary_op)
{
	llvm_value_rvalue(c, lhs);
	llvm_value_rvalue(c, rhs);
	RETURN_ON_EMPTY_BLOCK(result);
	llvm_emit_int_comp_raw(c, result, lhs->type, rhs->type, llvm_value_raw(*lhs), llvm_value_raw(*rhs), binary_op);
}
void llvm_emit_int_comp_raw(GenContext *c, BEValue *result, Type *lhs_type, Type *rhs_type, LLVMValueRef lhs_value, LLVMValueRef rhs_value, BinaryOp binary_op)
{
	bool lhs_signed, rhs_signed;
	Type *vector_type = type_vector_type(lhs_type);
	if (vector_type)
	{
		lhs_signed = type_is_signed_any(vector_type);
		rhs_signed = type_is_signed_any(type_vector_type(rhs_type));
	}
	else
	{
		ASSERT(type_is_integer_or_bool_kind(lhs_type));
		lhs_signed = type_is_signed(lhs_type);
		rhs_signed = type_is_signed(rhs_type);
	}
	(void)rhs_signed;
	ASSERT(lhs_signed == rhs_signed);

	if (!lhs_signed)
	{
		ASSERT(lhs_signed == rhs_signed);
		// Right and left side are both unsigned.
		LLVMValueRef value;
		switch (binary_op)
		{
			case BINARYOP_EQ: value = LLVMBuildICmp(c->builder, LLVMIntEQ,  lhs_value, rhs_value, "eq"); break;
			case BINARYOP_NE: value = LLVMBuildICmp(c->builder, LLVMIntNE,  lhs_value, rhs_value, "ne"); break;
			case BINARYOP_GE: value = LLVMBuildICmp(c->builder, LLVMIntUGE, lhs_value, rhs_value, "ge"); break;
			case BINARYOP_GT: value = LLVMBuildICmp(c->builder, LLVMIntUGT, lhs_value, rhs_value, "gt"); break;
			case BINARYOP_LE: value = LLVMBuildICmp(c->builder, LLVMIntULE, lhs_value, rhs_value, "le"); break;
			case BINARYOP_LT: value = LLVMBuildICmp(c->builder, LLVMIntULT, lhs_value, rhs_value, "lt"); break;
			default: UNREACHABLE_VOID
		}
		if (vector_type)
		{
			llvm_convert_vector_comparison(c, result, value, binary_op == BINARYOP_EQ);
			return;
		}
		llvm_value_set(result, value, type_bool);
		return;
	}


	// Left side is signed.
	LLVMValueRef comp_value;

	switch (binary_op)
	{
		case BINARYOP_EQ: comp_value = LLVMBuildICmp(c->builder, LLVMIntEQ,  lhs_value, rhs_value, "eq"); break;
		case BINARYOP_NE: comp_value = LLVMBuildICmp(c->builder, LLVMIntNE,  lhs_value, rhs_value, "ne"); break;
		case BINARYOP_GE: comp_value = LLVMBuildICmp(c->builder, LLVMIntSGE, lhs_value, rhs_value, "ge"); break;
		case BINARYOP_GT: comp_value = LLVMBuildICmp(c->builder, LLVMIntSGT, lhs_value, rhs_value, "gt"); break;
		case BINARYOP_LE: comp_value = LLVMBuildICmp(c->builder, LLVMIntSLE, lhs_value, rhs_value, "le"); break;
		case BINARYOP_LT: comp_value = LLVMBuildICmp(c->builder, LLVMIntSLT, lhs_value, rhs_value, "lt"); break;
		default: UNREACHABLE_VOID
	}

	if (vector_type)
	{
		llvm_convert_vector_comparison(c, result, comp_value, binary_op == BINARYOP_EQ);
		return;
	}
	llvm_value_set(result, comp_value, type_bool);
}

static void llvm_emit_ptr_comparison(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs, BinaryOp binary_op)
{
	llvm_value_rvalue(c, lhs);
	llvm_value_rvalue(c, rhs);
	RETURN_ON_EMPTY_BLOCK(result);
	LLVMValueRef lhs_value = llvm_value_raw(*lhs);
	LLVMValueRef rhs_value = llvm_value_raw(*rhs);
	LLVMValueRef val;
	switch (binary_op)
	{
		case BINARYOP_EQ: val = LLVMBuildICmp(c->builder, LLVMIntEQ,  lhs_value, rhs_value, "eq"); break;
		case BINARYOP_NE: val = LLVMBuildICmp(c->builder, LLVMIntNE,  lhs_value, rhs_value, "ne"); break;
		case BINARYOP_GE: val = LLVMBuildICmp(c->builder, LLVMIntUGE, lhs_value, rhs_value, "ge"); break;
		case BINARYOP_GT: val = LLVMBuildICmp(c->builder, LLVMIntUGT, lhs_value, rhs_value, "gt"); break;
		case BINARYOP_LE: val = LLVMBuildICmp(c->builder, LLVMIntULE, lhs_value, rhs_value, "le"); break;
		case BINARYOP_LT: val = LLVMBuildICmp(c->builder, LLVMIntULT, lhs_value, rhs_value, "lt"); break;
		default: UNREACHABLE_VOID
	}
	llvm_value_set(result, val, type_bool);
}

static void llvm_emit_any_comparison(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs, BinaryOp binary_op)
{
	BEValue pointer_lhs;
	BEValue pointer_rhs;
	llvm_emit_any_pointer(c, lhs, &pointer_lhs);
	llvm_emit_type_from_any(c, lhs);
	llvm_value_rvalue(c, &pointer_lhs);
	llvm_value_rvalue(c, lhs);
	llvm_emit_any_pointer(c, rhs, &pointer_rhs);
	llvm_emit_type_from_any(c, rhs);
	llvm_value_rvalue(c, &pointer_rhs);
	llvm_value_rvalue(c, rhs);

	LLVMValueRef val;
	LLVMValueRef val2;
	LLVMValueRef res;
	LLVMValueRef pointer_lhs_val = llvm_value_raw(pointer_lhs);
	LLVMValueRef pointer_rhs_val = llvm_value_raw(pointer_rhs);
	LLVMValueRef lhs_val = llvm_value_raw(*lhs);
	LLVMValueRef rhs_val =	llvm_value_raw(*rhs);
	switch (binary_op)
	{
		case BINARYOP_EQ:
			val = LLVMBuildICmp(c->builder, LLVMIntEQ, pointer_lhs_val, pointer_rhs_val, "ptr_eq");
			val2 = LLVMBuildICmp(c->builder, LLVMIntEQ, lhs_val, rhs_val, "type_eq");
			res = LLVMBuildAnd(c->builder, val, val2, "any_eq");
			break;
		case BINARYOP_NE:
			val = LLVMBuildICmp(c->builder, LLVMIntNE, pointer_lhs_val, pointer_rhs_val, "ptr_ne");
			val2 = LLVMBuildICmp(c->builder, LLVMIntNE, lhs_val, rhs_val, "type_ne");
			res = LLVMBuildOr(c->builder, val, val2, "any_ne");
			break;
		default:
			UNREACHABLE_VOID
	}
	llvm_value_set(result, res, type_bool);
}


static inline LLVMValueRef llvm_emit_mult_int(GenContext *c, Type *type, LLVMValueRef left, LLVMValueRef right, SourceLocId loc)
{
	if (compiler.build.feature.trap_on_wrap && !llvm_is_global_eval(c) && !type_kind_is_real_vector(type->type_kind))
	{
		LLVMTypeRef type_to_use = llvm_get_type(c, type);
		LLVMValueRef args[2] = { left, right };
		LLVMTypeRef types[2] = { type_to_use, type_to_use };
		unsigned operation = type_is_integer_unsigned(type) ? intrinsic_id.umul_overflow
				: intrinsic_id.smul_overflow;
		LLVMValueRef call_res = llvm_emit_call_intrinsic(c,
														 operation,
														 types,
														 1,
														 args,
														 2);
		LLVMValueRef val = llvm_emit_extract_value(c, call_res, 0);
		LLVMValueRef ok = llvm_emit_extract_value(c, call_res, 1);
		llvm_emit_panic_on_true(c, ok, PANIC_FN_MUL_OVERFLOW, loc, NULL, NULL, NULL);
		return val;
	}
	return LLVMBuildMul(c->builder, left, right, "mul");
}

static void llvm_emit_slice_comp(GenContext *c, BEValue *be_value, BEValue *lhs, BEValue *rhs, BinaryOp binary_op)
{

	bool want_match = binary_op == BINARYOP_EQ;

	Type *array_base_type = type_lowering(lhs->type->array.base);
	Type *array_base_pointer = type_get_ptr(array_base_type);
	ByteSize array_base_size = type_size(array_base_type);

	LLVMBasicBlockRef exit = llvm_basic_block_new(c, "slice_cmp_exit");
	LLVMBasicBlockRef value_cmp = llvm_basic_block_new(c, "slice_cmp_values");
	LLVMBasicBlockRef loop_begin = llvm_basic_block_new(c, "slice_loop_start");
	LLVMBasicBlockRef comparison = llvm_basic_block_new(c, "slice_loop_comparison");

	llvm_value_rvalue(c, lhs);
	llvm_value_rvalue(c, rhs);
	BEValue lhs_len;
	BEValue rhs_len;
	llvm_emit_slice_len(c, lhs, &lhs_len);
	llvm_emit_slice_len(c, rhs, &rhs_len);
	BEValue lhs_value;
	BEValue rhs_value;
	llvm_emit_slice_pointer(c, lhs, &lhs_value);
	llvm_emit_slice_pointer(c, rhs, &rhs_value);
	lhs_value.type = array_base_pointer;
	rhs_value.type = array_base_pointer;
	BEValue len_match;
	llvm_emit_comp(c, &len_match, &lhs_len, &rhs_len, BINARYOP_EQ);

	Type *flat_base = type_flatten(array_base_type);
	switch (flat_base->type_kind)
	{
		case ALL_INTS:
		case TYPE_POINTER:
		case TYPE_ENUM:
		case TYPE_CONSTSET:
		case TYPE_FUNC_PTR:
		case TYPE_INTERFACE:
		case TYPE_ANY:
		case TYPE_ANYFAULT:
		case TYPE_TYPEID:
		{
			LLVMBasicBlockRef memcmp_block = llvm_basic_block_new(c, "slice_memcmp");
			LLVMBasicBlockRef no_match_block = c->current_block;
			llvm_emit_cond_br(c, &len_match, memcmp_block, exit);
			llvm_emit_block(c, memcmp_block);
			LLVMValueRef bytes = array_base_size == 1 ? llvm_value_raw(lhs_len) : LLVMBuildMul(c->builder, llvm_value_raw(lhs_len), llvm_const_size(c, array_base_size), "bytes");
			BEValue cmp_res;
			llvm_emit_memcmp(c, &cmp_res, llvm_value_raw(lhs_value), llvm_value_raw(rhs_value), bytes);
			llvm_emit_int_comp_zero(c, &cmp_res, &cmp_res, binary_op);
			LLVMBasicBlockRef match_block = c->current_block;
			llvm_emit_br(c, exit);
			llvm_emit_block(c, exit);
			LLVMValueRef failure = LLVMConstInt(c->bool_type, want_match ? 0 : 1, false);
			llvm_new_phi(c, be_value, "slice_cmp_phi", type_bool, llvm_value_raw(cmp_res), match_block, failure, no_match_block);
			return;
		}
		default:
			break;
	}

	LLVMBasicBlockRef no_match_block = c->current_block;
	llvm_emit_cond_br(c, &len_match, value_cmp, exit);

	llvm_emit_block(c, value_cmp);
	BEValue index_var;
	llvm_value_set_alloca(c, &index_var, type_sz, type_alloca_alignment(type_sz), "cmp.idx");
	LLVMValueRef one = llvm_const_size(c, 1);
	llvm_store_raw(c, &index_var, llvm_get_zero(c, type_sz));
	llvm_emit_br(c, loop_begin);

	llvm_emit_block(c, loop_begin);
	BEValue current_index = index_var;
	llvm_value_rvalue(c, &current_index);
	BEValue cmp;
	llvm_emit_comp(c, &cmp, &current_index, &lhs_len, BINARYOP_LT);
	LLVMBasicBlockRef all_match_block = c->current_block;
	llvm_emit_cond_br(c, &cmp, comparison, exit);

	llvm_emit_block(c, comparison);
	BEValue lhs_to_compare;
	BEValue rhs_to_compare;
	llvm_value_set_address_abi_aligned(c,
	                                   &lhs_to_compare,
	                                   llvm_emit_pointer_inbounds_gep_raw(c,
	                                                                      llvm_value_raw(lhs_value),
	                                                                      llvm_value_raw(current_index), array_base_size), array_base_type);
	llvm_value_set_address_abi_aligned(c,
	                                   &rhs_to_compare,
	                                   llvm_emit_pointer_inbounds_gep_raw(c,
	                                                                      llvm_value_raw(rhs_value),
	                                                                      llvm_value_raw(current_index), array_base_size), array_base_type);
	llvm_emit_comp(c, &cmp, &lhs_to_compare, &rhs_to_compare, BINARYOP_EQ);

	LLVMBasicBlockRef match_fail_block = c->current_block;
	llvm_store_raw(c, &index_var, LLVMBuildAdd(c->builder, llvm_value_raw(current_index), one, ""));
	llvm_emit_cond_br(c, &cmp, loop_begin, exit);
	llvm_emit_block(c, exit);

	LLVMValueRef phi = LLVMBuildPhi(c->builder, c->bool_type, "slice_cmp_phi");

	LLVMValueRef success = LLVMConstInt(c->bool_type, want_match ? 1 : 0, false);
	LLVMValueRef failure = LLVMConstInt(c->bool_type, want_match ? 0 : 1, false);
	LLVMValueRef logic_values[3] = { success, failure, failure };
	LLVMBasicBlockRef blocks[3] = { all_match_block, no_match_block, match_fail_block };
	for (int i = 0; i < 3; i++)
	{
		ASSERT(!llvm_basic_block_is_unused(blocks[i]));
	}
	LLVMAddIncoming(phi, logic_values, blocks, 3);

	llvm_value_set(be_value, phi, type_bool);

}

INLINE bool should_inline_array_comp(ArrayIndex len, Type *base_type_lowered)
{
	RETRY:
	switch (base_type_lowered->type_kind)
	{
		case TYPE_ARRAY:
			len *= base_type_lowered->array.len;
			base_type_lowered = type_lowering(base_type_lowered->array.base);
			goto RETRY;
		case TYPE_SLICE:
			return len <= 4;
		default:
			return len <= 16;
	}
}

static inline void llvm_emit_memcmp(GenContext *c, BEValue *be_value, LLVMValueRef ptr, LLVMValueRef other_ptr, LLVMValueRef size)
{
	if (!c->memcmp_function)
	{
		c->memcmp_function = LLVMGetNamedFunction(c->module, kw_memcmp);
		if (!c->memcmp_function)
		{
			c->memcmp_function = LLVMAddFunction(c->module, kw_memcmp, c->memcmp_function_type);
		}
	}
	LLVMValueRef args[3] = { ptr, other_ptr, size };
	LLVMValueRef function = LLVMBuildCall2(c->builder, c->memcmp_function_type, c->memcmp_function, args, 3, "cmp");
	llvm_value_set(be_value, function, type_cint);
}

static inline void llvm_emit_fp_vector_compare(GenContext *c, BEValue *be_value, BEValue *lhs, BEValue *rhs, BinaryOp binary_op, Type *base_type, ArrayIndex len)
{
	ASSERT(len <= UINT_MAX);
	LLVMTypeRef fp_vec = LLVMVectorType(llvm_get_type(c, base_type), len);
	LLVMTypeRef bool_vec = LLVMVectorType(c->bool_type, len);
	llvm_value_addr(c, lhs);
	llvm_value_addr(c, rhs);
	LLVMValueRef left = llvm_load(c, fp_vec, llvm_value_raw(*lhs), lhs->alignment, "lhs");
	LLVMValueRef right = llvm_load(c, fp_vec, llvm_value_raw(*rhs), rhs->alignment, "rhs");
	LLVMValueRef cmp = LLVMBuildFCmp(c->builder, binary_op == BINARYOP_EQ ? LLVMRealOEQ : LLVMRealUNE, left, right, "cmp");
	if (binary_op == BINARYOP_EQ)
	{
		cmp = llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_and, &bool_vec, 1, &cmp, 1);
	}
	else
	{
		cmp = llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_or, &bool_vec, 1, &cmp, 1);
	}
	llvm_value_set(be_value, cmp, type_bool);
}

static inline void llvm_emit_bool_vector_compare(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs, BinaryOp binary_op, ArrayIndex len)
{
	ASSERT(len <= UINT_MAX);
	LLVMTypeRef bool_vec = LLVMVectorType(c->bool_type, (unsigned)len);
	LLVMTypeRef load_vec = LLVMVectorType(c->byte_type, (unsigned)len);
	llvm_value_addr(c, lhs);
	llvm_value_addr(c, rhs);
	LLVMValueRef left = llvm_load(c, load_vec, llvm_value_raw(*lhs), lhs->alignment, "lhs");
	LLVMValueRef right = llvm_load(c, load_vec, llvm_value_raw(*rhs), rhs->alignment, "rhs");
	left = LLVMBuildTrunc(c->builder, left, bool_vec, "");
	right = LLVMBuildTrunc(c->builder, right, bool_vec, "");
	LLVMValueRef cmp = LLVMBuildICmp(c->builder, binary_op == BINARYOP_EQ ? LLVMIntEQ : LLVMIntNE, left, right, "cmp");
	if (binary_op == BINARYOP_EQ)
	{
		cmp = llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_and, &bool_vec, 1, &cmp, 1);
	}
	else
	{
		cmp = llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_or, &bool_vec, 1, &cmp, 1);
	}
	llvm_value_set(result, cmp, type_bool);
}

static void llvm_emit_array_comp(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs, BinaryOp binary_op)
{
	Type *array_base = type_flatten(lhs->type->array.base);
	switch (array_base->type_kind)
	{

		case ALL_INTS:
		case TYPE_POINTER:
		case TYPE_ENUM:
		case TYPE_CONSTSET:
		case TYPE_FUNC_PTR:
		case TYPE_INTERFACE:
		case TYPE_ANY:
		case TYPE_ANYFAULT:
		case TYPE_TYPEID:
MEMCMP:
			llvm_value_addr(c, lhs);
			llvm_value_addr(c, rhs);
			RETURN_ON_EMPTY_BLOCK(result);
			llvm_emit_memcmp(c, result, llvm_value_raw(*lhs), llvm_value_raw(*rhs), llvm_const_size(c, type_size(lhs->type)));
			llvm_emit_int_comp_zero(c, result, result, binary_op);
			return;
		case VECTORS:
			if (is_power_of_two(array_base->array.len) && !type_flat_is_floatlike(array_base->array.base)) goto MEMCMP;
			break;
		case TYPE_UNION:
		case TYPE_STRUCT:
		case TYPE_BITSTRUCT:
		case TYPE_VOID:
		case TYPE_TYPEDEF:
		case TYPE_FUNC_RAW:
		case TYPE_ALIAS:
		case TYPE_OPTIONAL:
		case CT_TYPES:
		case TYPE_UNTYPEDLIST:
			UNREACHABLE_VOID
		case TYPE_BOOL:
		case ALL_FLOATS:
		case TYPE_SLICE:
		case TYPE_ARRAY:
		case TYPE_FLEXIBLE_ARRAY:
			break;
	}

	bool want_match = binary_op == BINARYOP_EQ;
	ArrayIndex len = lhs->type->array.len;
	Type *array_base_type = type_lowering(array_base);
	if (should_inline_array_comp(len, array_base_type))
	{
		if (array_base_type == type_bool)
		{
			llvm_emit_bool_vector_compare(c, result, lhs, rhs, binary_op, len);
			return;
		}
		if (type_is_float(array_base_type))
		{
			llvm_emit_fp_vector_compare(c, result, lhs, rhs, binary_op, array_base_type, len);
			return;
		}
		LLVMBasicBlockRef blocks[17];
		LLVMValueRef value_block[17];
		LLVMBasicBlockRef ok_block = llvm_basic_block_new(c, "match");
		LLVMBasicBlockRef exit_block = llvm_basic_block_new(c, "exit");
		llvm_value_addr(c, lhs);
		llvm_value_addr(c, rhs);
		LLVMValueRef success = LLVMConstInt(c->bool_type, want_match ? 1 : 0, false);
		LLVMValueRef failure = LLVMConstInt(c->bool_type, want_match ? 0 : 1, false);

		for (int i = 0; i < len; i++)
		{
			value_block[i] = failure;
			BEValue lhs_v = llvm_emit_array_gep(c, lhs, i);
			BEValue rhs_v = llvm_emit_array_gep(c, rhs, i);
			BEValue comp;
			llvm_emit_comp(c, &comp, &lhs_v, &rhs_v, BINARYOP_EQ);
			blocks[i] = c->current_block;
			LLVMBasicBlockRef block = ok_block;
			block = i < len - 1 ? llvm_basic_block_new(c, "next_check") : block;
			llvm_emit_cond_br(c, &comp, block, exit_block);
			llvm_emit_block(c, block);
		}
		llvm_emit_br(c, exit_block);
		llvm_emit_block(c, exit_block);
		value_block[len] = success;
		blocks[len] = ok_block;
		LLVMValueRef phi = LLVMBuildPhi(c->builder, c->bool_type, "array_cmp_phi");
		LLVMAddIncoming(phi, value_block, blocks, len + 1);
		llvm_value_set(result, phi, type_bool);
		return;
	}

	LLVMBasicBlockRef exit = llvm_basic_block_new(c, "array_cmp_exit");
	LLVMBasicBlockRef loop_begin = llvm_basic_block_new(c, "array_loop_start");
	LLVMBasicBlockRef comparison = llvm_basic_block_new(c, "array_loop_comparison");

	LLVMValueRef len_val = llvm_const_size(c, len);
	LLVMValueRef one = llvm_const_size(c, 1);
	BEValue index_var = llvm_emit_alloca_b(c, type_sz, "cmp.idx");
	llvm_store_raw(c, &index_var, llvm_get_zero(c, type_sz));

	llvm_emit_br(c, loop_begin);
	llvm_emit_block(c, loop_begin);

	BEValue index_copy = index_var;
	llvm_value_rvalue(c, &index_copy);
	BEValue lhs_v = llvm_emit_array_gep_index(c, lhs, &index_copy);
	BEValue rhs_v = llvm_emit_array_gep_index(c, rhs, &index_copy);
	BEValue comp;
	llvm_emit_comp(c, &comp, &lhs_v, &rhs_v, BINARYOP_EQ);
	LLVMBasicBlockRef loop_begin_phi = c->current_block;
	llvm_emit_cond_br(c, &comp, comparison, exit);
	llvm_emit_block(c, comparison);

	LLVMValueRef new_index = LLVMBuildAdd(c->builder, llvm_value_raw(index_copy), one, "inc");
	llvm_store_raw(c, &index_var, new_index);
	llvm_emit_int_comp_raw(c, &comp, type_sz, type_sz, new_index, len_val, BINARYOP_LT);
	LLVMBasicBlockRef comparison_phi = c->current_block;
	llvm_emit_cond_br(c, &comp, loop_begin, exit);
	llvm_emit_block(c, exit);
	LLVMValueRef success = LLVMConstInt(c->bool_type, want_match ? 1 : 0, false);
	LLVMValueRef failure = LLVMConstInt(c->bool_type, want_match ? 0 : 1, false);
	llvm_new_phi(c, result, "array_cmp_phi", type_bool, success, comparison_phi, failure, loop_begin_phi);
}

static void llvm_emit_float_comp(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs, BinaryOp binary_op, Type *vector_type)
{
	llvm_value_rvalue(c, lhs);
	llvm_value_rvalue(c, rhs);
	RETURN_ON_EMPTY_BLOCK(result);
	LLVMValueRef lhs_value = llvm_value_raw(*lhs);
	LLVMValueRef rhs_value = llvm_value_raw(*rhs);
	LLVMValueRef val;
	switch (binary_op)
	{
		case BINARYOP_EQ: val = LLVMBuildFCmp(c->builder, LLVMRealOEQ, lhs_value, rhs_value, "eq"); break;
		case BINARYOP_NE: val = LLVMBuildFCmp(c->builder, LLVMRealUNE, lhs_value, rhs_value, "ne"); break;
		case BINARYOP_GE: val = LLVMBuildFCmp(c->builder, LLVMRealOGE, lhs_value, rhs_value, "ge"); break;
		case BINARYOP_GT: val = LLVMBuildFCmp(c->builder, LLVMRealOGT, lhs_value, rhs_value, "gt"); break;
		case BINARYOP_LE: val = LLVMBuildFCmp(c->builder, LLVMRealOLE, lhs_value, rhs_value, "le"); break;
		case BINARYOP_LT: val = LLVMBuildFCmp(c->builder, LLVMRealOLT, lhs_value, rhs_value, "lt"); break;
		default: UNREACHABLE_VOID
	}
	if (vector_type)
	{
		llvm_convert_vector_comparison(c, result, val, BINARYOP_EQ == binary_op);
		return;
	}
	llvm_value_set(result, val, type_bool);
}

void llvm_emit_lhs_is_subtype(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs)
{
	Type *canonical_typeid = type_lowering(type_typeid);
	llvm_value_rvalue(c, lhs);
	llvm_value_rvalue(c, rhs);
	LLVMValueRef switch_val = llvm_value_raw(*lhs);
	LLVMBasicBlockRef start_block = c->current_block;
	LLVMBasicBlockRef retry_block = llvm_basic_block_new(c, "check_subtype");
	LLVMBasicBlockRef result_block = llvm_basic_block_new(c, "result_block");
	LLVMBasicBlockRef parent_type_block = llvm_basic_block_new(c, "parent_type_block");
	llvm_emit_br(c, retry_block);
	llvm_emit_block(c, retry_block);
	LLVMValueRef phi = LLVMBuildPhi(c->builder, c->typeid_type, "");
	BEValue cond;
	llvm_emit_int_comp_raw(c, &cond, canonical_typeid, canonical_typeid, switch_val, phi, BINARYOP_EQ);
	llvm_emit_cond_br(c, &cond, result_block, parent_type_block); // NOLINT(readability-suspicious-call-argument)
	llvm_emit_block(c, parent_type_block);
	LLVMValueRef introspect_ptr = LLVMBuildIntToPtr(c->builder, phi, c->ptr_type, "");
	AlignSize alignment;
	LLVMValueRef parent = llvm_emit_struct_gep_raw(c, introspect_ptr, c->introspect_type, INTROSPECT_INDEX_PARENTOF,
	                                               type_abi_alignment(type_voidptr), &alignment);
	LLVMValueRef parent_value = llvm_load(c, c->typeid_type, parent, alignment, "typeid.parent");
	LLVMValueRef is_zero = LLVMBuildICmp(c->builder, LLVMIntEQ, parent_value, LLVMConstNull(c->typeid_type), "");
	llvm_emit_cond_br_raw(c, is_zero, result_block, retry_block);
	llvm_set_phi(phi, llvm_value_raw(*rhs), start_block, parent_value, parent_type_block);
	llvm_emit_block(c, result_block);
	llvm_new_phi(c, result, "", type_bool, LLVMConstNull(c->bool_type), parent_type_block, LLVMConstAllOnes(c->bool_type), retry_block);
}

void llvm_emit_comp(GenContext *c, BEValue *result, BEValue *lhs, BEValue *rhs, BinaryOp binary_op)
{
	ASSERT(type_lowering(lhs->type) == lhs->type);
	ASSERT(binary_op >= BINARYOP_GT && binary_op <= BINARYOP_EQ);
	switch (lhs->type->type_kind)
	{
		case TYPE_VOID:
		case TYPE_UNTYPEDLIST:
			UNREACHABLE_VOID;
		case TYPE_BOOL:
		case ALL_INTS:
			llvm_value_rvalue(c, lhs);
			llvm_value_rvalue(c, rhs);
			RETURN_ON_EMPTY_BLOCK(result);
			llvm_emit_int_comp_raw(c, result, lhs->type, rhs->type, llvm_value_raw(*lhs), llvm_value_raw(*rhs), binary_op);
			return;
		case ALL_FLOATS:
			llvm_emit_float_comp(c, result, lhs, rhs, binary_op, NULL);
			return;
		case TYPE_POINTER:
		case TYPE_FUNC_PTR:
			llvm_emit_ptr_comparison(c, result, lhs, rhs, binary_op);
			return;
		case TYPE_ARRAY:
			llvm_emit_array_comp(c, result, lhs, rhs, binary_op);
			return;
		case TYPE_ANY:
			llvm_emit_any_comparison(c, result, lhs, rhs, binary_op);
			return;
		case LOWERED_TYPES:
		case TYPE_FLEXIBLE_ARRAY:
		case TYPE_STRUCT:
		case TYPE_UNION:
		case TYPE_FUNC_RAW:
			UNREACHABLE_VOID
		case TYPE_SLICE:
			llvm_emit_slice_comp(c, result, lhs, rhs, binary_op);
			return;
		case VECTORS:
			if (type_is_float(type_vector_type(lhs->type)))
			{
				llvm_emit_float_comp(c, result, lhs, rhs, binary_op, lhs->type);
			}
			else
			{
				llvm_value_rvalue(c, lhs);
				llvm_value_rvalue(c, rhs);
				llvm_emit_int_comp_raw(c, result, lhs->type, rhs->type, llvm_value_raw(*lhs), llvm_value_raw(*rhs), binary_op);
			}
			return;
	}
	UNREACHABLE_VOID
}

static void llvm_emit_else(GenContext *c, BEValue *be_value, Expr *expr)
{
	LLVMBasicBlockRef else_block = llvm_basic_block_new(c, "else_block");
	LLVMBasicBlockRef phi_block = llvm_basic_block_new(c, "phi_block");

	// Store catch/opt var
	PUSH_CATCH_VAR_BLOCK(NULL, else_block);

	// Fold the real value, this will cause an implicit jump to the else block on failure.
	BEValue real_value;
	llvm_emit_exprid(c, &real_value, expr->binary_expr.left);
	bool was_address = llvm_value_is_addr(&real_value);
	llvm_value_fold_optional(c, &real_value);
	if (was_address && !llvm_temp_as_address(real_value.type))
	{
		was_address = false;
		llvm_value_rvalue(c, &real_value);
	}

	llvm_value_fold_pair(c, &real_value);

	// Restore.
	POP_CATCH();

	// Emit success and jump to phi.
	LLVMBasicBlockRef success_end_block = llvm_get_current_block_if_in_use(c);

	// Only jump to phi if we didn't have an immediate jump. That would
	// for example happen on "{| defer foo(); return Foo.ERR~; |} ?? 123"
	if (success_end_block)
	{
		if (!llvm_emit_br(c, phi_block)) success_end_block = NULL;
	}

	// Emit else
	llvm_emit_block(c, else_block);

	// Emit the value here
	BEValue else_value;
	llvm_emit_exprid(c, &else_value, expr->binary_expr.right);
	llvm_value_fold_optional(c, &else_value);

	// If else is a non-void, then fold as needed
	if (else_value.type != type_void)
	{
		if (was_address)
		{
			llvm_value_addr(c, &else_value);
		}
		else
		{
			llvm_value_rvalue(c, &else_value);
			llvm_value_fold_pair(c, &else_value);
		}
	}

	// If there wasn't a success, then we end here, even if the else was a jump.
	if (!success_end_block)
	{
		*be_value = else_value;
		return;
	}

	LLVMBasicBlockRef else_block_exit = llvm_get_current_block_if_in_use(c);

	// While the value may not be an optional, we may get a jump
	// from this construction: foo() ?? (bar()~)
	// In this case the else block is empty.
	if (!else_block_exit || !llvm_emit_br(c, phi_block))
	{
		llvm_emit_block(c, phi_block);
		*be_value = real_value;
		return;
	}

	llvm_emit_block(c, phi_block);

	assert(success_end_block && else_block_exit);

	// We might have a void here
	if (!llvm_value_raw(real_value) || LLVMIsUndef(llvm_value_raw(real_value)))
	{
		assert(type_flatten(expr->type) == type_void);
		assert(!llvm_value_raw(else_value) || LLVMIsUndef(llvm_value_raw(else_value)));
		llvm_value_set(be_value, NULL, type_void);
		return;
	}
	// Emit an address if the phi is was by address
	if (was_address)
	{
		llvm_new_phi(c, be_value, "val", type_get_ptr(else_value.type), llvm_value_raw(real_value), success_end_block, llvm_value_raw(else_value), else_block_exit);
		be_value->kind = BE_ADDRESS;
		be_value->type = else_value.type;
		return;
	}

	llvm_new_phi(c, be_value, "val", expr->type, llvm_value_raw(real_value), success_end_block, llvm_value_raw(else_value), else_block_exit);
}

typedef enum
{
	FMUL_NONE,
	FMUL_LHS_MULT,
	FMUL_LHS_NEG_MULT,
	FMUL_RHS_MULT,
	FMUL_RHS_NEG_MULT
} FmulTransformation;

INLINE FmulTransformation llvm_get_fmul_transformation(Expr *lhs, Expr *rhs)
{
	if (compiler.build.feature.fp_math <= FP_STRICT) return FMUL_NONE;
	// x * y + z
	if (expr_is_mult(lhs)) return FMUL_LHS_MULT;
	// -(x * y) + z
	if (expr_is_neg(lhs) && expr_is_mult(lhs->unary_expr.expr)) return FMUL_LHS_NEG_MULT;
	// x + y * z
	if (expr_is_mult(rhs)) return FMUL_RHS_MULT;
	// x + -(y * z)
	if (expr_is_neg(rhs) && expr_is_mult(rhs->unary_expr.expr)) return FMUL_RHS_NEG_MULT;
	return FMUL_NONE;
}
INLINE bool llvm_emit_fmuladd_maybe(GenContext *c, BEValue *be_value, Expr *expr, BinaryOp op)
{
	Expr *lhs = exprptr(expr->binary_expr.left);
	Expr *rhs = exprptr(expr->binary_expr.right);
	FmulTransformation transformation = llvm_get_fmul_transformation(lhs, rhs);
	bool negate_rhs = op == BINARYOP_SUB;
	bool negate_result = false;
	if (negate_rhs && transformation == FMUL_RHS_NEG_MULT)
	{
		negate_rhs = false;
		rhs = rhs->unary_expr.expr;
		transformation = FMUL_RHS_MULT;
	}
	LLVMValueRef args[3];
	switch (transformation)
	{
		case FMUL_NONE:
			return false;
		case FMUL_LHS_MULT:
			args[0] = llvm_emit_exprid_to_rvalue(c, lhs->binary_expr.left);
			args[1] = llvm_emit_exprid_to_rvalue(c, lhs->binary_expr.right);
			args[2] = llvm_emit_expr_to_rvalue(c, rhs);
			if (negate_rhs) args[2] = LLVMBuildFNeg(c->builder, args[2], "");
			break;
		case FMUL_LHS_NEG_MULT:
			lhs = lhs->unary_expr.expr;
			args[0] = llvm_emit_exprid_to_rvalue(c, lhs->binary_expr.left);
			args[1] = llvm_emit_exprid_to_rvalue(c, lhs->binary_expr.right);
			if (expr_is_neg(rhs))
			{
				args[2] = llvm_emit_expr_to_rvalue(c, negate_rhs ? rhs : rhs->unary_expr.expr);
			}
			else
			{
				args[2] = llvm_emit_expr_to_rvalue(c, rhs);
				if (!negate_rhs) args[2] = LLVMBuildFNeg(c->builder, args[2], "");
			}
			negate_result = true;
			break;
		case FMUL_RHS_MULT:
			args[2] = llvm_emit_expr_to_rvalue(c, lhs);
			args[0] = llvm_emit_exprid_to_rvalue(c, rhs->binary_expr.left);
			args[1] = llvm_emit_exprid_to_rvalue(c, rhs->binary_expr.right);
			if (negate_rhs)
			{
				args[1] = LLVMBuildFNeg(c->builder, args[1], "");
				negate_result = false;
			}
			break;
		case FMUL_RHS_NEG_MULT:
			rhs = rhs->unary_expr.expr;
			ASSERT(!negate_rhs);
			args[0] = llvm_emit_exprid_to_rvalue(c, rhs->binary_expr.left);
			args[1] = llvm_emit_exprid_to_rvalue(c, rhs->binary_expr.right);

			if (expr_is_neg(lhs))
			{
				args[2] = llvm_emit_expr_to_rvalue(c, lhs->unary_expr.expr);
				negate_result = true;
			}
			else
			{
				// x + -(y * z) => x + y * -z
				args[1] = LLVMBuildFNeg(c->builder, args[1], "");
				args[2] = llvm_emit_expr_to_rvalue(c, lhs);
			}
			break;
		default:
			UNREACHABLE
	}
	LLVMTypeRef call_type[1] = { LLVMTypeOf(args[0]) };
	LLVMValueRef result = llvm_emit_call_intrinsic(c, intrinsic_id.fmuladd, call_type, 1, args, 3);
	if (negate_result)
	{
		result = LLVMBuildFNeg(c->builder, result, "");
	}
	llvm_value_set(be_value, result, expr->type);
	return true;
}


void llvm_emit_bitstruct_binary_op(GenContext *c, BEValue *be_value, BEValue *lhs, BEValue *rhs, BinaryOp binary_op)
{
	llvm_value_addr(c, lhs);
	llvm_value_addr(c, rhs);
	LLVMTypeRef big_int = LLVMIntTypeInContext(c->context, type_size(lhs->type) * 8);
	LLVMValueRef l = llvm_load(c, big_int, llvm_value_raw(*lhs), lhs->alignment, "");
	LLVMValueRef r = llvm_load(c, big_int, llvm_value_raw(*rhs), rhs->alignment, "");
	LLVMValueRef val;
	switch (binary_op)
	{
		case BINARYOP_BIT_AND:
			val = LLVMBuildAnd(c->builder, l, r, "and");
			break;
		case BINARYOP_BIT_OR:
			val = LLVMBuildOr(c->builder, l, r, "or");
			break;
		case BINARYOP_BIT_XOR:
			val = LLVMBuildXor(c->builder, l, r, "xor");
			break;
		default:
			UNREACHABLE_VOID
	}
	LLVMValueRef store = llvm_emit_alloca(c, big_int, lhs->alignment, "");
	llvm_store_to_ptr_raw_aligned(c, store, val, lhs->alignment);
	llvm_value_set_address(c, be_value, store, lhs->type, lhs->alignment);
}

INLINE void llvm_fold_for_compare(GenContext *c, BEValue *be_value)
{
	switch (be_value->type->type_kind)
	{
		case TYPE_ARRAY:
		case TYPE_STRUCT:
		case TYPE_UNION:
			break;
		default:
			llvm_value_rvalue(c, be_value);
			break;
	}
}
void llvm_emit_binary(GenContext *c, BEValue *be_value, Expr *expr, BEValue *lhs_loaded, BinaryOp binary_op)
{
	// foo ?? bar
	if (binary_op == BINARYOP_ELSE)
	{
		llvm_emit_else(c, be_value, expr);
		return;
	}

	// foo || bar and foo && bar
	if (binary_op == BINARYOP_AND || binary_op == BINARYOP_OR)
	{
		llvm_emit_logical_and_or(c, be_value, expr, binary_op);
		return;
	}

	// Load if needed, otherwise use the already loaded.
	BEValue lhs;
	if (lhs_loaded)
	{
		lhs = *lhs_loaded;
	}
	else
	{
		if (type_is_float(type_flatten(expr->type)) && (binary_op == BINARYOP_ADD || binary_op == BINARYOP_SUB))
		{
			if (llvm_emit_fmuladd_maybe(c, be_value, expr, binary_op)) return;
		}
		llvm_emit_expr(c, &lhs, exprptr(expr->binary_expr.left));
	}
	RETURN_ON_EMPTY_BLOCK(be_value);

	// We need the rvalue.
	llvm_fold_for_compare(c, &lhs);
	RETURN_ON_EMPTY_BLOCK(be_value);
	if (llvm_value_is_addr(&lhs) && !llvm_is_global_eval(c) && !expr_is_pure(exprptr(expr->binary_expr.right)))
	{
		BEValue temp = llvm_emit_alloca_b(c, lhs.type, "");
		llvm_emit_memcpy(c, llvm_value_raw(temp), temp.alignment, llvm_value_raw(lhs), lhs.alignment, type_size(lhs.type));
		lhs = temp;
	}

	// Evaluate rhs
	BEValue rhs;
	llvm_emit_expr(c, &rhs, exprptr(expr->binary_expr.right));
	RETURN_ON_EMPTY_BLOCK(be_value);

	llvm_fold_for_compare(c, &rhs);
	RETURN_ON_EMPTY_BLOCK(be_value);

	EMIT_EXPR_LOC(c, expr);
	// Comparison <=>
	if (binary_op >= BINARYOP_GT && binary_op <= BINARYOP_EQ)
	{
		llvm_emit_comp(c, be_value, &lhs, &rhs, binary_op);
		return;
	}

	if (binary_op >= BINARYOP_VEC_GT && binary_op <= BINARYOP_VEC_EQ)
	{
		llvm_emit_vec_comp(c, be_value, &lhs, &rhs, binary_op, expr->type);
		return;
	}
	LoweredType *lhs_type = lhs.type;
	LoweredType *rhs_type = rhs.type;
	Type *vector_type = type_kind_is_real_vector(lhs_type->type_kind) ? lhs_type->array.base : NULL;
	bool is_float = type_is_float(lhs_type) || (vector_type && type_is_float(vector_type));
	bool is_unsigned = type_is_unsigned(lhs_type) || (vector_type && type_is_unsigned(vector_type));
	LLVMValueRef val = NULL;
	LLVMValueRef lhs_value = llvm_value_raw(lhs);
	LLVMValueRef rhs_value = llvm_value_raw(rhs);
	switch (binary_op)
	{
		case BINARYOP_ERROR:
			UNREACHABLE_VOID
		case BINARYOP_MULT:
			if (is_float)
			{
				val = LLVMBuildFMul(c->builder, lhs_value, rhs_value, "fmul");
				break;
			}
			val = llvm_emit_mult_int(c, lhs_type, lhs_value, rhs_value, expr->loc);
			break;
		case BINARYOP_SUB:
			if (type_is_pointer_vector(lhs_type))
			{
				Type *element_type = lhs_type->array.base->pointer;
				int len = (int)LLVMGetVectorSize(LLVMTypeOf(lhs_value));
				LLVMTypeRef int_vec_type = llvm_get_type(c, type_get_vector_from_vector(type_sz, lhs_type)); // NOLINT(readability-suspicious-call-argument)
				if (lhs_type == rhs_type)
				{
					val = LLVMBuildSub(c->builder, LLVMBuildPtrToInt(c->builder, lhs_value, int_vec_type, ""),
					                   LLVMBuildPtrToInt(c->builder, rhs_value, int_vec_type, ""), "");
					LLVMValueRef divisor = llvm_emit_const_vector(llvm_const_size(c, type_size(element_type)), len);
					val = LLVMBuildExactSDiv(c->builder, val, divisor, "");
					break;
				}
				rhs_value = LLVMBuildNeg(c->builder, rhs_value, "");
				val = llvm_emit_pointer_gep_raw(c, lhs_value, rhs_value, type_size(element_type));
				break;
			}
			if (lhs_type->type_kind == TYPE_POINTER)
			{
				if (lhs_type == rhs_type)
				{
					LLVMTypeRef int_type = c->size_type;
					val = LLVMBuildSub(c->builder, LLVMBuildPtrToInt(c->builder, lhs_value, int_type, ""),
									   LLVMBuildPtrToInt(c->builder, rhs_value, int_type, ""), "");
					val = LLVMBuildExactSDiv(c->builder, val, llvm_const_size(c, type_size(lhs_type->pointer)), "");
					break;
				}
				rhs_value = LLVMBuildNeg(c->builder, rhs_value, "");
				val = llvm_emit_pointer_gep_raw(c, lhs_value, rhs_value, type_size(lhs_type->pointer));
				break;
			}
			if (is_float)
			{
				val = LLVMBuildFSub(c->builder, lhs_value, rhs_value, "fsub");
				break;
			}
			val = llvm_emit_sub_int(c, lhs_type, lhs_value, rhs_value, expr->loc);
			break;
		case BINARYOP_ADD:
			if (type_is_pointer_vector(lhs_type))
			{
				Type *element_type = lhs_type->array.base->pointer;
				val = llvm_emit_pointer_gep_raw(c, lhs_value, rhs_value, type_size(element_type));
				break;
			}
			if (lhs_type->type_kind == TYPE_POINTER)
			{
				ASSERT(type_is_integer(rhs_type));
				val = llvm_emit_pointer_gep_raw(c, lhs_value, rhs_value, type_size(lhs_type->pointer));
				break;
			}
			if (is_float)
			{
				val = LLVMBuildFAdd(c->builder, lhs_value, rhs_value, "fadd");
				break;
			}
			val = llvm_emit_add_int(c, lhs_type, lhs_value, rhs_value, expr->loc);
			break;
		case BINARYOP_DIV:
			if (is_float)
			{
				val = LLVMBuildFDiv(c->builder, lhs_value, rhs_value, "fdiv");
				break;
			}
			llvm_emit_trap_zero(c, rhs_type, rhs_value, PANIC_FN_DIV_ZERO, expr->loc);
			if (!is_unsigned && !vector_type && type_size(lhs_type) < 4)
			{
				LLVMTypeRef int_type = llvm_get_type(c, type_int);
				val = LLVMBuildSDiv(c->builder, llvm_sext_trunc(c, lhs_value, int_type), llvm_sext_trunc(c, rhs_value, int_type), "sdiv");
				val = llvm_zext_trunc(c, val, LLVMTypeOf(lhs_value));
				break;
			}
			val = is_unsigned
				  ? LLVMBuildUDiv(c->builder, lhs_value, rhs_value, "udiv")
				  : LLVMBuildSDiv(c->builder, lhs_value, rhs_value, "sdiv");
			break;
		case BINARYOP_MOD:
			if (is_float)
			{
				val = LLVMBuildFRem(c->builder, lhs_value, rhs_value, "fmod");
				break;
			}
			llvm_emit_trap_zero(c, rhs_type, rhs_value, PANIC_FN_REM_ZERO, expr->loc);
			if (!is_unsigned && !vector_type && type_size(lhs_type) < 4)
			{
				LLVMTypeRef int_type = llvm_get_type(c, type_int);
				val = LLVMBuildSRem(c->builder, llvm_sext_trunc(c, lhs_value, int_type), llvm_sext_trunc(c, rhs_value, int_type), "smod");
				val = llvm_zext_trunc(c, val, LLVMTypeOf(lhs_value));
				break;
			}
			val = is_unsigned
				  ? LLVMBuildURem(c->builder, lhs_value, rhs_value, "umod")
				  : LLVMBuildSRem(c->builder, lhs_value, rhs_value, "smod");
			break;
		case BINARYOP_SHR:
			rhs_value = llvm_emit_shift_amount(c, rhs_value, rhs_type, lhs_value, lhs_type, expr->loc);
			val = is_unsigned
				  ? LLVMBuildLShr(c->builder, lhs_value, rhs_value, "lshr")
				  : LLVMBuildAShr(c->builder, lhs_value, rhs_value, "ashr");
			if (!llvm_is_global_eval(c)) val = LLVMBuildFreeze(c->builder, val, "");
			break;
		case BINARYOP_SHL:
			rhs_value = llvm_emit_shift_amount(c, rhs_value, rhs_type, lhs_value, lhs_type, expr->loc);
			val = LLVMBuildShl(c->builder, lhs_value, rhs_value, "shl");
			if (!llvm_is_global_eval(c)) val = LLVMBuildFreeze(c->builder, val, "");
			break;
		case BINARYOP_BIT_AND:
			if (lhs.type->type_kind == TYPE_ARRAY)
			{
				llvm_emit_bitstruct_binary_op(c, be_value, &lhs, &rhs, binary_op);
				return;
			}
			val = LLVMBuildAnd(c->builder, lhs_value, rhs_value, "and");
			break;
		case BINARYOP_BIT_OR:
			if (lhs.type->type_kind == TYPE_ARRAY)
			{
				llvm_emit_bitstruct_binary_op(c, be_value, &lhs, &rhs, binary_op);
				return;
			}
			val = LLVMBuildOr(c->builder, lhs_value, rhs_value, "or");
			break;
		case BINARYOP_BIT_XOR:
			if (lhs.type->type_kind == TYPE_ARRAY)
			{
				llvm_emit_bitstruct_binary_op(c, be_value, &lhs, &rhs, binary_op);
				return;
			}
			val = LLVMBuildXor(c->builder, lhs_value, rhs_value, "xor");
			break;
		case BINARYOP_ELSE:
		case BINARYOP_EQ:
		case BINARYOP_NE:
		case BINARYOP_GE:
		case BINARYOP_GT:
		case BINARYOP_LE:
		case BINARYOP_LT:
		case BINARYOP_VEC_EQ:
		case BINARYOP_VEC_NE:
		case BINARYOP_VEC_GE:
		case BINARYOP_VEC_GT:
		case BINARYOP_VEC_LE:
		case BINARYOP_VEC_LT:
		case BINARYOP_AND:
		case BINARYOP_OR:
		case BINARYOP_ASSIGN:
		case BINARYOP_MULT_ASSIGN:
		case BINARYOP_ADD_ASSIGN:
		case BINARYOP_SUB_ASSIGN:
		case BINARYOP_DIV_ASSIGN:
		case BINARYOP_MOD_ASSIGN:
		case BINARYOP_BIT_AND_ASSIGN:
		case BINARYOP_BIT_OR_ASSIGN:
		case BINARYOP_BIT_XOR_ASSIGN:
		case BINARYOP_SHR_ASSIGN:
		case BINARYOP_SHL_ASSIGN:
		case BINARYOP_CT_AND:
		case BINARYOP_CT_OR:
		case BINARYOP_CT_CONCAT:
		case BINARYOP_CT_CONCAT_ASSIGN:
			// Handled elsewhere.
			UNREACHABLE_VOID
	}
	ASSERT(val);
	llvm_value_set(be_value, val, expr->type);
}

static void llvm_emit_post_unary_expr(GenContext *context, BEValue *be_value, Expr *expr)
{

	llvm_emit_post_inc_dec(context,
	                       be_value,
	                       expr->unary_expr.expr,
	                       expr->unary_expr.operator == UNARYOP_INC ? 1 : -1, !expr->unary_expr.no_wrap);
}

void llvm_emit_typeid(GenContext *c, BEValue *be_value, Type *type)
{
	llvm_value_set(be_value, llvm_get_typeid(c, type->canonical), type_typeid);
}

void llvm_emit_try_assign_try_catch(GenContext *c, bool is_try, BEValue *be_value, BEValue *var_addr, BEValue *catch_addr, Expr *rhs)
{
	ASSERT(!catch_addr || llvm_value_is_addr(catch_addr));
	ASSERT(!var_addr || llvm_value_is_addr(var_addr));

	// 1.  Create after try/catch block
	LLVMBasicBlockRef catch_block = llvm_basic_block_new(c, "catch_landing");
	LLVMBasicBlockRef phi_catch = llvm_basic_block_new(c, "phi_try_catch");

	// 2. If we have a catch *and* we want to store it, set the catch variable
	LLVMValueRef catch_var = catch_addr ? llvm_value_raw(*catch_addr) : NULL;

	// 3. After catch, we want to end up in the landing, because otherwise we don't know the value for the phi.
	PUSH_CATCH_VAR_BLOCK(catch_var, catch_block);

	// 5. Emit the init part.
	llvm_emit_expr(c, be_value, rhs);

	// 6. If we haven't jumped yet, do it here (on error) to the catch block.
	llvm_value_fold_optional(c, be_value);

	// 7. Store the success block.
	LLVMBasicBlockRef success_block = llvm_get_current_block_if_in_use(c);

	// 8. If we have a variable, then we make the store.
	if (success_block && var_addr)
	{
		ASSERT(is_try && "Storing will only happen on try.");
		llvm_store(c, var_addr, be_value);
	}

	// 9. Restore the error stack.
	POP_CATCH();

	// 10. Special handling if no success.
	if (!success_block)
	{
		llvm_emit_block(c, catch_block);
		llvm_value_set(be_value, LLVMConstInt(c->bool_type, is_try ? 0 : 1, false), type_bool);
		return;
	}

	if (llvm_basic_block_is_unused(catch_block))
	{
		llvm_value_set(be_value, LLVMConstInt(c->bool_type, is_try ? 1 : 0, false), type_bool);
		return;
	}

	// 10. Jump to the phi
	llvm_emit_br(c, phi_catch);


	// 11. Emit the catch and jump.
	llvm_emit_block(c, catch_block);
	llvm_emit_br(c, phi_catch);

	// 12. Emit the phi
	llvm_emit_block(c, phi_catch);

	// 13. Use a phi to pick true / false.
	LLVMValueRef from_try = LLVMConstInt(c->bool_type, is_try ? 1 : 0, false);
	LLVMValueRef from_catch = LLVMConstInt(c->bool_type, is_try ? 0 : 1, false);
	llvm_new_phi(c, be_value, "val", type_bool, from_try, success_block, from_catch, catch_block);
}


/**
 * This is the foo! instruction.
 */
static inline void llvm_emit_rethrow_expr(GenContext *c, BEValue *be_value, Expr *expr)
{
	LLVMBasicBlockRef guard_block = llvm_basic_block_new(c, "guard_block");
	LLVMBasicBlockRef no_err_block = llvm_basic_block_new(c, "noerr_block");

	// Set the catch/error var
	BEValue error_var_ref = llvm_emit_alloca_b(c, type_fault, "error_var");

	PUSH_CATCH_VAR_BLOCK(llvm_value_raw(error_var_ref), guard_block);

	llvm_emit_folded_in_block(c, be_value, expr->rethrow_expr.inner);

	// Restore.
	POP_CATCH();

	// Emit success and to end.
	bool emit_no_err = llvm_emit_br(c, no_err_block);

	// Emit else
	llvm_emit_block(c, guard_block);

	// Ensure we are on a branch that is non-empty.
	if (llvm_emit_check_block_branch(c))
	{
		PUSH_DEFER_ERROR(llvm_value_raw(error_var_ref));
		llvm_emit_statement_chain(c, expr->rethrow_expr.cleanup);
		POP_DEFER_ERROR();
		if (expr->rethrow_expr.in_block)
		{
			BlockExit *exit = *expr->rethrow_expr.in_block;
			if (exit->block_error_var)
			{
				llvm_store_to_ptr(c, exit->block_error_var, &error_var_ref);
			}
			llvm_emit_br(c, exit->block_optional_exit);
		}
		else
		{
			llvm_emit_return_abi(c, NULL, &error_var_ref);
		}
	}

	if (emit_no_err) llvm_emit_block(c, no_err_block);

}


/**
 * This is the foo? instruction.
 */
static inline void llvm_emit_force_unwrap_expr(GenContext *c, BEValue *be_value, Expr *expr)
{
	LLVMBasicBlockRef panic_block = llvm_basic_block_new(c, "panic_block");
	LLVMBasicBlockRef no_err_block = llvm_basic_block_new(c, "noerr_block");

	// Set the catch/error var
	BEValue error_var_ref = llvm_emit_alloca_b(c, type_fault, "error_var");

	PUSH_CATCH_VAR_BLOCK(llvm_value_raw(error_var_ref), panic_block);

	llvm_emit_folded_in_block(c, be_value, expr->inner_expr);

	// Restore.
	POP_CATCH();

	// Emit success and to end.
	bool emit_no_err = llvm_emit_br(c, no_err_block);

	// Emit panic
	llvm_emit_block(c, panic_block);

	// Ensure we are on a branch that is non-empty.
	if (llvm_emit_check_block_branch(c))
	{
		// TODO, we should add info about the error.
		error_var_ref.type = type_fault;
		llvm_emit_panic(c, PANIC_FN_UNWRAP, expr->loc, NULL, &error_var_ref);
	}
	if (emit_no_err)
	{
		llvm_emit_block(c, no_err_block);
		EMIT_EXPR_LOC(c, expr);
	}
}


static void llvm_emit_vector_assign_expr(GenContext *c, BEValue *be_value, Expr *expr)
{
	Expr *left = exprptr(expr->binary_expr.left);
	BinaryOp binary_op = expr->binary_expr.operator;
	BEValue addr;

	bool is_swizzle = left->expr_kind == EXPR_SWIZZLE;

	if (binary_op == BINARYOP_ASSIGN)
	{
		llvm_emit_expr(c, be_value, exprptr(expr->binary_expr.right));
		RETURN_ON_EMPTY_BLOCK(be_value);
	}
	if (left->expr_kind == EXPR_SWIZZLE)
	{
		// Emit the variable
		llvm_emit_exprid(c, &addr, left->swizzle_expr.parent);
	}
	else
	{
		// Emit the variable
		llvm_emit_exprid(c, &addr, left->subscript_expr.expr);
	}
	RETURN_ON_EMPTY_BLOCK(be_value);
	// Emit the variable
	llvm_value_addr(c, &addr);

	if (is_swizzle)
	{
		if (binary_op > BINARYOP_ASSIGN)
		{
			BEValue lhs;
			llvm_emit_swizzle_from_value(c, llvm_load_value_store(c, &addr), &lhs, left);
			BinaryOp base_op = binaryop_assign_base_op(binary_op);
			ASSERT(base_op != BINARYOP_ERROR);
			llvm_value_rvalue(c, &lhs);
			llvm_emit_binary(c, be_value, expr, &lhs, base_op);
		}
		RETURN_ON_EMPTY_BLOCK(be_value);
		llvm_value_rvalue(c, be_value);
		RETURN_ON_EMPTY_BLOCK(be_value);
		LLVMValueRef vector_value = llvm_load_value_store(c, &addr);
		if (addr.type->array.base == type_bool) vector_value = llvm_emit_trunc_bool(c, vector_value);
		const char *sw_ptr = left->swizzle_expr.swizzle;
		ASSERT(be_value->type->array.len <= INT_MAX);
		int vec_len = (int)be_value->type->array.len;
		LLVMValueRef result = llvm_value_raw(*be_value);
		for (int i = 0; i < vec_len; i++)
		{
			int index = SWIZZLE_INDEX(sw_ptr[i]);
			LLVMValueRef val = llvm_emit_extract_value(c, result, i);
			vector_value = llvm_emit_insert_value(c, vector_value, val, index);
		}
		llvm_value_set(be_value, vector_value, addr.type);
		llvm_store(c, &addr, be_value);
		llvm_value_set(be_value, result, expr->type);
		return;
	}
	// Emit the index
	BEValue index;
	llvm_emit_exprid(c, &index, left->subscript_expr.index.expr);
	RETURN_ON_EMPTY_BLOCK(be_value);
	LLVMValueRef index_val = llvm_emit_vector_index(c, left, &index, addr.type->array.len);
	if (binary_op > BINARYOP_ASSIGN)
	{
		BinaryOp base_op = binaryop_assign_base_op(binary_op);
		ASSERT(base_op != BINARYOP_ERROR);
		BEValue lhs;
		llvm_value_set(&lhs, LLVMBuildExtractElement(c->builder, llvm_load_value_store(c, &addr), index_val, "elem"), expr->type);
		llvm_emit_binary(c, be_value, expr, &lhs, base_op);
		RETURN_ON_EMPTY_BLOCK(be_value);
	}

	LLVMValueRef new_value = LLVMBuildInsertElement(c->builder, llvm_load_value_store(c, &addr), llvm_load_value_store(c, be_value),
	                                                index_val, "elemset");
	llvm_store_raw(c, &addr, new_value);

}

static void llvm_emit_binary_expr(GenContext *c, BEValue *be_value, Expr *expr)
{
	BinaryOp binary_op = expr->binary_expr.operator;
	// Vector assign is handled separately.
	if (binary_op >= BINARYOP_ASSIGN && expr_is_vector_index_or_swizzle(exprptr(expr->binary_expr.left)))
	{
		llvm_emit_vector_assign_expr(c, be_value, expr);
		return;
	}

	// Operation + assign
	if (binary_op > BINARYOP_ASSIGN)
	{
		// Find the base op.
		BinaryOp base_op = binaryop_assign_base_op(binary_op);
		ASSERT(base_op != BINARYOP_ERROR);

		Expr *left = exprptr(expr->binary_expr.left);
		if (left->expr_kind == EXPR_IDENTIFIER && IS_OPTIONAL(exprptr(expr->binary_expr.right)))
		{
			Expr op_expr = *expr;
			op_expr.binary_expr.operator = base_op;
			llvm_value_set_decl(c, be_value, left->ident_expr);
			*be_value = llvm_emit_assign_expr(c, be_value, NULL, &op_expr, decl_optional_ref(c, left->ident_expr), false);
			return;
		}

		// Get the left hand side, which must be an address.
		BEValue addr;
		if (!llvm_emit_folded_in_block(c, &addr, left)) RETURN_EMPTY_BLOCK(be_value);

		ASSERT(llvm_value_is_addr(&addr));

		// Perform the binary operation, using the already loaded LHS.
		llvm_emit_binary(c, be_value, expr, &addr, base_op);

		RETURN_ON_EMPTY_BLOCK(be_value);

		// Store it.
		llvm_store(c, &addr, be_value);
		return;
	}

	if (binary_op == BINARYOP_ASSIGN)
	{
		Expr *left = exprptr(expr->binary_expr.left);

		// If the LHS is an identifier, then we're assigning the optional value to that.
		if (left->expr_kind == EXPR_IDENTIFIER)
		{
			llvm_value_set_decl(c, be_value, left->ident_expr);
			*be_value = llvm_emit_assign_expr(c, be_value, NULL, exprptr(expr->binary_expr.right), decl_optional_ref(c, left->ident_expr), false);
			return;
		}

		*be_value = llvm_emit_assign_expr(c, be_value, left, exprptr(expr->binary_expr.right), NULL, false);

		// Emit the result.
		return;
	}

	// Emit binary, LHS is not loaded.
	llvm_emit_binary(c, be_value, expr, NULL, binary_op);
}


static void llvm_emit_ternary_branch(GenContext *c, BEValue *value, Expr *expr, BEValue *result)
{
	if (!result)
	{
		llvm_emit_rvalue_in_block(c, value, expr);
		return;
	}
	if (llvm_emit_folded_in_block(c, value, expr) && llvm_get_current_block_if_in_use(c)) llvm_store(c, result, value);
}

void gencontext_emit_ternary_expr(GenContext *c, BEValue *value, Expr *expr)
{
	ASSERT(expr->ternary_expr.then_expr);

	// Generate condition and conditional branch
	Expr *cond = exprptr(expr->ternary_expr.cond);
	if (!llvm_emit_rvalue_in_block(c, value, cond))
	{
		llvm_value_set_empty(value);
		return;
	}

	Expr *else_expr = exprptr(expr->ternary_expr.else_expr);
	Expr *then_expr = exprptr(expr->ternary_expr.then_expr);
	bool by_addr = type_contains_padded_union(expr->type) || llvm_temp_as_address(type_no_optional(expr->type));

	if (!by_addr && !IS_OPTIONAL(expr) && expr_is_const(else_expr)
		&& expr_is_const(then_expr))
	{
		BEValue left;
		llvm_emit_expr(c, &left, then_expr);
		llvm_value_rvalue(c, &left);
		BEValue right;
		llvm_emit_expr(c, &right, else_expr);
		llvm_value_rvalue(c, &right);
		LLVMValueRef val = LLVMBuildSelect(c->builder, llvm_value_raw(*value), llvm_value_raw(left), llvm_value_raw(right), "ternary");
		llvm_value_set(value, val, right.type);
		return;
	}

	// Set up basic blocks, following Cone
	LLVMBasicBlockRef phi_block = llvm_basic_block_new(c, "cond.phi");
	LLVMBasicBlockRef rhs_block = llvm_basic_block_new(c, "cond.rhs");

	LLVMBasicBlockRef lhs_block = llvm_basic_block_new(c, "cond.lhs");
	llvm_emit_cond_br(c, value, lhs_block, rhs_block);
	llvm_emit_block(c, lhs_block);
	BEValue result = by_addr ? llvm_emit_alloca_b(c, type_no_optional(expr->type), "ternary") : (BEValue) { .value = NULL };
	BEValue lhs;
	llvm_emit_ternary_branch(c, &lhs, then_expr, by_addr ? &result : NULL);
	llvm_value_fold_pair(c, &lhs);
	LLVMValueRef lhs_value = llvm_value_raw(lhs);
	LLVMBasicBlockRef lhs_exit = llvm_get_current_block_if_in_use(c);
	if (lhs.type == type_bool && LLVMTypeOf(lhs_value) != c->bool_type)
	{
		llvm_emit_trunc_bool(c, lhs_value);
	}
	if (lhs_exit) llvm_emit_br(c, phi_block);

	llvm_emit_block(c, rhs_block);
	BEValue rhs;
	llvm_emit_ternary_branch(c, &rhs, else_expr, by_addr ? &result : NULL);
	llvm_value_fold_pair(c, &rhs);
	LLVMValueRef rhs_value = llvm_value_raw(rhs);
	if (rhs.type == type_bool && LLVMTypeOf(rhs_value) != c->bool_type)
	{
		llvm_emit_trunc_bool(c, rhs_value);
	}

	LLVMBasicBlockRef rhs_exit = llvm_get_current_block_if_in_use(c);
	if (rhs_exit) llvm_emit_br(c, phi_block);

	// Generate phi
	llvm_emit_block(c, phi_block);
	if (by_addr)
	{
		*value = result;
		return;
	}
	if (!rhs_exit)
	{
		if (!lhs_value) lhs_value = LLVMGetUndef(llvm_get_type(c, expr->type));
		llvm_value_set(value, lhs_value, expr->type);
		return;
	}

	if (!lhs_exit)
	{
		if (!rhs_value) rhs_value = LLVMGetUndef(llvm_get_type(c, expr->type));
		llvm_value_set(value, rhs_value, expr->type);
		return;
	}

	if (type_lowering(expr->type) == type_void)
	{
		llvm_value_set_empty(value);
		return;
	}

	llvm_new_phi(c, value, "val", expr->type, lhs_value, lhs_exit, rhs_value, rhs_exit);
}
static LLVMValueRef llvm_emit_real(LLVMTypeRef type, Float f)
{
	if (isnan(f.f))
	{
		return LLVMConstRealOfString(type, signbit(f.f) ? "-nan" : "nan");
	}
	if (isinf(f.f))
	{
		return LLVMConstRealOfString(type, f.f < 0 ? "-inf" : "inf");
	}
	scratch_buffer_clear();
	scratch_buffer_printf("%a", f.f);
	return LLVMConstRealOfStringAndSize(type, scratch_buffer_ptr(), scratch_buffer_len());
}

static inline void llvm_emit_const_initializer_list_expr(GenContext *c, BEValue *value, Expr *expr)
{
	if (llvm_is_global_eval(c) || type_flat_is_vector(expr->type) || type_flatten(expr->type)->type_kind == TYPE_BITSTRUCT)
	{
		ASSERT(type_flatten(expr->type)->type_kind != TYPE_SLICE);
		llvm_value_set(value, llvm_emit_const_initializer(c, expr->const_expr.initializer, false), expr->type);
		return;
	}
	*value = llvm_emit_alloca_b(c, expr->type, "literal");
	llvm_emit_const_initialize_reference(c, value, expr);
}

static void llvm_emit_const_expr(GenContext *c, BEValue *be_value, Expr *expr)
{
	Type *type = type_lowering(expr->type)->canonical;
	bool is_bytes = false;
	switch (expr->const_expr.const_kind)
	{
		case CONST_REF:
		{
			Decl *decl = expr->const_expr.global_ref;
			LLVMValueRef backend_ref = llvm_get_ref(c, decl);
			llvm_value_set(be_value, backend_ref, expr->type);
			return;
		}
		case CONST_INTEGER:
		{
			LLVMValueRef value;
			Int128 i = expr->const_expr.ixx.i;
			switch (expr->const_expr.ixx.type)
			{
				case TYPE_I128:
				case TYPE_U128:
				{
					uint64_t words[2] = { i.low, i.high };
					value = LLVMConstIntOfArbitraryPrecision(llvm_get_type(c, type), 2, words);
					break;
				}
				default:
					value = llvm_const_int(c, type, i.low);
					break;
			}
			llvm_value_set(be_value, value, type);
			return;
		}
		case CONST_INITIALIZER:
			llvm_emit_const_initializer_list_expr(c, be_value, expr);
			return;
		case CONST_FLOAT:
			llvm_value_set(be_value, llvm_emit_real(llvm_get_type(c, type), expr->const_expr.fxx), type);
			return;
		case CONST_SLICE:
			if (!expr->const_expr.slice_init)
			{
				llvm_value_set(be_value, llvm_get_zero(c, type), type);
				return;
			}
			else // NOLINT
			{
				ConstInitializer *init = expr->const_expr.slice_init;
				if (llvm_is_global_eval(c) || type_flat_is_vector(expr->type) || type_flatten(expr->type)->type_kind == TYPE_BITSTRUCT)
				{
					LLVMValueRef value = llvm_emit_const_initializer(c, init, false);
					AlignSize alignment = type_alloca_alignment(init->type);
					LLVMValueRef global_copy = llvm_add_global_raw(c, ".__const_slice", LLVMTypeOf(value), alignment);
					LLVMSetInitializer(global_copy, value);
					llvm_set_private_declaration(global_copy);
					ASSERT(type_is_arraylike(init->type));
					LLVMValueRef val = llvm_emit_aggregate_two(c, type, global_copy, llvm_const_size(c, init->type->array.len));
					llvm_value_set(be_value, val, type);
				}
				else
				{
					ASSERT(type_is_arraylike(init->type));
					BEValue literal = llvm_emit_alloca_b(c, init->type, "literal");
					llvm_emit_const_init_ref(c, &literal, init, true);
					LLVMValueRef val = llvm_emit_aggregate_two(c, type, llvm_value_raw(literal), llvm_const_size(c, init->type->array.len));
					llvm_value_set(be_value, val, type);
				}
			}
			return;
		case CONST_POINTER:
			if (!expr->const_expr.ptr)
			{
				llvm_value_set(be_value, llvm_get_zero(c, type), type);
			}
			else
			{
				llvm_value_set(be_value, LLVMBuildIntToPtr(c->builder, llvm_const_int(c, type_uptr, expr->const_expr.ptr), llvm_get_type(c, type), ""), type);
			}
			return;
		case CONST_BOOL:
			llvm_value_set(be_value, LLVMConstInt(c->bool_type, expr->const_expr.b ? 1 : 0, 0), type_bool);
			return;
		case CONST_BYTES:
			is_bytes = true;
			FALLTHROUGH;
		case CONST_STRING:
		{
			Type *str_type = type_lowering(expr->type);
			bool is_array = str_type->type_kind == TYPE_ARRAY || (type_kind_is_real_vector(str_type->type_kind) && type_size(type->array.base) == 1);
			if (is_array && llvm_is_global_eval(c))
			{
				// In the global alloc case, create the byte array.
				ArrayIndex array_len = str_type->array.len;
				ArrayIndex size = expr->const_expr.bytes.len;
				size += 1;
				LLVMValueRef string;
				if (array_len == size)
				{
					string = llvm_get_zstring(c, expr->const_expr.bytes.ptr, expr->const_expr.bytes.len);
				}
				else if (array_len < size)
				{
					string = llvm_get_bytes(c, expr->const_expr.bytes.ptr, array_len);
				}
				else
				{
					char *buffer = ccalloc(1, array_len);
					memcpy(buffer, expr->const_expr.bytes.ptr, expr->const_expr.bytes.len);
					string = llvm_get_bytes(c, buffer, array_len);
				}
				llvm_value_set(be_value, string, type);
				return;
			}
			// local case or creating a pointer / slice.
			// In this case we first create the constant.
			ArrayIndex len = expr->const_expr.bytes.len;
			if (len == 0 && str_type->type_kind == TYPE_SLICE)
			{
				LLVMValueRef data[2] = { llvm_emit_zstring_named(c, "", ".emptystr"), LLVMConstNull(c->size_type) };
				llvm_value_set(be_value, llvm_get_struct_named(c->chars_type, data, 2), expr->type);
				return;
			}
			ArrayIndex size = expr->const_expr.bytes.len;
			size++;
			if (is_array && type->array.len > size) size = type->array.len;
			LLVMValueRef data = llvm_get_zstring(c, expr->const_expr.bytes.ptr, expr->const_expr.bytes.len);
			LLVMValueRef trailing_zeros = NULL;
			if (size > len + 1)
			{
				trailing_zeros = llvm_get_zero_raw(LLVMArrayType(c->byte_type, size - len - 1));
			}
			if (trailing_zeros)
			{
				LLVMValueRef values[2] = { data, trailing_zeros };
				data = llvm_get_packed_struct(c, values, 2);
			}
			LLVMValueRef global_name = llvm_add_global_raw(c, is_bytes ? ".bytes" : ".str", LLVMTypeOf(data), 1);
			llvm_set_private_declaration(global_name);
			LLVMSetGlobalConstant(global_name, 1);

			LLVMSetInitializer(global_name, data);
			if (is_array)
			{
				llvm_value_set_address(c, be_value, global_name, type, 1);
			}
			else
			{
				if (str_type->type_kind == TYPE_SLICE)
				{
					LLVMValueRef len_value = llvm_const_size(c, len);
					llvm_value_aggregate_two(c, be_value, str_type, global_name, len_value);
				}
				else
				{
					llvm_value_set(be_value, global_name, type);
				}
			}
			return;
		}
		case CONST_TYPEID:
			llvm_emit_typeid(c, be_value, expr->const_expr.typeid);
			return;
		case CONST_FAULT:
		{
			Decl *decl = expr->const_expr.fault;
			LLVMValueRef value = decl ? LLVMBuildPtrToInt(c->builder, llvm_get_ref(c, decl), llvm_get_type(c, type_fault), "") : llvm_get_zero(c, type_fault);
			llvm_value_set(be_value, value, type_fault);
			return;
		}
		case CONST_ENUM:
			llvm_value_set(be_value, llvm_const_int(c, type, expr->const_expr.enum_val->enum_constant.inner_ordinal), type);
			return;
		case CONST_MEMBER:
		case CONST_REFLECTION:
		case CONST_UNTYPED_LIST:
			// This is valid in the case that this will be discarded anyway.
			llvm_value_set(be_value, NULL, type_void);
			return;
	}
	UNREACHABLE_VOID
}




static void llvm_expand_array_to_args(GenContext *c, Type *param_type, LLVMValueRef expand_ptr, LLVMValueRef *args, int *arg_count_ref, AlignSize alignment)
{
	Type *element = param_type->array.base;
	for (ArrayIndex i = 0; i < param_type->array.len; i++)
	{
		AlignSize load_align;
		LLVMValueRef element_ptr = llvm_emit_array_gep_raw(c, expand_ptr, element, i, alignment, &load_align);
		llvm_expand_type_to_args(c, param_type->array.base, element_ptr, args, arg_count_ref, load_align);
	}
}

static void llvm_expand_struct_to_args(GenContext *context, Type *param_type, LLVMValueRef expand_ptr, LLVMValueRef *args, int *arg_count_ref, AlignSize alignment)
{
	FOREACH_IDX(i, Decl *, member, param_type->decl->strukt.members)
	{
		Type *member_type = member->type;
		AlignSize load_align;
		LLVMValueRef member_ptr = llvm_emit_struct_gep_raw(context,
			expand_ptr,
			llvm_get_type(context, param_type),
			i,
			alignment,
			&load_align);
		llvm_expand_type_to_args(context, member_type, member_ptr, args, arg_count_ref, load_align);
	}
}

static void llvm_expand_type_to_args(GenContext *context, Type *param_type, LLVMValueRef expand_ptr, LLVMValueRef *args, int *arg_count_ref, AlignSize alignment)
{
	switch (type_lowering(param_type)->type_kind)
	{
		case LOWERED_TYPES:
		case TYPE_VOID:
		case TYPE_FUNC_RAW:
		case TYPE_FLEXIBLE_ARRAY:
		case TYPE_UNTYPEDLIST:
			UNREACHABLE_VOID
			break;
		case TYPE_BOOL:
		case ALL_INTS:
		case ALL_FLOATS:
		case TYPE_FUNC_PTR:
		case TYPE_POINTER:
			args[(*arg_count_ref)++] = llvm_load(context,
												 llvm_get_type(context, param_type),
												 expand_ptr,
												 alignment,
												 "loadexpanded");
			return;
		case TYPE_STRUCT:
			llvm_expand_struct_to_args(context, param_type, expand_ptr, args, arg_count_ref, alignment);
			break;
		case TYPE_ARRAY:
			llvm_expand_array_to_args(context, param_type, expand_ptr, args, arg_count_ref, alignment);
			break;
		case TYPE_VECTOR:
			UNREACHABLE_VOID;
		case TYPE_UNION:
		case TYPE_SLICE:
		case TYPE_SIMD_VECTOR:
		case TYPE_ANY:
			TODO
			break;
	}
}

void llvm_emit_struct_gep_ref(GenContext *c, BEValue *ref, BEValue *member_ref, Type *element_type, int member_id)
{
	ASSERT(llvm_value_is_addr(ref));
	llvm_value_fold_optional(c, ref);
	AlignSize align;
	LLVMValueRef ptr = llvm_emit_struct_gep_raw(c, llvm_value_raw(*ref), llvm_get_type(c, ref->type), member_id, ref->alignment, &align);
	llvm_value_set_address(c, member_ref, ptr, element_type, align);
}

void llvm_emit_struct_member_ref(GenContext *c, BEValue *struct_ref, BEValue *member_ref, int member_id)
{
	ASSERT(struct_ref->type->type_kind == TYPE_STRUCT);
	llvm_emit_struct_gep_ref(c, struct_ref, member_ref, struct_ref->type->decl->strukt.members[member_id]->type, member_id);
}



LLVMValueRef llvm_emit_struct_gep_raw(GenContext *c, LLVMValueRef ptr, LLVMTypeRef struct_type, int index,
                                      int struct_alignment, AlignSize *alignment)
{
	*alignment = type_min_alignment((AlignSize)LLVMOffsetOfElement(c->target_data, struct_type, index), struct_alignment);
	if (!index) return ptr;
	ByteSize offset = (ByteSize)LLVMOffsetOfElement(c->target_data, struct_type, index);
	return llvm_emit_const_ptradd_inbounds_raw(c, ptr, offset);
}

BEValue llvm_emit_array_gep_index(GenContext *c, BEValue *parent, BEValue *index)
{
	ASSERT(llvm_value_is_addr(parent));
	Type *element = type_lowering(parent->type->array.base);
	AlignSize alignment;
	LLVMValueRef ptr = llvm_emit_array_gep_raw_index(c, llvm_value_raw(*parent), index, parent->alignment, &alignment, type_size(element));
	return (BEValue) { .value = ptr, .type = element, .kind = BE_ADDRESS, .alignment = alignment };
}

LLVMValueRef llvm_emit_array_gep_raw_index(GenContext *c, LLVMValueRef ptr, BEValue *index, AlignSize array_alignment, AlignSize *alignment, ByteSize element_size)
{
	LLVMValueRef index_val = llvm_load_value(c, index);
	Type *index_type = index->type;
	ASSERT(type_is_integer(index_type));
	if (type_is_unsigned(index_type) && type_size(index_type) < type_size(type_usz))
	{
		index_val = llvm_zext_trunc(c, index_val, c->size_type);
	}
	*alignment = type_min_alignment_size(element_size, array_alignment);
	return llvm_emit_pointer_inbounds_gep_raw(c, ptr, index_val, element_size);
}

BEValue llvm_emit_array_gep(GenContext *c, BEValue *parent, ArrayIndex index)
{
	ASSERT(llvm_value_is_addr(parent));
	BEValue index_value;
	llvm_value_set(&index_value, llvm_const_size(c, index), type_sz);
	return llvm_emit_array_gep_index(c, parent, &index_value);
}

// Essentially &(*ptr)[x]
LLVMValueRef llvm_emit_array_gep_raw(GenContext *c, LLVMValueRef ptr, Type *element_type, ArrayIndex index, AlignSize array_alignment, AlignSize *alignment)
{
	BEValue index_value;
	llvm_value_set(&index_value, llvm_const_size(c, index), type_sz);
	return llvm_emit_array_gep_raw_index(c, ptr, &index_value, array_alignment, alignment, type_size(element_type));
}

LLVMValueRef llvm_emit_ptradd_raw(GenContext *c, LLVMValueRef ptr, LLVMValueRef offset, ByteSize mult)
{
	if (LLVMIsConstant(offset) && LLVMIsNull(offset))
	{
		return ptr;
	}
	if (mult == 1) return LLVMBuildGEP2(c->builder, c->byte_type, ptr, &offset, 1, "ptradd_any");
	return LLVMBuildGEP2(c->builder, LLVMArrayType(c->byte_type, mult), ptr, &offset, 1, "ptroffset_any");
}

LLVMValueRef llvm_emit_ptradd_inbounds_raw(GenContext *c, LLVMValueRef ptr, LLVMValueRef offset, ByteSize mult)
{
	if (LLVMIsConstant(offset) && LLVMIsNull(offset)) return ptr;
	if (mult == 1) return LLVMBuildInBoundsGEP2(c->builder, c->byte_type, ptr, &offset, 1, "ptradd");
	return LLVMBuildInBoundsGEP2(c->builder, LLVMArrayType(c->byte_type, mult), ptr, &offset, 1, "ptroffset");
}

static LLVMValueRef vec_slots[MAX_VECTOR_WIDTH];

LLVMValueRef llvm_emit_const_vector_pot(LLVMValueRef value, ArrayIndex len)
{
	ASSERT(len < (int)(UINT32_MAX / 4));
	ArrayIndex npot = (ArrayIndex)next_highest_power_of_2(len);
	for (ArrayIndex i = 0; i < len; i++)
	{
		vec_slots[i] = value;
	}
	for (ArrayIndex i = len; i < npot; i++)
	{
		vec_slots[i] = LLVMGetUndef(LLVMTypeOf(value));
	}
	return LLVMConstVector(vec_slots, npot);
}

LLVMValueRef llvm_emit_const_vector(LLVMValueRef value, ArrayIndex len)
{
	for (ArrayIndex i = 0; i < len; i++)
	{
		vec_slots[i] = value;
	}
	return LLVMConstVector(vec_slots, len);
}


static LLVMValueRef llvm_ptr_mult(GenContext *c, LLVMValueRef offset, ByteSize size)
{
	if (size == 1) return offset;

	LLVMTypeRef offset_type = LLVMTypeOf(offset);
	LLVMValueRef mult;
	if (LLVMGetTypeKind(offset_type) == LLVMVectorTypeKind)
	{
		mult = llvm_emit_const_vector(LLVMConstInt(LLVMGetElementType(offset_type), size, false), (int)LLVMGetVectorSize(offset_type));
	}
	else
	{
		mult = LLVMConstInt(offset_type, size, false);
	}
	return LLVMBuildMul(c->builder, offset, mult, "");
}

LLVMValueRef llvm_emit_pointer_gep_raw(GenContext *c, LLVMValueRef ptr, LLVMValueRef offset, ByteSize element_size)
{
	if (LLVMIsConstant(offset))
	{
		return llvm_emit_ptradd_raw(c, ptr, llvm_ptr_mult(c, offset, element_size), 1);
	}
	return llvm_emit_ptradd_raw(c, ptr, offset, element_size);
}


LLVMValueRef llvm_emit_pointer_inbounds_gep_raw(GenContext *c, LLVMValueRef ptr, LLVMValueRef offset, ByteSize size)
{
	if (LLVMIsConstant(offset))
	{
		return llvm_emit_ptradd_inbounds_raw(c, ptr, llvm_ptr_mult(c, offset, size), 1);
	}
	return llvm_emit_ptradd_inbounds_raw(c, ptr, offset, size);
}

LLVMValueRef llvm_emit_const_ptradd_inbounds_raw(GenContext *c, LLVMValueRef ptr, ByteSize offset)
{
	return llvm_emit_ptradd_inbounds_raw(c, ptr, llvm_const_size(c, offset), 1);
}

void llvm_emit_slice_len(GenContext *c, BEValue *slice, BEValue *len)
{
	if (slice->kind == BE_PAIR)
	{
		llvm_value_set(len, llvm_value_second(*slice), type_sz);
		return;
	}
	if (!llvm_value_is_addr(slice))
	{
		llvm_value_set(len, llvm_emit_extract_value(c, llvm_value_raw(*slice), 1), type_sz);
		return;
	}
	llvm_emit_struct_gep_ref(c, slice, len, type_sz, 1);
}

void llvm_emit_slice_pointer(GenContext *c, BEValue *slice, BEValue *pointer)
{
	ASSERT(slice->type->type_kind == TYPE_SLICE);
	Type *ptr_type = type_get_ptr(slice->type->array.base);
	llvm_value_fold_optional(c, slice);
	if (slice->kind == BE_ADDRESS)
	{
		if (llvm_is_global_eval(c) && LLVMIsAGlobalVariable(llvm_value_raw(*slice)))
		{
			llvm_value_set(slice, LLVMGetInitializer(llvm_value_raw(*slice)), slice->type);
			goto NEXT;
		}
		llvm_emit_struct_gep_ref(c, slice, pointer, ptr_type, 0);
		return;
	}
NEXT:;
	LLVMValueRef ptr = slice->kind == BE_PAIR ? llvm_value_first(*slice) : llvm_emit_extract_value(c, llvm_value_raw(*slice), 0);
	llvm_value_set(pointer, ptr, ptr_type);
}

static void llvm_emit_any_pointer(GenContext *c, BEValue *any, BEValue *pointer)
{
	llvm_value_fold_optional(c, any);
	if (any->kind == BE_ADDRESS)
	{
		llvm_emit_struct_gep_ref(c, any, pointer, type_voidptr, 0);
		return;
	}
	LLVMValueRef ptr = any->kind == BE_PAIR ? llvm_value_first(*any) : llvm_emit_extract_value(c, llvm_value_raw(*any), 0);
	llvm_value_set(pointer, ptr, type_voidptr);
}

void llvm_value_struct_gep(GenContext *c, BEValue *element, BEValue *struct_pointer, int index)
{
	llvm_value_fold_optional(c, struct_pointer);
	ArrayIndex actual_index = -1;
	Decl *member = NULL;
	for (ArrayIndex i = 0; i <= index; i++)
	{
		member = struct_pointer->type->decl->strukt.members[i];
		if (member->padding)
		{
			actual_index++;
		}
		actual_index++;
	}
	assert(member);
	llvm_emit_struct_gep_ref(c, struct_pointer, element, member->type, (int)actual_index);
}


void llvm_emit_parameter(GenContext *c, LLVMValueRef *args, int *arg_count_ref, ABIArgInfo *info, BEValue *be_value)
{
	Type *type = type_lowering(info->original_type);
	switch (info->rewrite)
	{
		case PARAM_RW_NONE:
			break;
		case PARAM_RW_VEC_TO_ARRAY:
			llvm_emit_vec_to_array(c, be_value, type);
			break;
		case PARAM_RW_EXPAND_ELEMENTS:
		{
			ASSERT(type_flatten(be_value->type)->type_kind == TYPE_SLICE && "Only slices are expanded.");
			BEValue element;
			llvm_emit_slice_pointer(c, be_value, &element);
			args[(*arg_count_ref)++] = llvm_load_value_store(c, &element);
			llvm_emit_slice_len(c, be_value, &element);
			args[(*arg_count_ref)++] = llvm_load_value_store(c, &element);
			return;
		}
	}
	ASSERT(be_value->type->canonical == type);
	switch (info->kind)
	{
		case ABI_ARG_IGNORE:
			// Skip.
			return;
		case ABI_ARG_INDIRECT:
		{
			// If we want we could optimize for structs by doing it by reference here.
			ASSERT(info->indirect.alignment == type_abi_alignment(type) || info->attributes.realign);
			if (info->attributes.by_val && llvm_value_is_addr(be_value) && info->indirect.alignment <= be_value->alignment)
			{
				llvm_value_fold_optional(c, be_value);
				args[(*arg_count_ref)++] = llvm_value_raw(*be_value);
				return;
			}
			BEValue indirect = llvm_emit_alloca_b_realign(c, type, info->indirect.alignment, "indirectarg");
			llvm_store(c, &indirect, be_value);
			args[(*arg_count_ref)++] = llvm_value_raw(indirect);
			return;
		}
		case ABI_ARG_DIRECT:
			args[(*arg_count_ref)++] = llvm_load_value_store(c, be_value);
			return;
		case ABI_ARG_DIRECT_SPLIT_STRUCT_I32:
		{
			LLVMTypeRef coerce_type = llvm_get_coerce_type(c, info);
			ASSERT(coerce_type && coerce_type != llvm_get_type(c, type));
			AlignSize target_alignment = llvm_abi_alignment(c, coerce_type);

			AlignSize alignment;
			LLVMValueRef cast = llvm_emit_coerce_alignment(c, be_value, target_alignment, &alignment);
			LLVMTypeRef element = llvm_get_type(c, type_uint);
			for (int idx = 0; idx < info->direct_struct_expand; idx++)
			{
				AlignSize load_align;
				LLVMValueRef element_ptr = llvm_emit_struct_gep_raw(c, cast, coerce_type, idx, alignment, &load_align);
				args[(*arg_count_ref)++] = llvm_load(c, element, element_ptr, load_align, "");
			}
			return;
		}
		case ABI_ARG_DIRECT_COERCE:
		{
			LLVMTypeRef coerce_type = llvm_abi_type(c, info->direct_coerce_type);
			if (coerce_type == llvm_get_type(c, type))
			{
				args[(*arg_count_ref)++] = llvm_load_value_store(c, be_value);
				return;
			}
			args[(*arg_count_ref)++] = llvm_emit_coerce(c, coerce_type, be_value);
			return;
		}
		case ABI_ARG_DIRECT_COERCE_INT:
		{
			LLVMTypeRef coerce_type = LLVMIntTypeInContext(c->context, type_size(type) * 8);
			if (coerce_type == llvm_get_type(c, type))
			{
				args[(*arg_count_ref)++] = llvm_load_value_store(c, be_value);
				return;
			}
			args[(*arg_count_ref)++] = llvm_emit_coerce(c, coerce_type, be_value);
			return;
		}
		case ABI_ARG_DIRECT_PAIR:
		{
			ASSERT(type_flatten(be_value->type) == be_value->type);
			LLVMTypeRef original_type = llvm_get_type(c, be_value->type);
			LLVMTypeRef struct_type = llvm_get_coerce_type(c, info);
			AlignSize alignment;
			if (llvm_types_are_similar(original_type, struct_type))
			{
				// Optimization
				ASSERT(LLVMGetTypeKind(original_type) == LLVMStructTypeKind && LLVMCountStructElementTypes(original_type) == 2);
				if (llvm_value_is_addr(be_value))
				{
					LLVMValueRef ptr = llvm_emit_struct_gep_raw(c, llvm_value_raw(*be_value), original_type, 0, be_value->alignment, &alignment);
					args[(*arg_count_ref)++] = llvm_load(c, LLVMStructGetTypeAtIndex(original_type, 0), ptr, alignment, "lo");
					ptr = llvm_emit_struct_gep_raw(c, llvm_value_raw(*be_value), original_type, 1, be_value->alignment, &alignment);
					args[(*arg_count_ref)++] = llvm_load(c, LLVMStructGetTypeAtIndex(original_type, 1), ptr, alignment, "hi");
					return;
				}
				if (be_value->kind == BE_PAIR)
				{
					args[(*arg_count_ref)++] = llvm_value_first(*be_value);
					args[(*arg_count_ref)++] = llvm_value_second(*be_value);
					return;
				}
				args[(*arg_count_ref)++] = llvm_emit_extract_value(c, llvm_value_raw(*be_value), 0);
				args[(*arg_count_ref)++] = llvm_emit_extract_value(c, llvm_value_raw(*be_value), 1);
				return;
			}
			llvm_value_addr(c, be_value);
			REMINDER("Handle invalid alignment");
			// Here we do the following transform:
			// struct -> { lo, hi } -> lo, hi
			LLVMTypeRef lo = llvm_abi_type(c, info->direct_pair.lo);
			LLVMTypeRef hi = llvm_abi_type(c, info->direct_pair.hi);

			AlignSize struct_align = llvm_abi_alignment(c, struct_type);
			ByteSize size = type_size(be_value->type);
			bool overflow = aligned_offset(llvm_store_size(c, lo), llvm_abi_alignment(c, hi)) + llvm_store_size(c, hi) > size;
			LLVMValueRef cast = overflow ? llvm_emit_alloca(c, struct_type, struct_align, "coerce") : llvm_emit_coerce_alignment(c, be_value, struct_align, &struct_align);
			if (overflow) llvm_emit_memcpy(c, cast, struct_align, llvm_value_raw(*be_value), be_value->alignment, size);
			// Get the lo value.

			LLVMValueRef lo_ptr = llvm_emit_struct_gep_raw(c, cast, struct_type, 0, struct_align, &alignment);
			args[(*arg_count_ref)++] = llvm_load(c, lo, lo_ptr, alignment, "lo");
			// Get the hi value.
			LLVMValueRef hi_ptr = llvm_emit_struct_gep_raw(c, cast, struct_type, 1, struct_align, &alignment);
			args[(*arg_count_ref)++] = llvm_load(c, hi, hi_ptr, alignment, "hi");
			return;
		}
		case ABI_ARG_EXPAND_COERCE:
		{
			// Move this to an address (if needed)
			llvm_value_addr(c, be_value);
			LLVMValueRef addr = llvm_value_raw(*be_value);
			AlignSize align = be_value->alignment;
			args[(*arg_count_ref)++] = llvm_load(c, llvm_get_type(c, info->coerce_expand.lo), addr, align, "");
			LLVMTypeRef type2 = llvm_coerce_expand_hi_offset(c, &addr, info, &align);
			args[(*arg_count_ref)++] = llvm_load(c, type2, addr, align, "");
			return;
		}
		case ABI_ARG_EXPAND:
		{
			// Move this to an address (if needed)
			llvm_value_addr(c, be_value);
			llvm_expand_type_to_args(c, type, llvm_value_raw(*be_value), args, arg_count_ref, be_value->alignment);
			return; // NOLINT
		}
	}
}



void llvm_add_abi_call_attributes(GenContext *c, LLVMValueRef call_value, int count, ABIArgInfo **infos)
{
	for (int i = 0; i < count; i++)
	{
		ABIArgInfo *info = infos[i];
		if (info->attributes.signext)
		{
			llvm_attribute_add_call(c, call_value, attribute_id.sext, (int)info->param_index_start + 1, 0);
		}
		if (info->attributes.zeroext)
		{
			llvm_attribute_add_call(c, call_value, attribute_id.zext, (int)info->param_index_start + 1, 0);
		}
		if (info->attributes.stack_align)
		{
			llvm_attribute_add_call(c, call_value, attribute_id.alignstack, (int)info->param_index_start + 1, info->attributes.stack_align);
		}
		switch (info->kind)
		{
			case ABI_ARG_INDIRECT:
				if (info->attributes.by_val)
				{
					llvm_attribute_add_call_type(c,
												 call_value,
												 attribute_id.byval,
												 (int)info->param_index_start + 1,
												 llvm_get_type(c, info->indirect.type));
				}
				llvm_attribute_add_call(c, call_value, attribute_id.align, (int)info->param_index_start + 1, info->indirect.alignment);
				break;
			default:
				break;
		}
	}

}


void llvm_emit_raw_call(GenContext *c, BEValue *result_value, FunctionPrototype *prototype, LLVMTypeRef func_type, LLVMValueRef func, LLVMValueRef *args, int arg_count, int inline_flag, LLVMValueRef error_var, bool sret_return, BEValue *synthetic_return_param, bool no_return)
{
	ABIArgInfo *ret_info = prototype->ret_abi_info;
	Type *call_return_type = prototype->return_info.type;

	LLVMValueRef call_value = LLVMBuildCall2(c->builder, func_type, func, args, arg_count, "");
	if (prototype->call_abi)
	{
		LLVMSetInstructionCallConv(call_value, llvm_call_convention_from_call(prototype->call_abi));
	}
	if (no_return)
	{
		llvm_attribute_add_call(c, call_value, attribute_id.noreturn, -1, 0);
	}
	switch (inline_flag)
	{
		case -1:
			llvm_attribute_add_call(c, call_value, attribute_id.noinline, -1, 0);
			break;
		case 1:
			llvm_attribute_add_call(c, call_value, attribute_id.alwaysinline, -1, 0);
			break;
		default:
			break;
	}
	llvm_add_abi_call_attributes(c, call_value, prototype->param_count, prototype->abi_args);
	if (prototype->abi_varargs)
	{
		llvm_add_abi_call_attributes(c,
									 call_value,
									 prototype->param_vacount,
									 prototype->abi_varargs);
	}

	// 11. Process the return value.
	switch (ret_info->kind)
	{
		case ABI_ARG_EXPAND:
		case ABI_ARG_DIRECT_SPLIT_STRUCT_I32:
			UNREACHABLE_VOID
		case ABI_ARG_IGNORE:
			// 12. Basically void returns or empty structs.
			//     Here we know we don't have an optional or any return value that can be used.
			ASSERT(prototype->ret_rewrite == RET_NORMAL && "Optional should have produced a return value.");
			*result_value = (BEValue) { .type = type_void, .kind = BE_VALUE };
			return;
		case ABI_ARG_INDIRECT:
			llvm_attribute_add_call_type(c, call_value, attribute_id.sret, 1, llvm_get_type(c, ret_info->indirect.type));
			llvm_attribute_add_call(c, call_value, attribute_id.align, 1, ret_info->indirect.alignment);
			// 13. Indirect, that is passing the result through an out parameter.

			// 13a. In the case of an already present error_var, we don't need to do a load here.
			if (error_var || sret_return) break;

			// 13b. If not it will be contained in a be_value that is an address,
			//      so we don't need to do anything more.
			ASSERT(result_value->kind == BE_ADDRESS);

			break;
		case ABI_ARG_DIRECT_PAIR:
		{
			// 14. A direct pair, in this case the data is stored like { lo, hi }
			//     For example we might have { int, int, short, short, int },
			//     this then gets bitcast to { long, long }, so we recover it by loading
			//     { long, long } into memory, then performing a bitcast to { int, int, short, short, int }

			// 14a. Generate the type.
			LLVMTypeRef struct_type = llvm_get_coerce_type(c, ret_info);

			// 14b. Use the coerce method to go from the struct to the actual type
			//      by storing the { lo, hi } struct to memory, then loading it
			//      again using a bitcast.
			llvm_emit_convert_value_from_coerced(c, result_value, struct_type, call_value, call_return_type);
			break;
		}
		case ABI_ARG_EXPAND_COERCE:
		{
			// 15. Expand-coerce, this is similar to "direct pair", but looks like this:
			//     { lo, hi } set into { pad, lo, pad, hi } -> original type.

			// 15a. Create memory to hold the return type.
			// COERCE UPDATE bitcast removed, check for ways to optimize

			*result_value = llvm_emit_alloca_b(c, call_return_type, "");
			LLVMValueRef addr = llvm_value_raw(*result_value);

			// Store lower
			AlignSize align = result_value->alignment;
			llvm_store_to_ptr_raw_aligned(c, addr, llvm_emit_extract_value(c, call_value, 0), align);

			// Store upper
			(void)llvm_coerce_expand_hi_offset(c, &addr, ret_info, &align);
			llvm_store_to_ptr_raw_aligned(c, addr, llvm_emit_extract_value(c, call_value, 1), align);
			break;
		}
		case ABI_ARG_DIRECT:
			llvm_value_set(result_value, call_value, call_return_type);
			break;
		case ABI_ARG_DIRECT_COERCE_INT:
		{
			// 16. A direct coerce, this is basically "call result" bitcast return type.

			// 16a. Get the type of the return.
			LLVMTypeRef coerce = LLVMIntTypeInContext(c->context, type_size(call_return_type) * 8);

			// 16b. If we don't have any coerce type, or the actual LLVM types are the same, we're done.
			if (coerce == llvm_get_type(c, call_return_type))
			{
				// 16c. We just set as a value in be_value.
				llvm_value_set(result_value, call_value, call_return_type);
				break;
			}
			// 16c. We use a normal bitcast coerce.
			llvm_emit_convert_value_from_coerced(c, result_value, coerce, call_value, call_return_type);
			break;
		}
		case ABI_ARG_DIRECT_COERCE:
		{
			// 16. A direct coerce, this is basically "call result" bitcast return type.

			// 16a. Get the type of the return.
			LLVMTypeRef coerce = llvm_abi_type(c, ret_info->direct_coerce_type);

			// 16b. If we don't have any coerce type, or the actual LLVM types are the same, we're done.
			if (coerce == llvm_get_type(c, call_return_type))
			{
				// 16c. We just set as a value in be_value.
				llvm_value_set(result_value, call_value, call_return_type);
				break;
			}
			// 16c. We use a normal bitcast coerce.
			llvm_emit_convert_value_from_coerced(c, result_value, coerce, call_value, call_return_type);
			break;
		}
	}

	// 17. Handle optionals.
	if (sret_return)
	{
		*result_value = (BEValue) { .type = type_void, .kind = BE_VALUE };
		return;
	}
	if (prototype->ret_rewrite != RET_NORMAL)
	{
		// 17a. If we used the error var as the indirect recipient, then that will hold the error.
		//      otherwise it's whatever value in be_value.
		BEValue error_holder = *result_value;
		if (error_var)
		{
			llvm_value_set_address_abi_aligned(c, &error_holder, c->catch.fault, type_fault);
		}

		LLVMValueRef stored_error;

		if (error_var)
		{
			stored_error = c->catch.fault;
			c->catch.fault = NULL;
		}
		llvm_emit_jump_to_optional_exit(c, llvm_load_value(c, &error_holder));
		if (error_var)
		{
			c->catch.fault = stored_error;
		}


		// 17g. If void, be_value contents should be skipped.
		if (prototype->ret_rewrite != RET_OPTIONAL_VALUE)
		{
			*result_value = (BEValue) { .type = type_void, .kind = BE_VALUE };
			return;
		}

		// 17h. Assign the return param to be_value.
		*result_value = *synthetic_return_param;
	}

	switch (prototype->return_rewrite)
	{
		case RET_NORMAL:
			break;
		case PARAM_RW_VEC_TO_ARRAY:
			if (llvm_value_raw(*result_value)) llvm_emit_array_to_vector(c, result_value, type_vector_from_array(result_value->type));
			break;
		case PARAM_RW_EXPAND_ELEMENTS:
			UNREACHABLE_VOID;
	}
}

static LLVMValueRef llvm_emit_dynamic_search(GenContext *c, LLVMValueRef type_id_ptr, const char *selector)
{
	LLVMMetadataRef loc = LLVMGetCurrentDebugLocation2(c->builder);
	LLVMTypeRef type = c->dyn_find_function_type;
	LLVMValueRef func = c->dyn_find_function;
	if (!c->dyn_find_function)
	{
		LLVMTypeRef types[2] = { c->ptr_type, c->selector_type };
		type = c->dyn_find_function_type = LLVMFunctionType(c->ptr_type, types, 2, false);
		func = c->dyn_find_function = LLVMAddFunction(c->module, ".dyn_search", c->dyn_find_function_type);
		llvm_add_common_function_attributes(c, func);

		LLVMSetUnnamedAddress(func, LLVMGlobalUnnamedAddr);
		LLVMSetLinkage(func, LLVMWeakAnyLinkage);
		llvm_set_comdat(c, func);

		LLVMBasicBlockRef entry;
		LLVMBuilderRef builder = llvm_create_function_entry(c, func, &entry);

		LLVMValueRef typeid_ptr_in = LLVMGetParam(func, 0);
		LLVMValueRef selector_hash = LLVMGetParam(func, 1);

		LLVMBasicBlockRef get_dtable = llvm_basic_block_new(c, "get_dtable");
		LLVMBasicBlockRef check = llvm_basic_block_new(c, "check");
		LLVMBasicBlockRef next_parent = llvm_basic_block_new(c, "next_parent");
		LLVMBasicBlockRef missing_function = llvm_basic_block_new(c, "missing_function");
		LLVMBasicBlockRef compare = llvm_basic_block_new(c, "compare");
		LLVMBasicBlockRef match = llvm_basic_block_new(c, "match");
		LLVMBasicBlockRef no_match = llvm_basic_block_new(c, "no_match");

		LLVMBuildBr(builder, get_dtable);

		LLVMAppendExistingBasicBlock(func, get_dtable);
		LLVMPositionBuilderAtEnd(builder, get_dtable);

		LLVMValueRef typeid = LLVMBuildPhi(builder, c->ptr_type, "typeid");
		LLVMAddIncoming(typeid, &typeid_ptr_in, &entry, 1);

		LLVMValueRef dtable_ref = LLVMBuildStructGEP2(builder, c->introspect_type, typeid, INTROSPECT_INDEX_DTABLE, "dtable_ref");
		LLVMValueRef dtable_ptr_start = LLVMBuildLoad2(builder, c->ptr_type, dtable_ref, "dtable");
		LLVMSetAlignment(dtable_ptr_start, type_abi_alignment(type_voidptr));

		LLVMBuildBr(builder, check);

		// check: dtable_ptr = phi
		LLVMAppendExistingBasicBlock(func, check);
		LLVMPositionBuilderAtEnd(builder, check);
		LLVMValueRef dtable_ptr = LLVMBuildPhi(builder, c->ptr_type, "");

		// dtable_ptr == null
		LLVMValueRef cmp = LLVMBuildICmp(builder, LLVMIntEQ, dtable_ptr, LLVMConstNull(c->ptr_type), "");

		// if (cmp) goto next_parent else compare
		LLVMBuildCondBr(builder, cmp, next_parent, compare);

		LLVMAppendExistingBasicBlock(func, next_parent);
		LLVMPositionBuilderAtEnd(builder, next_parent);

		LLVMValueRef parent_ref = LLVMBuildStructGEP2(builder, c->introspect_type, typeid, INTROSPECT_INDEX_PARENTOF, "parent_ref");
		LLVMValueRef parent_ptr = LLVMBuildLoad2(builder, c->typeid_type, parent_ref, "parent");
		LLVMSetAlignment(parent_ptr, type_abi_alignment(type_voidptr));
		parent_ptr = LLVMBuildIntToPtr(builder, parent_ptr, c->ptr_type, "parent_ptr");

		LLVMValueRef cmp2 = LLVMBuildICmp(builder, LLVMIntEQ, parent_ptr, LLVMConstNull(c->ptr_type), "");

		// if (cmp) goto missing_function else get_dtable
		LLVMAddIncoming(typeid, &parent_ptr, &next_parent, 1);
		LLVMBuildCondBr(builder, cmp2, missing_function, get_dtable);

		// missing_function: return null
		LLVMAppendExistingBasicBlock(func, missing_function);
		LLVMPositionBuilderAtEnd(builder, missing_function);

		LLVMBuildRet(builder, LLVMConstNull(c->ptr_type));

		// hash = dtable_ptr.selector_hash
		LLVMAppendExistingBasicBlock(func, compare);
		LLVMPositionBuilderAtEnd(builder, compare);

		LLVMValueRef hash = LLVMBuildStructGEP2(builder, c->dtable_type, dtable_ptr, 2, "");
		hash = LLVMBuildLoad2(builder, c->selector_type, hash, "");
		LLVMSetAlignment(hash, llvm_abi_alignment(c, c->selector_type));

		// hash == selector_hash
		cmp = LLVMBuildICmp(builder, LLVMIntEQ, hash, selector_hash, "");

		// if (cmp) goto match else no_match
		LLVMBuildCondBr(builder, cmp, match, no_match);

		// match: function_ptr = dtable_ptr.function_ptr
		LLVMAppendExistingBasicBlock(func, match);
		LLVMPositionBuilderAtEnd(builder, match);

		// Offset = 0
		LLVMValueRef function_ptr = LLVMBuildLoad2(builder, c->ptr_type, dtable_ptr, "");
		LLVMSetAlignment(function_ptr, llvm_abi_alignment(c, c->ptr_type));
		LLVMBuildRet(builder, function_ptr);

		// no match: next = dtable_ptr.next
		LLVMAppendExistingBasicBlock(func, no_match);
		LLVMPositionBuilderAtEnd(builder, no_match);
		LLVMValueRef next = LLVMBuildStructGEP2(builder, c->dtable_type, dtable_ptr, 1, "");
		next = LLVMBuildLoad2(builder, c->ptr_type, next, "");
		LLVMSetAlignment(next, llvm_abi_alignment(c, c->ptr_type));

		// goto check
		LLVMBuildBr(builder, check);

		llvm_set_phi(dtable_ptr, dtable_ptr_start, get_dtable, next, no_match);
		LLVMDisposeBuilder(builder);
	}
	// Insert cache.
	BEValue cache_fn_ptr = llvm_emit_alloca_b(c, type_voidptr, ".inlinecache");
	BEValue cache_type_id_ptr = llvm_emit_alloca_b(c, type_voidptr, ".cachedtype");
	LLVMBasicBlockRef current_block = LLVMGetInsertBlock(c->builder);
	LLVMValueRef next_after_alloca = LLVMGetNextInstruction(c->alloca_point);
	if (next_after_alloca)
	{
		LLVMPositionBuilderBefore(c->builder, next_after_alloca);
	}
	else
	{
		LLVMPositionBuilderAtEnd(c->builder, LLVMGetInstructionParent(c->alloca_point));
	}
	llvm_store_zero(c, &cache_type_id_ptr);
	LLVMPositionBuilderAtEnd(c->builder, current_block);
	LLVMSetCurrentDebugLocation2(c->builder, loc);
	LLVMBasicBlockRef cache_miss = llvm_basic_block_new(c, "cache_miss");
	LLVMBasicBlockRef cache_hit = llvm_basic_block_new(c, "cache_hit");
	LLVMBasicBlockRef exit = llvm_basic_block_new(c, "");
	LLVMValueRef cached_type_id = llvm_load_value(c, &cache_type_id_ptr);
	LLVMValueRef compare = LLVMBuildICmp(c->builder, LLVMIntEQ, type_id_ptr, cached_type_id, "");
	llvm_emit_cond_br_raw(c, compare, cache_hit, cache_miss);
	llvm_emit_block(c, cache_miss);
	LLVMValueRef params[2] = { type_id_ptr, llvm_get_selector_hash(c, selector) };
	LLVMValueRef call = LLVMBuildCall2(c->builder, type, func, params, 2, "");
	// Store in cache.
	llvm_store_raw(c, &cache_fn_ptr, call);
	llvm_store_raw(c, &cache_type_id_ptr, type_id_ptr);
	llvm_emit_br(c, exit);
	llvm_emit_block(c, cache_hit);
	LLVMValueRef cached_val = llvm_load_value(c, &cache_fn_ptr);
	llvm_emit_br(c, exit);
	llvm_emit_block(c, exit);
	LLVMValueRef phi = LLVMBuildPhi(c->builder, c->ptr_type, "fn_phi");
	llvm_set_phi(phi, cached_val, cache_hit, call, cache_miss);
	return phi;
}

/**
 * We assume all optionals are already folded for the arguments.
 */
INLINE void llvm_emit_call_invocation(GenContext *c, BEValue *result_value,
                                      BEValue *target,
                                      SourceLocId loc,
                                      FunctionPrototype *prototype,
									  BEValue *values,
                                      int inline_flag,
                                      bool no_return,
                                      LLVMValueRef func,
                                      LLVMTypeRef func_type,
                                      Expr **vaargs)
{
	LLVMValueRef arg_values[512];
	int arg_count = 0;
	ABIArgInfo **abi_args = prototype->abi_args;
	int param_count = prototype->param_count;
	FunctionPrototype copy;
	if (prototype->raw_variadic)
	{
		if (vaargs)
		{
			copy = *prototype;
			copy.is_resolved = false;
			copy.ret_abi_info = NULL;
			copy.abi_args = NULL;
			c_abi_func_create(prototype->raw_type->function.signature, &copy, vaargs);
			prototype = &copy;
			LLVMTypeRef *params_type = NULL;
			llvm_update_prototype_abi(c, prototype, &params_type);
		}
	}
	ABIArgInfo *ret_info = prototype->ret_abi_info;
	Type *call_return_type = prototype->return_info.type;

	// 5. In the case of an optional, the error is replacing the regular return abi.
	LLVMValueRef error_var = NULL;

	*result_value = (BEValue){ .kind = BE_VALUE, .value = NULL };
	// 6. Generate data for the return value.
	bool sret_return = false;
	switch (ret_info->kind)
	{
		case ABI_ARG_INDIRECT:
			// 6a. We can use the stored error var if there is no redirect.
			if (prototype->ret_rewrite != RET_NORMAL && c->catch.fault && !ret_info->attributes.realign)
			{
				error_var = c->catch.fault;
				arg_values[arg_count++] = error_var;
				break;
			}
			// 6b. Return true is indirect, in this case we allocate a local, using the desired alignment on the caller side.
			ASSERT(ret_info->attributes.realign || ret_info->indirect.alignment == type_abi_alignment(call_return_type));
			AlignSize alignment = ret_info->indirect.alignment;
			// If we have a target, then use it.
			if (target && alignment <= target->alignment)
			{
				ASSERT(llvm_value_is_addr(target));
				arg_values[arg_count++] = llvm_value_raw(*target);
				llvm_store_no_fault(c, target);
				sret_return = true;
				break;
			}
			*result_value = llvm_emit_alloca_b_realign(c, call_return_type, alignment, "sretparam");

			// 6c. Add the pointer to the list of arguments.
			arg_values[arg_count++] = llvm_value_raw(*result_value);
			break;
		case ABI_ARG_EXPAND:
		case ABI_ARG_DIRECT_SPLIT_STRUCT_I32:
			UNREACHABLE_VOID
		case ABI_ARG_DIRECT_PAIR:
		case ABI_ARG_IGNORE:
		case ABI_ARG_DIRECT_COERCE_INT:
		case ABI_ARG_DIRECT_COERCE:
		case ABI_ARG_DIRECT:
		case ABI_ARG_EXPAND_COERCE:
			break;
	}


	// 7. We might have an optional indirect return and a normal return.
	//    In this case we need to add it by hand.
	BEValue synthetic_return_param = { 0 };
	int start = 0;
	if (prototype->ret_rewrite == RET_OPTIONAL_VALUE)
	{
		// 7b. Create the address to hold the return.
		Type *actual_return_type_ptr = abi_args[0]->original_type;
		Type *actual_return_type = actual_return_type_ptr->pointer;
		BEValue retparam = llvm_emit_alloca_b(c, actual_return_type, "retparam");
		llvm_value_set(&synthetic_return_param, llvm_value_raw(retparam), actual_return_type_ptr);
		// 7c. Emit it as a parameter as a pointer (will implicitly add it to the value list)
		llvm_emit_parameter(c, arg_values, &arg_count, abi_args[0], &synthetic_return_param);
		// 7d. Update the be_value to actually be an address.
		llvm_value_set_address_abi_aligned(c, &synthetic_return_param, llvm_value_raw(synthetic_return_param), actual_return_type);
		start = 1;
	}

	// 8. Add all other arguments.
	int value_count = 0;
	for (int i = start; i < param_count; i++)
	{
		// 8a. Evaluate the expression.
		ABIArgInfo *info = abi_args[i];

		// 8b. Emit the parameter according to ABI rules.
		BEValue value_copy = values[value_count++];
		llvm_emit_parameter(c, arg_values, &arg_count, info, &value_copy);
		if (info->rewrite == PARAM_RW_EXPAND_ELEMENTS)
		{
			ASSERT(info->kind == ABI_ARG_DIRECT && abi_args[i + 1]->kind == ABI_ARG_DIRECT);
			i++;
		}
	}

	// 9. Typed vaargs

	if (prototype->raw_variadic)
	{
		int vararg_count = vec_size(vaargs);
		if (prototype->abi_varargs)
		{
			// 9. Emit vaargs.
			int index = 0;
			ABIArgInfo **abi_varargs = prototype->abi_varargs;
			for (int i = 0; i < vararg_count; i++)
			{
				ABIArgInfo *info = abi_varargs[index];
				BEValue value_copy = values[i + value_count];
				llvm_emit_parameter(c, arg_values, &arg_count, info, &value_copy);
				index++;
			}
		}
		else
		{
			// 9. Emit vaargs.
			for (int i = 0; i < vararg_count; i++)
			{
				REMINDER("Varargs should be expanded correctly");
				arg_values[arg_count++] = llvm_load_value_store(c, &values[i + value_count]);
			}
		}
	}


	// 10. Create the actual call (remember to emit a loc, because we might have shifted loc emitting the params)
	EMIT_SPAN(c, loc);

	llvm_emit_raw_call(c, result_value, prototype, func_type, func, arg_values, arg_count, inline_flag, error_var, sret_return, &synthetic_return_param, no_return);

	// 17i. The simple case here is where there is a normal return.
	//      In this case be_value already holds the result
}

INLINE void llvm_emit_varargs_expr(GenContext *c, BEValue *value_ref, Expr **varargs, Type *param)
{
	BEValue inner_temp;
	// 9b. Otherwise, we also need to allocate memory for the arguments:
	Type *pointee_type = param->array.base;
	int elements = vec_size(varargs);
	Type *array = type_get_array(pointee_type, elements);
	BEValue array_ref = llvm_emit_alloca_b(c, array, varargslots_name);
	FOREACH_IDX(foreach_index, Expr *, val, varargs)
	{
		if (!llvm_emit_folded_in_block(c, &inner_temp, val)) RETURN_EMPTY_BLOCK(value_ref);
		BEValue slot = llvm_emit_array_gep(c, &array_ref, foreach_index);
		llvm_store(c, &slot, &inner_temp);
	}
	llvm_value_aggregate_two(c, value_ref, param, llvm_value_raw(array_ref), llvm_const_size(c, elements));
}

INLINE void llvm_emit_vasplat_expr(GenContext *c, BEValue *value_ref, Expr *vasplat, Type *param)
{
	if (!llvm_emit_folded_in_block(c, value_ref, vasplat)) RETURN_EMPTY_BLOCK(value_ref);
	Type *type = value_ref->type;
	switch (type->type_kind)
	{
		case TYPE_ARRAY:
			llvm_value_addr(c, value_ref);
			llvm_value_bitcast(c, value_ref, type->array.base);
			llvm_value_aggregate_two(c, value_ref, param, llvm_value_raw(*value_ref), llvm_const_size(c, type->array.len));
			return;
		case TYPE_POINTER:
			// Load the pointer
			llvm_value_rvalue(c, value_ref);
			llvm_value_aggregate_two(c, value_ref, param, llvm_value_raw(*value_ref), llvm_const_size(c, type->pointer->array.len));
			return;
		case TYPE_SLICE:
			return;
		default:
			UNREACHABLE_VOID
	}

}

static void llvm_emit_argument_snapshot(GenContext *c, BEValue *value, Expr *arg)
{
	if (value->kind != BE_ADDRESS) return;
	if (!type_is_abi_aggregate(arg->type))
	{
		llvm_value_rvalue(c, value);
		return;
	}
	BEValue loc = llvm_emit_alloca_b(c, arg->type, ".temp");
	llvm_store(c, &loc, value);
	*value = loc;
}

static void llvm_emit_call_expr(GenContext *c, BEValue *result_value, Expr *expr, BEValue *target)
{
	if (expr->call_expr.is_builtin)
	{
		llvm_emit_builtin_call(c, result_value, expr);
		return;
	}
	LLVMTypeRef func_type;
	LLVMValueRef func;

	BEValue values[256];
	Expr **args = expr->call_expr.arguments;
	int arg_count = vec_size(args);
	bool always_inline = false;
	FunctionPrototype *prototype;

	if (!expr->call_expr.is_func_ref)
	{
		// Call through a pointer.
		Expr *function = exprptr(expr->call_expr.function);

		// 1a. Find the pointee type for the function pointer:
		ASSERT(type_flatten(function->type)->type_kind == TYPE_FUNC_PTR);
		Type *type = type_flatten(function->type)->pointer;

		// 1b. Find the type signature using the underlying pointer.
		prototype = type_get_resolved_prototype(type);

		// 1c. Evaluate the pointer expression.
		BEValue func_value;
		llvm_emit_expr(c, &func_value, function);
		RETURN_ON_EMPTY_BLOCK(result_value);

		// 1d. Load it as a value
		func = llvm_load_value_store(c, &func_value);

		if (safe_mode_enabled())
		{
			LLVMValueRef check = LLVMBuildICmp(c->builder, LLVMIntEQ, func, LLVMConstNull(c->ptr_type), "checknull");
			scratch_buffer_clear();
			loc_to_scratch(function->loc);
			llvm_emit_panic_on_true(c, check, PANIC_FN_NULL_FUNCTION, function->loc, scratch_buffer_to_string(), NULL, NULL);
		}

		// 1e. Calculate the function type
		func_type = llvm_get_type(c, type);
	}
	else
	{
		// 2a. Get the function declaration
		Decl *function_decl = declptr(expr->call_expr.func_ref);
		always_inline = function_decl->func_decl.attr_inline;
		// 2b. Set signature, function and function type
		prototype = type_get_resolved_prototype(function_decl->type);
		// Dynamic dispatch looks up the function below.
		func = expr->call_expr.is_dynamic_dispatch ? NULL : llvm_get_ref(c, function_decl);
		ASSERT(func || expr->call_expr.is_dynamic_dispatch);
		func_type = llvm_get_type(c, function_decl->type);
	}
	int inline_flag = 0;
	bool no_return = expr->call_expr.no_return;
	if (expr->call_expr.attr_force_noinline)
	{
		inline_flag = -1;
	}
	else
	{
		inline_flag = expr->call_expr.attr_force_inline || always_inline ? 1 : 0;
	}

	Expr *vararg_splat = NULL;
	Expr **varargs = NULL;
	if (expr->call_expr.va_is_splat)
	{
		vararg_splat = expr->call_expr.vasplat;
	}
	else
	{
		varargs = expr->call_expr.varargs;
	}

	Signature *sig = prototype->raw_type->function.signature;
	bool varargs_pure = expr_is_pure(vararg_splat);
	FOREACH(Expr *, vararg, varargs)
	{
		if (!expr_is_pure(vararg)) varargs_pure = false;
	}
	bool is_pure_after[256];
	bool is_pure = varargs_pure || !prototype->raw_variadic;
	for (int i = arg_count - 1; i >= 0; i--)
	{
		is_pure_after[i] = is_pure;
		if (is_pure && !(args[i] ? expr_is_pure(args[i]) : varargs_pure)) is_pure = false;
	}
	for (int i = 0; i < arg_count; i++)
	{
		BEValue *value_ref = &values[i];
		Expr *arg = args[i];
		if (arg)
		{
			if (!llvm_emit_folded_in_block(c, value_ref, arg)) RETURN_EMPTY_BLOCK(result_value);
			if (!is_pure_after[i]) llvm_emit_argument_snapshot(c, value_ref, arg);
			continue;
		}
		Decl *decl = sig->params[i];
		Type *param = decl->type;
		if (vararg_splat)
		{
			llvm_emit_vasplat_expr(c, value_ref, vararg_splat, param);
			RETURN_ON_EMPTY_BLOCK(result_value);
			continue;
		}
		if (varargs)
		{
			llvm_emit_varargs_expr(c, value_ref, varargs, param);
			RETURN_ON_EMPTY_BLOCK(result_value);
			continue;
		}
		// Just set the size to zero.
		llvm_value_set(value_ref, llvm_get_zero(c, param), param);
	}
	// Emit raw varargs
	if (prototype->raw_variadic && varargs)
	{
		int last_impure = -1;
		FOREACH_IDX(j, Expr *, vararg, varargs)
		{
			if (!expr_is_pure(vararg)) last_impure = j;
		}
		FOREACH_IDX(i, Expr *, vararg, varargs)
		{
			BEValue *value_ref = &values[arg_count + i];
			if (!llvm_emit_folded_in_block(c, value_ref, vararg)) RETURN_EMPTY_BLOCK(result_value);
			if (i < last_impure) llvm_emit_argument_snapshot(c, value_ref, vararg);
		}
	}

	if (safe_mode_enabled())
	{
		llvm_emit_call_contracts(c, expr);
	}

	if (!llvm_get_current_block_if_in_use(c))
	{
		llvm_value_set(result_value, NULL, type_void);
		return;
	}
	// 1. Dynamic dispatch.
	if (expr->call_expr.is_dynamic_dispatch)
	{
		ASSERT(arg_count);
		BEValue result = values[0];
		BEValue typeid = result;
		llvm_emit_type_from_any(c, &typeid);
		llvm_value_rvalue(c, &typeid);
		llvm_emit_any_pointer(c, &result, &result);
		LLVMValueRef introspect = LLVMBuildIntToPtr(c->builder, llvm_value_raw(typeid), c->ptr_type, "");

		LLVMBasicBlockRef missing_function = llvm_basic_block_new(c, "missing_function");
		LLVMBasicBlockRef match = llvm_basic_block_new(c, "match");

		Decl *dyn_fn = declptr(expr->call_expr.func_ref);
		prototype = type_get_resolved_prototype(dyn_fn->type);
		func_type = llvm_get_type(c, dyn_fn->type);
		func = llvm_emit_dynamic_search(c, introspect, dyn_fn->name);
		LLVMValueRef cmp = LLVMBuildICmp(c->builder, LLVMIntEQ, func, LLVMConstNull(c->ptr_type), "");
		llvm_emit_cond_br_raw(c, cmp, missing_function, match);
		llvm_emit_block(c, missing_function);
		llvm_emit_panic(c, PANIC_FN_NO_METHOD, expr->loc, &dyn_fn->name, NULL);
		llvm_emit_block(c, match);
		EMIT_EXPR_LOC(c, expr);
		values[0] = result;

	}

	llvm_emit_call_invocation(c, result_value, target, expr->loc, prototype, values, inline_flag, no_return, func, func_type,
							  varargs);
}




static inline void llvm_emit_expression_list_expr(GenContext *c, BEValue *be_value, Expr *expr)
{
	Expr **list = expr->expression_list;
	int count = vec_size(list);
	assert(count);
	int last = count - 1;
	for (int i = 0; i < last; i++)
	{
		llvm_emit_ignored_expr(c, list[i]);
		RETURN_ON_EMPTY_BLOCK(be_value);
	}
	llvm_emit_expr(c, be_value, list[last]);
}

static inline void llvm_emit_return_block(GenContext *c, BEValue *be_value, Type *type, AstId current, BlockExit **block_exit)
{
	Type *type_lowered = type_lowering(type);

	// First case - an empty block
	if (!current)
	{
		llvm_value_set(be_value, llvm_get_undef(c, type_lowered), type_lowered);
		return;
	}

	Ast *value = ast_next(&current);

	// Just a return statement, in this case we can just do the expression.
	if (value->ast_kind == AST_BLOCK_EXIT_STMT && !value->return_stmt.cleanup && !value->return_stmt.cleanup_fail)
	{
		Expr *expr = value->return_stmt.expr;
		if (!expr)
		{
			llvm_value_set(be_value, NULL, type_void);
			return;
		}
		// We can only do this if there is no potential optional
		if (!type_is_optional(type))
		{
			llvm_emit_expr(c, be_value, expr);
			return;
		}
	}

	LLVMValueRef old_ret_out = c->return_out;
	LLVMValueRef error_out = c->catch.fault;
	LLVMBasicBlockRef error_block = c->catch.block;
	LLVMBasicBlockRef expr_block = llvm_basic_block_new(c, "expr_block.exit");
	LLVMBasicBlockRef cleanup_error_block = error_block;
	BlockExit exit = {
			.block_return_exit = expr_block,
			.block_optional_exit = cleanup_error_block,
			.block_error_var = error_out,
			.block_return_out = NULL,
	};

	*block_exit= &exit;

	if (type_lowered != type_void)
	{
		exit.block_return_out = llvm_value_raw(llvm_emit_alloca_b(c, type_lowered, "blockret"));
	}
	c->catch.fault = NULL;
	c->catch.block = NULL;

	// Process all but the last statement.
	while (value->next)
	{
		llvm_emit_stmt(c, value);
		value = ast_next(&current);
	}

	do
	{
		// Do we have more than one exit?
		// Then follow the normal path.
		if (!llvm_basic_block_is_unused(expr_block)) break;

		// Do we have a void function? That's the only
		// possible case if the last statement isn't return.
		if (value->ast_kind != AST_BLOCK_EXIT_STMT) break;

		// Defers? In that case we also use the default behaviour.
		// We might optimize this later.
		if (value->return_stmt.cleanup || value->return_stmt.cleanup_fail) break;

		Expr *ret_expr = value->return_stmt.expr;

		// If this is a void return, we can just skip here!
		if (!ret_expr)
		{
			llvm_value_set(be_value, NULL, type_void);
			goto DONE;
		}

		// return foo() where foo() is a void!
		if (type_lowering(ret_expr->type) == type_void) break;

		LLVMInstructionEraseFromParent(exit.block_return_out);

		// Restore
		c->return_out = old_ret_out;
		c->catch.block = error_block;
		c->catch.fault = error_out;

		// Output directly to a value
		llvm_emit_expr(c, be_value, ret_expr);
		return;

	} while (0);

	bool has_current_block = llvm_get_current_block_if_in_use(c) != NULL;
	if (has_current_block)
	{
		// Emit the last statement
		llvm_emit_stmt(c, value);
	}

	// In the case of a void with no return, then this may be true.
	if (llvm_basic_block_is_unused(expr_block))
	{
		// Skip the expr block.
		llvm_value_set(be_value, llvm_get_undef(c, type_lowered), type_lowered);
		goto DONE;
	}

	if (has_current_block)
	{
		llvm_emit_br(c, expr_block);
	}

	// Emit the exit block.
	llvm_emit_block(c, expr_block);

	if (exit.block_return_out)
	{
		llvm_value_set_address_abi_aligned(c, be_value, exit.block_return_out, type_lowered);
	}
	else
	{
		llvm_value_set(be_value, NULL, type_void);
	}

DONE:

	c->return_out = old_ret_out;
	c->catch.block = error_block;
	c->catch.fault = error_out; // NOLINT

}

static inline void llvm_emit_macro_block(GenContext *c, BEValue *be_value, Expr *expr)
{
	DebugScope *old_inline_location = c->debug.block_stack;
	DebugScope updated_val;
	DebugScope *inline_location = old_inline_location;
	Decl *macro = expr->macro_block.macro;
	if (llvm_use_debug(c) && macro)
	{
		SourceLocId span = expr->loc;
		LLVMMetadataRef macro_def = llvm_debug_create_macro(c, macro, expr);
		LLVMMetadataRef loc = llvm_create_debug_location(c, span);

		updated_val = (DebugScope) { .lexical_block = macro_def, .inline_loc = loc, .outline_loc = old_inline_location };
		inline_location = &updated_val;
	}
	int index = 0;
	FOREACH(Decl *, val, expr->macro_block.arguments)
	{
		ASSERT_SPAN(val, val->decl_kind == DECL_VAR);
		if (val->var.kind == VARDECL_LOCAL)
		{
			llvm_emit_local_decl(c, val, be_value);
			continue;
		}
		if (val->var.no_init && val->var.defaulted) continue;
		// In case we have a constant, we never do an emit. The value is already folded.
		switch (val->var.kind)
		{
			case VARDECL_CONST:
			case VARDECL_GLOBAL:
			case VARDECL_LOCAL:
			case VARDECL_MEMBER:
			case VARDECL_LOCAL_CT:
			case VARDECL_LOCAL_CT_TYPE:
			case VARDECL_UNWRAPPED:
			case VARDECL_REWRAPPED:
			case VARDECL_ERASE:
			case VARDECL_BITMEMBER:
				UNREACHABLE_VOID
			case VARDECL_PARAM_CT:
			case VARDECL_PARAM_CT_TYPE:
			case VARDECL_PARAM_EXPR:
				continue;
			case VARDECL_PARAM:
				break;
		}

		Expr *init_expr = val->var.init_expr;
		BEValue value;
		c->debug.block_stack = old_inline_location;
		llvm_emit_expr(c, &value, init_expr);
		if (!c->current_block) goto EARLY_EXIT;
		if (!val->alignment) val->alignment = type_abi_alignment(val->type);
		if (llvm_value_is_addr(&value) || val->var.is_written || val->var.is_addr || llvm_use_accurate_debug_info(c))
		{
			c->debug.block_stack = inline_location;
			llvm_emit_and_set_decl_alloca(c, val);
			if (llvm_use_accurate_debug_info(c)) llvm_emit_debug_parameter(c, val, index++, updated_val.lexical_block);
			llvm_store_decl(c, val, &value);
			continue;
		}
		val->is_value = true;
		llvm_value_fold_pair(c, &value);
		val->backend_value = llvm_value_raw(value);
	}

	c->debug.block_stack = inline_location;
	llvm_emit_return_block(c, be_value, expr->type, expr->macro_block.first_stmt, expr->macro_block.block_exit);
	bool is_unreachable = expr->macro_block.is_noreturn && c->current_block;
	if (is_unreachable)
	{
		llvm_emit_unreachable(c);
	}
EARLY_EXIT:
	if (!c->current_block)
	{
		llvm_emit_block(c, llvm_basic_block_new(c, "after_macro"));
		llvm_value_set(be_value, LLVMGetPoison(llvm_get_type(c, expr->type)), expr->type);
	}
	c->debug.block_stack = old_inline_location;
}


LLVMValueRef llvm_emit_call_intrinsic(GenContext *c, unsigned intrinsic, LLVMTypeRef *types, int type_count,
									  LLVMValueRef *values, int arg_count)
{
	LLVMValueRef decl = LLVMGetIntrinsicDeclaration(c->module, intrinsic, types, type_count);
	LLVMTypeRef type = LLVMGlobalGetValueType(decl);
	return LLVMBuildCall2(c->builder, type, decl, values, arg_count, "");
}

static inline void llvm_emit_optional(GenContext *c, BEValue *be_value, Expr *expr)
{
	Expr *fail = expr->inner_expr;
	// If there is an error value, assign to it.
	if (c->catch.fault)
	{
		ASSERT(c->catch.fault);
		llvm_emit_expr(c, be_value, fail);
		RETURN_ON_EMPTY_BLOCK(be_value);
		llvm_store_to_ptr(c, c->catch.fault, be_value);
	}
	// Branch to the catch
	llvm_emit_br(c, c->catch.block);
	// Create an empty block
	LLVMBasicBlockRef ignored_block = llvm_basic_block_new(c, "postfailed");
	llvm_emit_block(c, ignored_block);

	// Finally we need to replace the result with something undefined here.
	// It will be optimized away.
	Type *type = type_lowering(expr->type);
	if (type == type_void)
	{
		llvm_value_set(be_value, NULL, type_void);
		return;
	}
	llvm_value_set(be_value, llvm_get_undef(c, type), type);
}

static inline LLVMValueRef llvm_update_vector(GenContext *c, LLVMValueRef vector, LLVMValueRef value, ArrayIndex index)
{
	return LLVMBuildInsertElement(c->builder, vector, value, llvm_const_size(c, (uint64_t)index), "");
}

static inline void llvm_emit_vector_initializer_list(GenContext *c, BEValue *value, Expr *expr)
{
	Type *type = type_lowering(expr->type);

	LLVMTypeRef llvm_type = llvm_get_type(c, type);

	BEValue val;
	LLVMValueRef vec_value;

	if (expr->expr_kind == EXPR_INITIALIZER_LIST)
	{
		vec_value = llvm_get_undef_raw(llvm_type);
		Expr **elements = expr->initializer_list;

		// Now walk through the elements.
		FOREACH_IDX(i, Expr *, element, elements)
		{
			llvm_emit_expr(c, &val, element);
			RETURN_ON_EMPTY_BLOCK(value);
			vec_value = llvm_update_vector(c, vec_value, llvm_load_value_store(c, &val), (ArrayIndex)i);
		}
	}
	else
	{
		Expr **elements = expr->designated_init.list;
		Expr *splat = expr->designated_init.splat;
		if (splat)
		{
			BEValue splat_val;
			if (!llvm_emit_rvalue_in_block(c, &splat_val, splat)) RETURN_ON_EMPTY_BLOCK(value);
			vec_value = llvm_value_raw(splat_val);
		}
		else
		{
			vec_value = llvm_get_zero_raw(llvm_type);
		}

		FOREACH(Expr *, designator, elements)
		{
			ASSERT(vec_size(designator->designator_expr.path) == 1);
			DesignatorElement *element = designator->designator_expr.path[0];
			llvm_emit_expr(c, &val, designator->designator_expr.value);
			RETURN_ON_EMPTY_BLOCK(value);
			LLVMValueRef value_ref = llvm_load_value_store(c, &val);
			switch (element->kind)
			{
				case DESIGNATOR_ARRAY:
				{
					vec_value = llvm_update_vector(c, vec_value, value_ref, element->index); // NOLINT(readability-suspicious-call-argument)
					break;
				}
				case DESIGNATOR_RANGE:
					for (ArrayIndex idx = element->index; idx <= element->index_end; idx++)
					{
						vec_value = llvm_update_vector(c, vec_value, value_ref, idx); // NOLINT(readability-suspicious-call-argument)
					}
					break;
				case DESIGNATOR_FIELD:
				default:
					UNREACHABLE_VOID
			}
		}
	}
	llvm_value_set(value, vec_value, type);
}

static inline void llvm_emit_initializer_list_expr(GenContext *c, BEValue *value, Expr *expr)
{
	Type *type = type_lowering(expr->type);
	if (type_flat_is_vector(type))
	{
		llvm_emit_vector_initializer_list(c, value, expr);
		return;
	}
	ASSERT(!IS_OPTIONAL(expr) || c->catch.block);
	*value = llvm_emit_alloca_b(c, type, "literal");
	llvm_emit_initialize_reference(c, value, expr);
}

static void llvm_emit_macro_body_expansion(GenContext *c, BEValue *value, Expr *body_expr)
{
	Decl **declarations = body_expr->body_expansion_expr.declarations;
	Expr **values = body_expr->body_expansion_expr.values;

	DEBUG_PUSH_LEXICAL_SCOPE(c, body_expr->loc);

	DebugScope *old_inline_loc = c->debug.block_stack;
	DebugScope *outline = llvm_use_debug(c) ? old_inline_loc->outline_loc : NULL;
	c->debug.block_stack = outline;

	// Create backend refs on demand.
	FOREACH_IDX(i, Decl *, decl, declarations)
	{
		if (!values[i]) continue;
		if (!decl->backend_ref) llvm_emit_local_var_alloca(c, decl);
	}

	c->debug.block_stack = old_inline_loc;

	// Set the values
	FOREACH_IDX(j, Expr *, expr, values)
	{
		if (!expr) continue;
		llvm_emit_expr(c, value, expr);
		RETURN_ON_EMPTY_BLOCK(value);
		llvm_store_to_ptr_aligned(c, declarations[j]->backend_ref, value, declarations[j]->alignment);
	}

	c->debug.block_stack = outline;
	AstId body = body_expr->body_expansion_expr.first_stmt;
	if (body) llvm_emit_stmt(c, astptr(body));

	c->debug.block_stack = old_inline_loc;

	DEBUG_POP_LEXICAL_SCOPE(c);
}

static inline void llvm_emit_try_unwrap(GenContext *c, BEValue *value, Expr *expr)
{
	if (!expr->try_expr.optional)
	{
		LLVMValueRef fail_ref = decl_optional_ref(c, expr->try_expr.decl);
		LLVMValueRef errv = llvm_load(c, llvm_get_type(c, type_fault), fail_ref, type_abi_alignment(type_fault), "load.err");
		LLVMValueRef result = LLVMBuildICmp(c->builder, LLVMIntEQ, errv, llvm_get_zero(c, type_fault), "result");
		llvm_value_set(value, result, type_bool);
		return;
	}
	BEValue addr;
	if (expr->try_expr.assign_existing)
	{
		Expr *lhs = expr->try_expr.lhs;
		if (lhs)
		{
			llvm_emit_expr(c, &addr, lhs);
			RETURN_ON_EMPTY_BLOCK(value);
		}
		else
		{
			llvm_emit_try_assign_try_catch(c, true, value, NULL, NULL, expr->try_expr.optional);
			return;
		}
	}
	else
	{
		llvm_emit_local_decl(c, expr->try_expr.decl, &addr);
		llvm_value_set_decl_address(c, &addr, expr->try_expr.decl);
	}
	ASSERT(llvm_value_is_addr(&addr));
	llvm_emit_try_assign_try_catch(c, true, value, &addr, NULL, expr->try_expr.optional);
}

void llvm_emit_catch_unwrap(GenContext *c, BEValue *value, Expr *expr)
{
	BEValue addr;
	if (expr->catch_expr.decl)
	{
		llvm_emit_local_decl(c, expr->catch_expr.decl, &addr);
		llvm_value_set_decl_address(c, &addr, expr->catch_expr.decl);
	}
	else
	{
		addr = llvm_emit_alloca_b(c, type_fault, "temp_err");
	}

	LLVMBasicBlockRef catch_block = llvm_basic_block_new(c, "end_block");

	PUSH_CATCH_VAR_BLOCK(llvm_value_raw(addr), catch_block);

	FOREACH(Expr *, e, expr->catch_expr.exprs)
	{
		BEValue val;
		LLVMBasicBlockRef block = llvm_basic_block_new(c, "testblock");
		if (c->current_block) llvm_emit_br(c, block);
		llvm_emit_block(c, block);
		llvm_emit_folded_in_block(c, &val, e);
	}

	POP_CATCH();

	if (c->current_block)
	{
		llvm_store_raw(c, &addr, llvm_get_zero(c, type_fault));
		llvm_emit_br(c, catch_block);
	}
	llvm_emit_block(c, catch_block);
	llvm_value_rvalue(c, &addr);
	llvm_value_set(value, llvm_value_raw(addr), type_fault);
}

static inline LLVMValueRef llvm_load_introspect(GenContext *c, LLVMValueRef ref, AlignSize align, IntrospectIndex index, const char *name, LLVMTypeRef type)
{
	AlignSize alignment;
	LLVMValueRef parent = llvm_emit_struct_gep_raw(c, ref, c->introspect_type, index, align, &alignment);
	return llvm_load(c, type, parent, alignment, name);
}
static inline void llvm_emit_typeid_info(GenContext *c, BEValue *value, Expr *expr)
{
	if (!llvm_emit_rvalue_id_in_block(c, value, expr->typeid_info_expr.parent)) RETURN_ON_EMPTY_BLOCK(value);

	LLVMValueRef kind = NULL;
	LLVMValueRef ref = LLVMBuildIntToPtr(c->builder, llvm_value_raw(*value), c->ptr_type, "introspect*");
	AlignSize align = llvm_abi_alignment(c, c->introspect_type);
	AlignSize alignment;
	TypeIdInfoKind info_kind = expr->typeid_info_expr.kind;
	if (info_kind == TYPEID_INFO_PARENTOF)
	{
		LLVMValueRef parent_value = llvm_load_introspect(c, ref, align, INTROSPECT_INDEX_PARENTOF, "typeid.parent", c->typeid_type);
		LLVMValueRef is_zero = LLVMBuildICmp(c->builder, LLVMIntEQ, parent_value, LLVMConstNull(c->typeid_type), "");
		parent_value = LLVMBuildSelect(c->builder, is_zero, llvm_get_typeid(c, type_void), parent_value, "");
		llvm_value_set(value, parent_value, expr->type);
		return;
	}
	bool safe_mode = safe_mode_enabled();
	if (safe_mode || info_kind == TYPEID_INFO_KIND)
	{
		kind = llvm_load_introspect(c, ref, align, INTROSPECT_INDEX_KIND, "typeid.kind", c->byte_type);
	}
	switch (info_kind)
	{
		case TYPEID_INFO_KIND:
			llvm_value_set(value, kind, expr->type);
			return;
		case TYPEID_INFO_INNER:
			if (safe_mode)
			{
				BEValue check;
				LLVMBasicBlockRef exit = llvm_basic_block_new(c, "check_type_ok");
				IntrospectType checks[9] = {
					INTROSPECT_TYPE_ARRAY, INTROSPECT_TYPE_POINTER,
					INTROSPECT_TYPE_VECTOR, INTROSPECT_TYPE_ENUM,
					INTROSPECT_TYPE_SLICE, INTROSPECT_TYPE_DISTINCT,
					INTROSPECT_TYPE_CONSTSET, INTROSPECT_TYPE_BITSTRUCT,
					INTROSPECT_TYPE_OPTIONAL,
				};
				for (int i = 0; i < 9; i++)
				{
					llvm_emit_int_comp_raw(c,
										   &check,
										   type_char,
										   type_char,
										   kind,
										   llvm_const_int(c, type_char, checks[i]),
										   BINARYOP_EQ);
					LLVMBasicBlockRef next = llvm_basic_block_new(c, "check_next");
					llvm_emit_cond_br(c, &check, exit, next);
					llvm_emit_block(c, next);
				}
				llvm_emit_panic(c, PANIC_FN_ACCESS_INNER, expr->loc, NULL, NULL);
				llvm_emit_block(c, exit);
				EMIT_EXPR_LOC(c, expr);
			}
			{
				LLVMValueRef val = llvm_load_introspect(c, ref, align, INTROSPECT_INDEX_INNER, "typeid.inner", c->typeid_type);
				llvm_value_set(value, val, expr->type);
				return;
			}
		case TYPEID_INFO_NAMES:
			if (safe_mode)
			{
				BEValue check;
				LLVMBasicBlockRef exit = llvm_basic_block_new(c, "check_type_ok");
				IntrospectType checks[1] = { INTROSPECT_TYPE_ENUM };
				for (int i = 0; i < 1; i++)
				{
					llvm_emit_int_comp_raw(c,
										   &check,
										   type_char,
										   type_char,
										   kind,
										   llvm_const_int(c, type_char, checks[i]),
										   BINARYOP_EQ);
					LLVMBasicBlockRef next = llvm_basic_block_new(c, "check_next");
					llvm_emit_cond_br(c, &check, exit, next);
					llvm_emit_block(c, next);
				}
				llvm_emit_panic(c, PANIC_FN_ACCESS_NAMES, expr->loc, NULL, NULL);
				llvm_emit_block(c, exit);
				EMIT_EXPR_LOC(c, expr);
			}
			{
				LLVMValueRef len = llvm_load_introspect(c, ref, align, INTROSPECT_INDEX_LEN, "namelen", c->size_type);
				LLVMValueRef val = llvm_emit_struct_gep_raw(c, ref, c->introspect_type, INTROSPECT_INDEX_ADDITIONAL, align, &alignment);
				Type *slice = type_get_slice(type_chars);
				llvm_value_set(value, llvm_emit_aggregate_two(c, slice, val, len), slice);
				return;
			}
		case TYPEID_INFO_LEN:
			if (safe_mode)
			{
				BEValue check;
				LLVMBasicBlockRef exit = llvm_basic_block_new(c, "check_type_ok");
				IntrospectType checks[4] = { INTROSPECT_TYPE_ARRAY, INTROSPECT_TYPE_VECTOR,
											 INTROSPECT_TYPE_ENUM,
											 INTROSPECT_TYPE_SLICE };
				for (int i = 0; i < 4; i++)
				{
					llvm_emit_int_comp_raw(c,
										   &check,
										   type_char,
										   type_char,
										   kind,
										   llvm_const_int(c, type_char, checks[i]),
										   BINARYOP_EQ);
					LLVMBasicBlockRef next = llvm_basic_block_new(c, "check_next");
					llvm_emit_cond_br(c, &check, exit, next);
					llvm_emit_block(c, next);
				}
				llvm_emit_panic(c, PANIC_FN_ACCESS_LEN, expr->loc, NULL, NULL);
				llvm_emit_block(c, exit);
				EMIT_EXPR_LOC(c, expr);
			}
			{
				LLVMValueRef val = llvm_load_introspect(c, ref, align, INTROSPECT_INDEX_LEN, "typeid.len", c->size_type);
				llvm_value_set(value, val, expr->type);
				return;
			}
		case TYPEID_INFO_SIZEOF:
			{
				LLVMValueRef val = llvm_load_introspect(c, ref, align, INTROSPECT_INDEX_SIZEOF, "typeid.size", c->size_type);
				llvm_value_set(value, val, expr->type);
				return;
			}
		case TYPEID_INFO_PARENTOF:
			UNREACHABLE_VOID
	}
	UNREACHABLE_VOID
}

void llvm_emit_try_unwrap_chain(GenContext *c, BEValue *value, Expr *expr)
{
	Expr **exprs = expr->try_unwrap_chain_expr;
	int elements = vec_size(exprs);
	ASSERT(elements > 0);

	LLVMBasicBlockRef next_block = NULL;
	LLVMBasicBlockRef end_block = llvm_basic_block_new(c, "end_chain");
	LLVMBasicBlockRef fail_block = llvm_basic_block_new(c, "fail_chain");

	if (elements == 1)
	{
		llvm_emit_expr(c, value, exprs[0]);
		ASSERT(llvm_value_is_bool(value));
		return;
	}
	for (int i = 0; i < elements; i++)
	{
		if (next_block)
		{
			llvm_emit_br(c, next_block);
			llvm_emit_block(c, next_block);
		}
		next_block = llvm_basic_block_new(c, "chain_next");
		Expr *link = exprs[i];
		BEValue res;
		if (!llvm_emit_rvalue_in_block(c, &res, link)) break;
		ASSERT(llvm_value_is_bool(&res));
		llvm_emit_cond_br(c, &res, next_block, fail_block);
	}
	llvm_emit_block(c, next_block);
	llvm_emit_br(c, end_block);
	llvm_emit_block(c, fail_block);
	llvm_emit_br(c, end_block);

	// Finally set up our phi
	llvm_emit_block(c, end_block);
	llvm_new_phi(c, value, "chain.phi", type_bool, LLVMConstInt(c->bool_type, 1, 0),
				 next_block, llvm_get_zero_raw(c->bool_type), fail_block);
}

void llvm_emit_any_from_value(GenContext *c, BEValue *value, Type *type)
{
	llvm_value_addr(c, value);
	BEValue typeid;
	llvm_emit_typeid(c, &typeid, type);
	llvm_value_rvalue(c, &typeid);
	llvm_value_aggregate_two(c, value, type_any, llvm_value_raw(*value), llvm_value_raw(typeid));
}


static inline void llvm_emit_type_from_any(GenContext *c, BEValue *be_value)
{
	if (llvm_value_is_addr(be_value))
	{
		llvm_emit_struct_gep_ref(c, be_value, be_value, type_typeid, 1);
	}
	else
	{
		llvm_value_set(be_value, be_value->kind == BE_PAIR ? llvm_value_second(*be_value) : llvm_emit_extract_value(c, llvm_value_raw(*be_value), 1), type_typeid);
	}
}

static inline void llvm_emit_builtin_access(GenContext *c, BEValue *be_value, Expr *expr)
{
	Expr *inner = exprptr(expr->builtin_access_expr.inner);
	if (!llvm_emit_folded_in_block(c, be_value, inner)) RETURN_EMPTY_BLOCK(be_value);
	switch (expr->builtin_access_expr.kind)
	{
		case ACCESS_FAULTNAME:
		{
			Type *inner_type = type_no_optional(inner->type)->canonical;
			(void)inner_type;
			ASSERT(inner_type->type_kind == TYPE_ANYFAULT);
			llvm_value_rvalue(c, be_value);
			RETURN_ON_EMPTY_BLOCK(be_value);

			BEValue zero = llvm_emit_alloca_b(c, type_chars, "faultname_zero");
			LLVMBasicBlockRef exit_block = llvm_basic_block_new(c, "faultname_exit");
			LLVMBasicBlockRef zero_block = llvm_basic_block_new(c, "faultname_no");
			LLVMBasicBlockRef ok_block = llvm_basic_block_new(c, "faultname_ok");
			BEValue check;
			llvm_emit_int_comp_zero(c, &check, be_value, BINARYOP_EQ);
			RETURN_ON_EMPTY_BLOCK(be_value);
			llvm_emit_cond_br(c, &check, zero_block, ok_block);
			llvm_emit_block(c, zero_block);
			llvm_store_zero(c, &zero);
			llvm_emit_br(c, exit_block);
			llvm_emit_block(c, ok_block);
			LLVMValueRef fault_data = LLVMBuildIntToPtr(c->builder, llvm_value_raw(*be_value), c->ptr_type, "");
			llvm_emit_br(c, exit_block);
			llvm_emit_block(c, exit_block);

			llvm_new_phi(c, be_value, "faultname.phi", type_chars, llvm_value_raw(zero), zero_block, fault_data, ok_block);
			llvm_value_set_address_abi_aligned(c, be_value, llvm_value_raw(*be_value), type_chars);
			return;
		}
		case ACCESS_ENUMNAME:
		{
			Type *inner_type = type_no_optional(inner->type)->canonical;
			ASSERT(inner_type->canonical->type_kind == TYPE_ENUM);
			llvm_value_rvalue(c, be_value);
			RETURN_ON_EMPTY_BLOCK(be_value);
			LLVMValueRef to_introspect = LLVMBuildIntToPtr(c->builder, llvm_get_typeid(c, inner_type),
														  c->ptr_type, "");
			LLVMValueRef ptr = LLVMBuildStructGEP2(c->builder, c->introspect_type, to_introspect, INTROSPECT_INDEX_ADDITIONAL, "");
			LLVMValueRef val = llvm_zext_trunc(c, llvm_value_raw(*be_value), c->size_type);
			llvm_value_set_address(c, be_value,
			                       llvm_emit_pointer_gep_raw(c, ptr, val, type_size(type_chars)), type_chars, type_abi_alignment(type_chars));
			return;
		}
		case ACCESS_TYPEOFANYFAULT:
		{
			llvm_value_addr(c, be_value);
			LLVMValueRef value = llvm_load(c, c->ptr_type, llvm_value_raw(*be_value), be_value->alignment, "");
			llvm_value_set_address(c, be_value, value, type_typeid, type_alloca_alignment(type_typeid));
			return;
		}
		case ACCESS_TYPEOFANY:
			llvm_emit_type_from_any(c, be_value);
			return;
	}
	UNREACHABLE_VOID
}

static LLVMValueRef llvm_get_benchmark_hook_global(GenContext *c, Expr *expr)
{
	const char *name;
	switch (expr->benchmark_hook_expr)
	{
		case BUILTIN_DEF_BENCHMARK_FNS:
			name = benchmark_fns_var_name;
			break;
		case BUILTIN_DEF_BENCHMARK_NAMES:
			name = benchmark_names_var_name;
			break;
		default:
			UNREACHABLE
	}
	LLVMValueRef global = LLVMGetNamedGlobal(c->module, name);
	if (global) return global;
	global = LLVMAddGlobal(c->module, llvm_get_type(c, expr->type), name);
	LLVMSetExternallyInitialized(global, true);
	LLVMSetGlobalConstant(global, true);
	return global;
}

INLINE void llvm_emit_last_fault(GenContext *c, BEValue *value)
{
	ASSERT(c->defer_error_var);
	llvm_value_set_address_abi_aligned(c, value, c->defer_error_var, type_fault);
}

INLINE void llvm_emit_benchmark_hook(GenContext *c, BEValue *value, Expr *expr)
{
	LLVMValueRef get_global = llvm_get_benchmark_hook_global(c, expr);
	llvm_value_set_address_abi_aligned(c, value, get_global, expr->type);
}

static LLVMValueRef llvm_get_test_hook_global(GenContext *c, Expr *expr)
{
	const char *name;
	switch (expr->test_hook_expr)
	{
		case BUILTIN_DEF_TEST_FNS:
			name = test_fns_var_name;
			break;
		case BUILTIN_DEF_TEST_NAMES:
			name = test_names_var_name;
			break;
		default:
			UNREACHABLE
	}
	LLVMValueRef global = LLVMGetNamedGlobal(c->module, name);
	if (global) return global;
	global = LLVMAddGlobal(c->module, llvm_get_type(c, expr->type), name);
	LLVMSetExternallyInitialized(global, true);
	LLVMSetGlobalConstant(global, true);
	return global;
}

static void llvm_emit_test_hook(GenContext *c, BEValue *value, Expr *expr)
{
	LLVMValueRef get_global = llvm_get_test_hook_global(c, expr);
	llvm_value_set_address_abi_aligned(c, value, get_global, expr->type);
}

static void llvm_emit_swizzle_from_value(GenContext *c, LLVMValueRef vector_value, BEValue *value, Expr *expr)
{
	LLVMTypeRef result_type = llvm_get_type(c, expr->type);
	int vec_len = (int)LLVMGetVectorSize(result_type);
	LLVMValueRef mask_val[256];
	ASSERT(vec_len <= 256);
	const char *sw_ptr = expr->swizzle_expr.swizzle;
	for (int i = 0; i < vec_len; i++)
	{
		int index = SWIZZLE_INDEX(sw_ptr[i]);
		mask_val[i] = llvm_const_int(c, type_uint, index);
	}
	LLVMValueRef res = LLVMBuildShuffleVector(c->builder, vector_value, LLVMGetUndef(LLVMTypeOf(vector_value)), LLVMConstVector(mask_val, vec_len), sw_ptr);
	llvm_value_set(value, res, expr->type);
}

static void llvm_emit_swizzle(GenContext *c, BEValue *value, Expr *expr)
{
	if (!llvm_emit_rvalue_id_in_block(c, value, expr->swizzle_expr.parent)) RETURN_EMPTY_BLOCK(value);
	llvm_emit_swizzle_from_value(c, llvm_value_raw(*value), value, expr);
}

static void llvm_emit_default_arg(GenContext *c, BEValue *value, Expr *expr)
{
	if (llvm_use_debug(c))
	{
		const char *name = "[DEFAULT INIT]";
		size_t namelen = strlen(name);
		SourceLoc *loc = sourcelocptrzero(expr->loc);
		LLVMMetadataRef file = llvm_get_debug_file(c, loc ? loc->file_id : 0);
		uint32_t row = loc ? loc->row : 1;
		LLVMMetadataRef sub_type = LLVMDIBuilderCreateSubroutineType(c->debug.builder, file, NULL, 0, LLVMDIFlagZero);
		LLVMMetadataRef init_def = LLVMDIBuilderCreateFunction(c->debug.builder, file, name, namelen, name, namelen,
																 file, row, sub_type, true, true, row, LLVMDIFlagZero, false);
		llvm_emit_debug_location(c, expr->default_arg_expr.loc);
		DebugScope scope = { .lexical_block = init_def, .inline_loc = c->last_loc };
		DebugScope *old = c->debug.block_stack;
		c->debug.block_stack = &scope;
		if (!llvm_emit_folded_in_block(c, value, expr->default_arg_expr.inner)) RETURN_EMPTY_BLOCK(value);
		c->debug.block_stack = old;
		c->last_emitted_loc = 0;
	}
	else
	{
		llvm_emit_folded_in_block(c, value, expr->default_arg_expr.inner);
	}
}

static void llvm_emit_call_contracts(GenContext *c, Expr *expr)
{
	AstId contracts = expr->call_expr.function_contracts;
	if (!contracts) return;
	if (!llvm_use_debug(c) || c->debug.frozen_loc)
	{
		llvm_emit_statement_chain(c, contracts);
		return;
	}
	llvm_emit_debug_location(c, expr->loc);
	c->debug.frozen_loc = LLVMGetCurrentDebugLocation2(c->builder);
	llvm_emit_statement_chain(c, contracts);
	c->debug.frozen_loc = NULL;
	llvm_emit_debug_location(c, expr->loc);
}

void llvm_emit_expr_global_value(GenContext *c, BEValue *value, Expr *expr)
{
	sema_cast_const(expr);
	LLVMBuilderRef b = c->builder;
	c->builder = c->global_builder;
	llvm_emit_expr(c, value, expr);
	c->builder = b;
	ASSERT(!llvm_value_is_addr(value));
}

static void llvm_emit_int_to_bool(GenContext *c, BEValue *value, Expr *expr)
{
	llvm_emit_expr(c, value, expr->int_to_bool_expr.inner);
	RETURN_ON_EMPTY_BLOCK(value);
	Type *inner_type = value->type;
	if (inner_type->type_kind == TYPE_ARRAY)
	{
		ASSERT(inner_type->array.base == type_char || inner_type->array.base == type_ichar);
		llvm_value_addr(c, value);
		int len = type_size(value->type);
		ASSERT(len > 0);
		LLVMValueRef total = NULL;
		for (int i = 0; i < len; i++)
		{
			LLVMValueRef ref = llvm_emit_const_ptradd_inbounds_raw(c, llvm_value_raw(*value), i);
			LLVMValueRef val = llvm_zext_trunc(c, llvm_load(c, c->byte_type, ref, 1, ""), llvm_get_type(c, type_cint));
			total = total ? LLVMBuildAdd(c->builder, total, val, "") : val;
		}
		LLVMValueRef val = LLVMBuildICmp(c->builder, expr->int_to_bool_expr.negate ? LLVMIntEQ : LLVMIntNE, total, llvm_get_zero(c, type_cint), "");
		llvm_value_set(value, val, expr->type);
		return;
	}
	llvm_value_rvalue(c, value);
	llvm_value_set(value,
	               expr->int_to_bool_expr.negate
	               ? LLVMBuildIsNull(c->builder, llvm_value_raw(*value), "i2nb")
	               : LLVMBuildIsNotNull(c->builder, llvm_value_raw(*value), "i2b"),
				   expr->type);
}

void llvm_emit_array_to_vector(GenContext *c, BEValue *value, Type *to)
{
	Type *to_type = type_lowering(to);
	if (llvm_value_is_addr(value))
	{
		// Unaligned load
		value->type = to_type;
		llvm_value_rvalue(c, value);
		return;
	}
	LLVMValueRef vector = llvm_get_undef(c, to_type);
	for (int i = 0; i < to_type->array.len; i++)
	{
		LLVMValueRef element = llvm_emit_extract_value(c, llvm_value_raw(*value), i);
		vector = llvm_emit_insert_value(c, vector, element, i);
	}
	llvm_value_set(value, vector, to_type);
}

static void llvm_emit_vector_from_array(GenContext *c, BEValue *value, Expr *expr)
{
	Expr *inner = expr->inner_expr;
	if (!llvm_emit_folded_in_block(c, value, inner)) RETURN_EMPTY_BLOCK(value);
	llvm_emit_array_to_vector(c, value, expr->type);
}

// This is the any_value.ptr and some_slice.ptr operation
static void llvm_emit_ptr_access(GenContext *c, BEValue *value, Expr *expr)
{
	// First emit the struct as address or value
	if (!llvm_emit_folded_in_block(c, value, expr->inner_expr)) RETURN_EMPTY_BLOCK(value);

	// If it's a pointer, then we just bet the first element with a GEP
	if (value->kind == BE_ADDRESS)
	{
		llvm_emit_struct_gep_ref(c, value, value, expr->type, 0);
		return;
	}

	// If we have the struct as a value, do an extract value.
	LLVMValueRef ptr = value->kind == BE_PAIR ? llvm_value_first(*value) : llvm_emit_extract_value(c, llvm_value_raw(*value), 0);
	llvm_value_set(value, ptr, expr->type);
}

// This simple operation is essentially any x = { ptr(), type() }
static void llvm_emit_make_any(GenContext *c, BEValue *value, Expr *expr)
{
	// Resolve the pointer
	if (!llvm_emit_rvalue_in_block(c, value, expr->make_any_expr.inner)) RETURN_EMPTY_BLOCK(value);

	// Then the type
	BEValue typeid_val;
	Expr *typeid = expr->make_any_expr.typeid;
	if (!llvm_emit_rvalue_in_block(c, &typeid_val, typeid)) RETURN_EMPTY_BLOCK(value);

	// Create a struct from the two values.
	llvm_value_aggregate_two(c, value, expr->type, llvm_value_raw(*value), llvm_value_raw(typeid_val));
}

static void llvm_emit_ext_trunc(GenContext *c, BEValue *value, Expr *expr)
{
	// We first need an rvalue
	if (!llvm_emit_rvalue_in_block(c, value, expr->ext_trunc_expr.inner)) RETURN_EMPTY_BLOCK(value);

	// The target type is the expression's type.
	Type *to_type = type_lowering(expr->type);
	LLVMTypeRef to = llvm_get_type(c, to_type);
	LLVMValueRef val;

	if (type_is_floatlike(to_type))
	{
		// Float or float vectors
		Type *from = type_lowering(value->type);
		bool is_vec = type_kind_is_real_vector(from->type_kind);
		if (type_convert_will_trunc(to_type, value->type))
		{
			val = LLVMBuildFPTrunc(c->builder, llvm_value_raw(*value), to, "fpfptrunc");
		}
		else if ((is_vec ? from->array.base : from)->type_kind == TYPE_BF16
			&& (compiler.platform.arch == ARCH_TYPE_WASM32 || compiler.platform.arch == ARCH_TYPE_WASM64))
		{
			// ---- NOTE THIS CODE: the LLVM wasm backend can't select a bf16 extload, so widen through i32.
			Type *ushort_type = is_vec ? type_get_vector_from_vector(type_ushort, from) : type_ushort;
			Type *uint_type = is_vec ? type_get_vector_from_vector(type_uint, from) : type_uint;
			Type *float_type = is_vec ? type_get_vector_from_vector(type_float, from) : type_float;
			LLVMValueRef shift = llvm_const_int(c, type_uint, 16);
			if (is_vec) shift = llvm_emit_const_vector(shift, from->array.len);
			val = LLVMBuildBitCast(c->builder, llvm_value_raw(*value), llvm_get_type(c, ushort_type), "");
			val = llvm_zext_trunc(c, val, llvm_get_type(c, uint_type));
			val = llvm_emit_shl(c, val, shift);
			val = LLVMBuildBitCast(c->builder, val, llvm_get_type(c, float_type), "");
			if (LLVMTypeOf(val) != to) val = LLVMBuildFPExt(c->builder, val, to, "fpfpext");
		}
		else
		{
			val = LLVMBuildFPExt(c->builder, llvm_value_raw(*value), to, "fpfpext");
		}
	}
	else
	{
		// Integers and int vectors
		val = expr->ext_trunc_expr.is_signed
				? llvm_sext_trunc(c, llvm_value_raw(*value), to)
				: llvm_zext_trunc(c, llvm_value_raw(*value), to);
	}
	llvm_value_set(value, val, to_type);
}

// FooEnum x = (FooEnum)y
void llvm_emit_enum_from_ord(GenContext *c, BEValue *value, Expr *expr)
{
	// First, make sure it's not an optional
	// the reason why we don't turn this into an rvalue
	// is because it's not strictly needed unless we want to
	// truncate or check it.
	if (!llvm_emit_folded_in_block(c, value, expr->inner_expr)) RETURN_EMPTY_BLOCK(value);

	if (safe_mode_enabled() && !llvm_is_global_eval(c))
	{
		llvm_value_rvalue(c, value);
		BEValue check;
		Type *flat = type_flatten(expr->type);
		bool is_vector = type_flat_is_vector(flat);
		Decl *decl = (is_vector ? type_flatten(flat->array.base) : flat)->decl;
		int max = vec_size(decl->enums.values);
		BEValue low = *value;
		BEValue high = *value;
		if (is_vector)
		{
			Type *ordinal_type = type_lowering(value->type)->array.base;
			bool is_signed = type_is_signed(ordinal_type);
			LLVMTypeRef vec_type = LLVMTypeOf(llvm_value_raw(*value));
			LLVMValueRef vec = llvm_value_raw(*value);
			if (is_signed)
			{
				llvm_value_set(&low, llvm_emit_call_intrinsic(c, intrinsic_id.vector_reduce_smin, &vec_type, 1, &vec, 1), ordinal_type);
			}
			llvm_value_set(&high, llvm_emit_call_intrinsic(c, is_signed ? intrinsic_id.vector_reduce_smax : intrinsic_id.vector_reduce_umax, &vec_type, 1, &vec, 1), ordinal_type);
		}
		if (type_is_signed(low.type))
		{
			llvm_emit_int_comp_zero(c, &check, &low, BINARYOP_LT);
			RETURN_ON_EMPTY_BLOCK(value);
			llvm_emit_panic_on_true(c, llvm_value_raw(check), PANIC_FN_ENUM_NEGATIVE, expr->loc, decl->name, &low, NULL);
		}
		LLVMValueRef val = llvm_const_int(c, high.type, max);
		llvm_emit_int_comp_raw(c, &check, high.type, high.type, llvm_value_raw(high), val, BINARYOP_GE);
		BEValue max_ordinal;
		llvm_value_set(&max_ordinal, llvm_const_int(c, high.type, max - 1), high.type);
		llvm_emit_panic_on_true(c, llvm_value_raw(check), PANIC_FN_ENUM_RANGE, expr->loc, decl->name, &high, &max_ordinal);
	}

	// We might need to extend or truncate.
	Type *to_type = type_lowering(expr->type);
	if (type_size(to_type) != type_size(value->type))
	{
		// If we extend or truncate, we need an rvalue.
		llvm_value_rvalue(c, value);
		llvm_value_set(value, llvm_zext_trunc(c, llvm_value_raw(*value), llvm_get_type(c, to_type)), to_type);
		return;
	}
	// Otherwise, we can just change the type.
	value->type = type_lowering(to_type);
}

// (int[<4>])123
static void llvm_emit_scalar_to_vector(GenContext *c, BEValue *value, Expr *expr)
{
	// Emit the constant
	llvm_emit_expr(c, value, expr->inner_expr);
	// Exit on jump
	RETURN_ON_EMPTY_BLOCK(value);

	// Load the value
	LLVMValueRef val = llvm_load_value_store(c, value);

	// Create the vector
	LLVMTypeRef type = llvm_get_type(c, expr->type);
	int elements = (int)LLVMGetVectorSize(type);
	LLVMValueRef res = LLVMGetUndef(type);
	for (int i = 0; i < elements; i++)
	{
		res = LLVMBuildInsertElement(c->builder, res, val, llvm_const_size(c, i), "");
	}

	// Update the value.
	llvm_value_set(value, res, expr->type);
}

// Emit (int[4])some_vec
void llvm_emit_vec_to_array(GenContext *c, BEValue *value, Type *type)
{
	// Emit the load, in this case we know this is not an optional.
	assert(value->kind != BE_ADDRESS_OPTIONAL);
	Type *to_type = type_lowering(type);
	if (value->kind == BE_ADDRESS && type_kind_is_real_vector(type_flatten(value->type)->type_kind) && to_type->array.base != type_bool)
	{
		value->type = to_type;
		return;
	}
	LLVMValueRef val = llvm_load_value_store(c, value);

	// Determine the type of conversion
	LLVMTypeRef type_ptr = LLVMTypeOf(val);
	LLVMTypeKind type_kind = LLVMGetTypeKind(type_ptr);
	switch (type_kind)
	{
		case LLVMArrayTypeKind:
			// Just rewrite the type, since alignment is going to be fine.
			value->type = to_type;
			return;
		case LLVMVectorTypeKind:
			// The default path
			break;
		case LLVMStructTypeKind:
			// The value is actually a struct, if so, let's turn it into
			// an address and a load.
			llvm_value_addr(c, value);
			value->type = to_type;
			return;
		default:
			UNREACHABLE_VOID
	}

	// Create an undefined array
	LLVMValueRef array = llvm_get_undef(c, to_type);

	// Do extract insert (is there a more efficient way?)
	for (int i = 0; i < to_type->array.len; i++)
	{
		LLVMValueRef element = llvm_emit_extract_value(c, val, i);
		array = llvm_emit_insert_value(c, array, element, i);
	}
	// The resulting array is what we want.
	llvm_value_set(value, array, to_type);
}
static inline void llvm_emit_vector_to_array(GenContext *c, BEValue *value, Expr *expr)
{
	llvm_emit_expr(c, value, expr->inner_expr);
	llvm_value_fold_optional(c, value);
	RETURN_ON_EMPTY_BLOCK(value);
	llvm_value_rvalue(c, value);
	llvm_emit_vec_to_array(c, value, expr->type);
}

// This is for the case when we have a slice
// that is a known length.
// Code is essentially
//
// int[4] temp;
// memcpy(temp, slice.ptr, sizeof(temp), alignof(res), alignof(int));
void llvm_emit_slice_to_vec_array(GenContext *c, BEValue *value, Expr *expr)
{
	// Emit the slice, jump if done.
	if (!llvm_emit_rvalue_in_block(c, value, expr->inner_expr)) RETURN_EMPTY_BLOCK(value);

	// Find the element alignment
	BEValue pointer;
	Type *base = value->type->array.base;
	AlignSize element_alignment = type_abi_alignment(base);

	// Emit slice.ptr
	llvm_emit_slice_pointer(c, value, &pointer);
	llvm_value_rvalue(c, &pointer);

	// Emit "int[4] temp"
	Type *to_type = type_lowering(expr->type);
	LLVMTypeRef type = llvm_get_type(c, to_type);
	BEValue temp = llvm_emit_alloca_b(c, to_type, ".temp");

	// Do the memcpy
	llvm_emit_memcpy(c, llvm_value_raw(temp), temp.alignment, llvm_value_raw(pointer), element_alignment, llvm_abi_size(c, type));

	// The value is now a pointer to the alloca of the array/vector.
	*value = temp;
}

static inline void llvm_emit_make_slice(GenContext *c, BEValue *value, Expr *expr)
{
	ArrayIndex size = expr->make_slice_expr.len;
	LLVMValueRef pointer;
	if (size)
	{
		if (!llvm_emit_rvalue_in_block(c, value, expr->make_slice_expr.ptr)) RETURN_EMPTY_BLOCK(value);
		pointer = llvm_value_raw(*value);
	}
	else
	{
		assert(!expr->make_slice_expr.ptr);
		pointer = llvm_get_zero(c, type_voidptr);
	}
	llvm_value_aggregate_two(c, value, expr->type, pointer, llvm_const_size(c, size));
}

bool llvm_emit_folded_in_block(GenContext *c, BEValue *value, Expr *expr)
{
	// If this in the global eval, we con't need to track the current block.
	if (llvm_is_global_eval(c))
	{
		llvm_emit_expr(c, value, expr);
		llvm_value_fold_optional(c, value);
		return true;
	}
	llvm_emit_expr(c, value, expr);
	// Jump exit if we encountered a jump.
	if (!c->current_block) return false;

	llvm_value_fold_optional(c, value);
	// Jump exit if we encountered a jump.
	if (!c->current_block) return false;
	return true;
}

bool llvm_emit_rvalue_in_block(GenContext *c, BEValue *value, Expr *expr)
{
	// If this in the global eval, we con't need to track the current block.
	if (llvm_is_global_eval(c))
	{
		llvm_emit_expr(c, value, expr);
		llvm_value_rvalue(c, value);
		return true;
	}
	llvm_emit_expr(c, value, expr);
	// Jump exit if we encountered a jump.
	if (!c->current_block) return false;

	llvm_value_rvalue(c, value);
	// Jump exit if we encountered a jump.
	if (!c->current_block) return false;

	// No jump!
	return true;
}

void llvm_emit_expr(GenContext *c, BEValue *value, Expr *expr)
{
	EMIT_EXPR_LOC(c, expr);
	switch (expr->expr_kind)
	{
		case NON_RUNTIME_EXPR:
		case UNRESOLVED_EXPRS:
		case EXPR_SUBSCRIPT_ASSIGN:
			// These are folded in the semantic analysis step.
			UNREACHABLE_VOID
		case EXPR_LAMBDA:
		case EXPR_COND:
		case EXPR_ASM:
		case EXPR_DESIGNATOR:
		case EXPR_MEMBER_GET:
		case EXPR_MEMBER_SET:
		case EXPR_NAMED_ARGUMENT:
		case EXPR_NAMED_EVAL_ARGUMENT:
		case EXPR_BUILTIN:
		case EXPR_OPERATOR_CHARS:
			UNREACHABLE_VOID
		case EXPR_TWO:
			llvm_emit_expr(c, value, expr->two_expr.first);
			RETURN_ON_EMPTY_BLOCK(value);
			llvm_emit_expr(c, value, expr->two_expr.last);
			return;
		case EXPR_VECTOR_TO_ARRAY:
			llvm_emit_vector_to_array(c, value, expr);
			return;
		case EXPR_SLICE_TO_VEC_ARRAY:
			llvm_emit_slice_to_vec_array(c, value, expr);
			return;
		case EXPR_SCALAR_TO_VECTOR:
			llvm_emit_scalar_to_vector(c, value, expr);
			return;
		case EXPR_MAKE_SLICE:
			llvm_emit_make_slice(c, value, expr);
			return;
		case EXPR_ENUM_FROM_ORD:
			llvm_emit_enum_from_ord(c, value, expr);
			return;
		case EXPR_MAKE_ANY:
			llvm_emit_make_any(c, value, expr);
			return;
		case EXPR_FLOAT_TO_INT:
			if (!llvm_emit_rvalue_in_block(c, value, expr->inner_expr)) RETURN_EMPTY_BLOCK(value);
			if (type_is_signed_any(type_lowering(expr->type)))
			{
				llvm_value_set(value, LLVMBuildFPToSI(c->builder, llvm_value_raw(*value), llvm_get_type(c, expr->type), "fpsi"), expr->type);
				return;
			}
			llvm_value_set(value, LLVMBuildFPToUI(c->builder, llvm_value_raw(*value), llvm_get_type(c, expr->type), "fpui"), expr->type);
			return;
		case EXPR_INT_TO_FLOAT:
			if (!llvm_emit_rvalue_in_block(c, value, expr->inner_expr)) RETURN_EMPTY_BLOCK(value);
			if (type_is_signed_any(value->type))
			{
				llvm_value_set(value, LLVMBuildSIToFP(c->builder, llvm_value_raw(*value), llvm_get_type(c, expr->type), "sifp"), expr->type);
			}
			else
			{
				llvm_value_set(value, LLVMBuildUIToFP(c->builder, llvm_value_raw(*value), llvm_get_type(c, expr->type), "uifp"), expr->type);
			}
			return;
		case EXPR_DISCARD:
			llvm_value_set(value, NULL, type_void);
			llvm_emit_ignored_expr(c, expr->inner_expr);
			return;
		case EXPR_PTR_TO_INT:
			if (!llvm_emit_rvalue_in_block(c, value, expr->inner_expr)) RETURN_EMPTY_BLOCK(value);
			llvm_value_set(value, LLVMBuildPtrToInt(c->builder, llvm_value_raw(*value), llvm_get_type(c, expr->type), "ptrxi"), expr->type);
			return;
		case EXPR_INT_TO_PTR:
			if (!llvm_emit_rvalue_in_block(c, value, expr->inner_expr)) RETURN_EMPTY_BLOCK(value);
			llvm_value_set(value, LLVMBuildIntToPtr(c->builder, llvm_value_raw(*value), llvm_get_type(c, expr->type), "intptr"), expr->type);
			return;
		case EXPR_ADDR_CONVERSION:
			llvm_emit_expr(c, value, expr->inner_expr);
			RETURN_ON_EMPTY_BLOCK(value);
			llvm_value_addr(c, value);
			value->type = type_lowering(expr->type);
			return;
		case EXPR_RECAST:
			llvm_emit_expr(c, value, expr->inner_expr);
			value->type = type_lowering(expr->type);
			return;
		case EXPR_RVALUE:
			if (!llvm_emit_rvalue_in_block(c, value, expr->inner_expr)) RETURN_EMPTY_BLOCK(value);
			value->type = type_lowering(expr->type);
			return;
		case EXPR_VECTOR_FROM_ARRAY:
			llvm_emit_vector_from_array(c, value, expr);
			return;
		case EXPR_SLICE_LEN:
			llvm_emit_expr(c, value, expr->inner_expr);
			RETURN_ON_EMPTY_BLOCK(value);
			llvm_emit_slice_len(c, value, value);
			return;
		case EXPR_PTR_ACCESS:
			llvm_emit_ptr_access(c, value, expr);
			return;
		case EXPR_INT_TO_BOOL:
			llvm_emit_int_to_bool(c, value, expr);
			return;
		case EXPR_EXT_TRUNC:
			llvm_emit_ext_trunc(c, value, expr);
			return;
		case EXPR_DEFAULT_ARG:
			llvm_emit_default_arg(c, value, expr);
			return;
		case EXPR_SWIZZLE:
			llvm_emit_swizzle(c, value, expr);
			return;
		case EXPR_BENCHMARK_HOOK:
			llvm_emit_benchmark_hook(c, value, expr);
			return;
		case EXPR_LAST_FAULT:
			llvm_emit_last_fault(c, value);
			return;
		case EXPR_TEST_HOOK:
			llvm_emit_test_hook(c, value, expr);
			return;
		case EXPR_BUILTIN_ACCESS:
			llvm_emit_builtin_access(c, value, expr);
			return;
		case EXPR_RETVAL:
			*value = c->retval;
			return;
		case EXPR_TRY_UNWRAP_CHAIN:
			llvm_emit_try_unwrap_chain(c, value, expr);
			return;
		case EXPR_MACRO_BLOCK:
			llvm_emit_macro_block(c, value, expr);
			return;
		case EXPR_TRY:
			llvm_emit_try_unwrap(c, value, expr);
			return;
		case EXPR_CATCH:
			llvm_emit_catch_unwrap(c, value, expr);
			return;
		case EXPR_TYPEID_INFO:
			llvm_emit_typeid_info(c, value, expr);
			return;
		case EXPR_DECL:
			llvm_emit_local_decl(c, expr->decl_expr, value);
			return;
		case EXPR_SLICE_COPY:
			llvm_emit_slice_copy(c, value, expr);
			return;
		case EXPR_SLICE_ASSIGN:
			llvm_emit_slice_assign(c, value, expr);
			return;
		case EXPR_SLICE:
			gencontext_emit_slice(c, value, expr);
			return;
		case EXPR_POINTER_OFFSET:
			llvm_emit_pointer_offset(c, value, expr);
			return;
		case EXPR_OPTIONAL:
			llvm_emit_optional(c, value, expr);
			return;
		case EXPR_NOP:
			llvm_value_set(value, NULL, type_void);
			return;
		case EXPR_INITIALIZER_LIST:
		case EXPR_DESIGNATED_INITIALIZER_LIST:
			llvm_emit_initializer_list_expr(c, value, expr);
			return;
		case EXPR_UNARY:
			llvm_emit_unary_expr(c, value, expr);
			return;
		case EXPR_CONST:
			llvm_emit_const_expr(c, value, expr);
			return;
		case EXPR_MACRO_BODY_EXPANSION:
			llvm_emit_macro_body_expansion(c, value, expr);
			return;
		case EXPR_BITASSIGN:
			llvm_emit_bitassign_expr(c, value, expr);
			return;
		case EXPR_BINARY:
			llvm_emit_binary_expr(c, value, expr);
			return;
		case EXPR_TERNARY:
			gencontext_emit_ternary_expr(c, value, expr);
			return;
		case EXPR_POST_UNARY:
			llvm_emit_post_unary_expr(c, value, expr);
			return;
		case EXPR_FORCE_UNWRAP:
			llvm_emit_force_unwrap_expr(c, value, expr);
			return;
		case EXPR_RETHROW:
			llvm_emit_rethrow_expr(c, value, expr);
			return;
		case EXPR_IDENTIFIER:
			llvm_value_set_decl(c, value, expr->ident_expr);
			return;
		case EXPR_SUBSCRIPT:
			llvm_emit_subscript(c, value, expr);
			return;
		case EXPR_SUBSCRIPT_ADDR:
			llvm_emit_subscript_addr(c, value, expr);
			ASSERT(llvm_value_is_addr(value));
			llvm_value_fold_optional(c, value);
			value->kind = BE_VALUE;
			value->type = type_get_ptr(value->type);
			return;
		case EXPR_ACCESS_RESOLVED:
			llvm_emit_access_addr(c, value, expr);
			return;
		case EXPR_CALL:
			llvm_emit_call_expr(c, value, expr, NULL);
			return;
		case EXPR_EXPRESSION_LIST:
			llvm_emit_expression_list_expr(c, value, expr);
			return;
		case EXPR_BITACCESS:
			llvm_emit_bitaccess(c, value, expr);
			return;
	}
	UNREACHABLE_VOID
}
