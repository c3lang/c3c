#include "c_codegen_internal.h"
#include <math.h>

bool c_is_file_global(Decl *decl)
{
	decl = c_decl_unwrap(decl);
	if (decl->decl_kind != DECL_VAR) return false;
	if (decl->is_extern || decl->var.kind == VARDECL_GLOBAL) return true;
	if (decl->var.kind != VARDECL_CONST || !decl->unit) return false;
	FOREACH(Decl *, v, decl->unit->vars)
	{
		if (c_decl_unwrap(v) == decl) return true;
	}
	return false;
}

static bool c_emit_const_lvalue(GenContext *c, Expr *expr);

// The element `parent[index]` of c_emit_const_lvalue.
static bool c_emit_const_element(GenContext *c, Expr *parent, SubscriptIndex index)
{
	Expr *index_expr = exprptr(index.expr);
	Type *parent_type = type_flatten(parent->type);
	if (parent_type->type_kind == TYPE_POINTER)
	{
		if (index.start_from_end) return false;
		if (!c) return c_can_emit_static_initializer(parent) && c_can_emit_static_initializer(index_expr);
		PRINT("((");
		c_emit_const_init_expr(c, parent, parent->type);
		PRINT(")[");
		c_emit_const_init_expr(c, index_expr, index_expr->type);
		PRINT("])");
		return true;
	}
	if (!c_type_is_vec_or_arr(parent_type) || !expr_is_const_int(index_expr)) return false;
	if (!c_emit_const_lvalue(c, parent)) return false;
	unsigned long long i = index_expr->const_expr.ixx.i.low;
	if (index.start_from_end) i = parent_type->array.len - i;
	if (c) PRINTF(".ptr[%llu]", i);
	return true;
}

// Emits the C lvalue of a global, or of a member, element or pointee inside one (`X.m1.ptr[2]`), usable in an
// address constant. With `c` NULL it only reports whether there is one: check before emitting, as a failure may
// follow partial output.
static bool c_emit_const_lvalue(GenContext *c, Expr *expr)
{
	switch (expr->expr_kind)
	{
		case EXPR_IDENTIFIER:
		case EXPR_DECL:
		{
			Decl *d = expr->expr_kind == EXPR_DECL ? expr->decl_expr : c_decl_unwrap(expr->ident_expr);
			if (d->decl_kind != DECL_VAR || !(c_is_file_global(d) || d->var.is_static)) return false;
			if (c) PRINT(c_decl_lvalue_str(c, d));
			return true;
		}
		case EXPR_ACCESS_RESOLVED:
		{
			Expr *parent = expr->access_resolved_expr.parent;
			Type *parent_type = type_flatten(parent->type);
			if (parent_type->type_kind != TYPE_STRUCT && parent_type->type_kind != TYPE_UNION) return false;
			int indices[MAX_MEMBER_PATH];
			int depth = c_member_path(parent_type->decl, expr->access_resolved_expr.ref, indices);
			if (!depth) return false;
			if (!c_emit_const_lvalue(c, parent)) return false;
			if (c) PRINT(c_member_path_str(parent_type->decl, indices, depth));
			return true;
		}
		case EXPR_SUBSCRIPT:
			return c_emit_const_element(c, exprptr(expr->subscript_expr.expr), expr->subscript_expr.index);
		case EXPR_UNARY:
		{
			Expr *ptr = expr->unary_expr.expr;
			if (expr->unary_expr.operator != UNARYOP_DEREF) return false;
			if (!c) return c_can_emit_static_initializer(ptr);
			PRINT("(*(");
			c_emit_const_init_expr(c, ptr, ptr->type);
			PRINT("))");
			return true;
		}
		default:
			return false;
	}
}

bool c_const_init_is_static(ConstInitializer *init)
{
	switch (init->kind)
	{
		case CONST_INIT_ZERO:
			return true;
		case CONST_INIT_VALUE:
			return c_can_emit_static_initializer(init->init_value);
		case CONST_INIT_STRUCT:
		{
			FOREACH(ConstInitializer *, element, init->init_struct)
			{
				if (!c_const_init_is_static(element)) return false;
			}
			return true;
		}
		case CONST_INIT_UNION:
			return c_const_init_is_static(init->init_union.element);
		case CONST_INIT_ARRAY:
		case CONST_INIT_ARRAY_FULL:
		{
			FOREACH(ConstInitializer *, element, c_const_init_elements(init))
			{
				if (!c_const_init_is_static(element)) return false;
			}
			return true;
		}
		case CONST_INIT_ARRAY_VALUE:
			return c_const_init_is_static(init->init_array_value.element);
	}
	UNREACHABLE
}

// Whether C can write `expr`, which sema found constant (expr_is_runtime_const), as a static initializer. What it
// can't is built at runtime: by c_emit_const_stores in a function, at startup for globals and statics.
bool c_can_emit_static_initializer(Expr *expr)
{
	switch (expr->expr_kind)
	{
		case EXPR_CONST:
			switch (expr->const_expr.const_kind)
			{
				case CONST_INITIALIZER:
					return c_const_init_is_static(expr->const_expr.initializer);
				case CONST_SLICE:
					return !expr->const_expr.slice_init || c_const_init_is_static(expr->const_expr.slice_init);
				default:
					return true;
			}
		case EXPR_MAKE_ANY:
			return c_can_emit_static_initializer(expr->make_any_expr.inner) && c_can_emit_static_initializer(expr->make_any_expr.typeid);
		case EXPR_MAKE_SLICE:
			return c_can_emit_static_initializer(expr->make_slice_expr.ptr);
		case EXPR_UNARY:
		{
			UnaryOp op  = expr->unary_expr.operator;
			Expr *inner = expr->unary_expr.expr;
			if (op == UNARYOP_ADDR || op == UNARYOP_TADDR) return c_emit_const_lvalue(NULL, inner) || c_can_emit_static_initializer(inner);
			return false;
		}
		case EXPR_SUBSCRIPT_ADDR:
			return c_emit_const_element(NULL, exprptr(expr->subscript_expr.expr), expr->subscript_expr.index);
		case EXPR_POINTER_OFFSET:
			return type_flatten(expr->type)->type_kind == TYPE_POINTER &&
			       c_can_emit_static_initializer(exprptr(expr->pointer_offset_expr.ptr)) &&
			       c_can_emit_static_initializer(exprptr(expr->pointer_offset_expr.offset));
		case EXPR_SLICE:
		{
			Expr *parent = exprptr(expr->slice_expr.expr);
			return type_flatten(parent->type)->type_kind == TYPE_POINTER && c_can_emit_static_initializer(parent);
		}
		case EXPR_PTR_TO_INT:
		case EXPR_EXT_TRUNC:
			// C has no constant for an address as an integer of another size. Other integers are folded by now.
			return !type_flat_is_vector(expr->type) && type_size(expr->type) == type_size(type_uptr) && c_can_emit_static_initializer(expr->inner_expr);
		case EXPR_RECAST:
		case EXPR_ADDR_CONVERSION:
		case EXPR_RVALUE:
		case EXPR_INT_TO_PTR:
			return !type_flat_is_vector(expr->type) && c_can_emit_static_initializer(expr->inner_expr);
		case EXPR_SCALAR_TO_VECTOR:
		case EXPR_VECTOR_FROM_ARRAY:
		case EXPR_VECTOR_TO_ARRAY:
			return c_can_emit_static_initializer(expr->inner_expr);
		default:
			return false;
	}
}

static Int128 c_get_const_bitmember(ConstInitializer *val)
{
	ASSERT(val->kind == CONST_INIT_VALUE && val->init_value->expr_kind == EXPR_CONST);
	ExprConst *ec = &val->init_value->const_expr;
	switch (ec->const_kind)
	{
		case CONST_BOOL:
			return (Int128){ 0, ec->b };
		case CONST_INTEGER:
			return ec->ixx.i;
		case CONST_ENUM:
			return (Int128){ 0, (uint64_t)ec->enum_val->enum_constant.inner_ordinal };
		default:
			UNREACHABLE_VOID
			return (Int128){ 0, 0 };
	}
}

// A braced list for a struct: only valid in an initializer.
static void c_emit_const_int128(GenContext *c, Type *type, uint64_t high, uint64_t low)
{
	const char *macro = c->in_packed_copy ? "__C3_PACKED_INT128_INIT" : (type_is_signed(type) ? "__C3_I128_INIT" : "__C3_U128_INIT");
	PRINTF("%s(0x%" PRIx64 "ULL, 0x%" PRIx64 "ULL)", macro, high, low);
}

static void c_emit_const_bitstruct_initializer(GenContext *c, ConstInitializer *init)
{
	Decl *decl      = type_flatten(init->type)->decl;
	Type *container = type_flatten(decl->strukt.container_type->type);
	bool is_array   = container->type_kind == TYPE_ARRAY;
	bool reverse    = is_array && bitstruct_is_big_endian(decl);
	int size        = (int)type_size(container);
	uint8_t *bytes  = calloc((size_t)size + 1, 1);
	FOREACH_IDX(i, ConstInitializer *, val, init->init_struct)
	{
		if (val->kind == CONST_INIT_ZERO) continue;
		Int128 v      = c_get_const_bitmember(val);
		int start_bit = (int)decl->strukt.members[i]->var.start_bit;
		int bit_size  = (int)decl->strukt.members[i]->var.end_bit - start_bit + 1;
		for (int bits_done = 0; bits_done < bit_size;)
		{
			CBitfieldStep s = c_bitfield_step(start_bit, bit_size, bits_done, reverse);
			bytes[s.byte_idx] |= (uint8_t)((i128_lshr64(v, s.shift).low & s.step_mask) << s.bit_in_byte);
			bits_done += s.step_bits;
		}
	}
	if (is_array)
	{
		PRINT("{ { ");
		for (int i = 0; i < size; i++) PRINTF(i ? ", 0x%02X" : "0x%02X", bytes[i]);
		PRINT(" } }");
	}
	else
	{
		// The bytes are little endian.
		uint64_t parts[2] = { 0, 0 };
		bool swap         = bitstruct_requires_byteswap(decl);
		for (int i = 0; i < size; i++) parts[i / 8] |= (uint64_t)bytes[swap ? size - 1 - i : i] << (i % 8 * 8);
		if (size > 8)
		{
			c_emit_const_int128(c, container, parts[1], parts[0]);
		}
		else
		{
			PRINTF("0x%" PRIx64 "ULL", parts[0]);
		}
	}
	free(bytes);
}

// The static initializer `init` of member `index` of `d`.
static void c_emit_const_member(GenContext *c, Decl *d, ArrayIndex index, ConstInitializer *init)
{
	bool prev = c->in_packed_copy;
	if (c_member_is_packed_copy(d, d->strukt.members[index])) c->in_packed_copy = true;
	c_emit_const_initializer_rec(c, init);
	c->in_packed_copy = prev;
}

// Whether C writes a slice in `init` as a compound literal, which inside a function dies with its block.
bool c_const_init_has_slice(ConstInitializer *init)
{
	switch (init->kind)
	{
		case CONST_INIT_ZERO:
			return false;
		case CONST_INIT_VALUE:
		{
			Expr *value = init->init_value;
			if (expr_is_const_initializer(value)) return c_const_init_has_slice(value->const_expr.initializer);
			return value->expr_kind == EXPR_CONST && value->const_expr.const_kind == CONST_SLICE && value->const_expr.slice_init;
		}
		case CONST_INIT_STRUCT:
		{
			FOREACH(ConstInitializer *, element, init->init_struct)
			{
				if (c_const_init_has_slice(element)) return true;
			}
			return false;
		}
		case CONST_INIT_UNION:
			return c_const_init_has_slice(init->init_union.element);
		case CONST_INIT_ARRAY:
		case CONST_INIT_ARRAY_FULL:
		{
			FOREACH(ConstInitializer *, element, c_const_init_elements(init))
			{
				if (c_const_init_has_slice(element)) return true;
			}
			return false;
		}
		case CONST_INIT_ARRAY_VALUE:
			return c_const_init_has_slice(init->init_array_value.element);
	}
	UNREACHABLE
}

// Stores the constant `init` into the zeroed C lvalue `lvalue`, member by member where C can't write it statically.
void c_emit_const_stores(GenContext *c, const char *lvalue, ConstInitializer *init)
{
	if (c_const_init_is_static(init) && !c_const_init_has_slice(init))
	{
		PRINTF("%s = (%s)", lvalue, c_type_name(c, init->type));
		c_emit_const_initializer_rec(c, init);
		PRINT(";\n");
		return;
	}
	Type *flat = type_flatten(init->type);
	switch (init->kind)
	{
		case CONST_INIT_STRUCT:
		case CONST_INIT_UNION:
		{
			bool is_union             = init->kind == CONST_INIT_UNION;
			ConstInitializer **values = is_union ? &init->init_union.element : init->init_struct;
			int count                 = is_union ? 1 : vec_size(init->init_struct);
			for (int i = 0; i < count; i++)
			{
				int index        = is_union ? (int)init->init_union.index : i;
				Decl *member     = flat->decl->strukt.members[index];
				const char *field = str_printf("%s.%s", lvalue, c_member_name(flat->decl, index));
				if (type_flatten(member->type)->type_kind == TYPE_FLEXIBLE_ARRAY) continue;
				if (!c_member_is_packed_copy(flat->decl, member))
				{
					c_emit_const_stores(c, field, values[i]);
					continue;
				}
				// The value is built in a variable of its type and copied in.
				const char *mtn = c_type_name(c, member->type);
				int copy        = c_create_variable(c);
				PRINTF("%s ___var_%d;\n__c3_memset(&___var_%d, 0, sizeof(%s));\n", mtn, copy, copy, mtn);
				c_emit_const_stores(c, str_printf("___var_%d", copy), values[i]);
				PRINTF("__c3_memcpy(&%s, &___var_%d, sizeof(%s));\n", field, copy, mtn);
			}
			return;
		}
		case CONST_INIT_ARRAY:
		case CONST_INIT_ARRAY_FULL:
		{
			FOREACH_IDX(i, ConstInitializer *, element, c_const_init_elements(init))
			{
				ArrayIndex index        = i;
				ConstInitializer *value = c_const_init_element(element, &index);
				c_emit_const_stores(c, str_printf("%s.ptr[%lld]", lvalue, (long long)index), value);
			}
			return;
		}
		case CONST_INIT_VALUE:
		{
			if (expr_is_const_initializer(init->init_value))
			{
				c_emit_const_stores(c, lvalue, init->init_value->const_expr.initializer);
				return;
			}
			CValue value = c_emit_rvalue(c, init->init_value);
			c_emit_store(c, lvalue, c_safe_type_lower(init->type), &value);
			return;
		}
		default:
			UNREACHABLE_VOID
	}
}

// The elements of an array initializer, without braces.
static void c_emit_const_elements(GenContext *c, ConstInitializer *init)
{
	FOREACH_IDX(i, ConstInitializer *, element, c_const_init_elements(init))
	{
		ArrayIndex index        = i;
		ConstInitializer *value = c_const_init_element(element, &index);
		if (i) PRINT(", ");
		if (value != element) PRINTF("[%lld] = ", (long long)index);
		c_emit_const_initializer_rec(c, value);
	}
}

void c_emit_const_initializer_rec(GenContext *c, ConstInitializer *init)
{
	Decl *decl = type_flatten(init->type)->decl;
	switch (init->kind)
	{
		case CONST_INIT_ZERO:
			PRINT(c_type_zero_literal(init->type));
			return;
		case CONST_INIT_VALUE:
			c_emit_const_init_expr(c, init->init_value, init->type);
			return;
		case CONST_INIT_STRUCT:
		{
			if (decl->decl_kind == DECL_BITSTRUCT)
			{
				c_emit_const_bitstruct_initializer(c, init);
				return;
			}
			PRINT("{ ");
			// A packed struct has padding fields between its members.
			bool designated = c->in_packed_copy || c_struct_is_packed(decl);
			FOREACH_IDX(i, ConstInitializer *, element, init->init_struct)
			{
				// C has no initializer for a flexible array member.
				if (type_flatten(element->type)->type_kind == TYPE_FLEXIBLE_ARRAY) continue;
				if (i) PRINT(", ");
				if (designated) PRINTF(".%s = ", c_member_name(decl, i));
				c_emit_const_member(c, decl, i, element);
			}
			PRINT(" }");
			return;
		}
		case CONST_INIT_UNION:
			PRINTF("{ .%s = ", c_member_name(decl, (int)init->init_union.index));
			c_emit_const_member(c, decl, init->init_union.index, init->init_union.element);
			PRINT(" }");
			return;
		case CONST_INIT_ARRAY:
		case CONST_INIT_ARRAY_FULL:
			PRINT("{ { ");
			c_emit_const_elements(c, init);
			PRINT(" } }");
			return;
		case CONST_INIT_ARRAY_VALUE:
			break;
	}
	UNREACHABLE_VOID
}

void c_emit_const_float_literal(GenContext *c, double f)
{
	if (isnan(f))
	{
		PRINT(signbit(f) ? "(-__c3_nan)" : "__c3_nan");
		return;
	}
	if (isinf(f))
	{
		PRINT(f < 0 ? "(-__c3_inf)" : "(__c3_inf)");
		return;
	}
	if (f == 0.0 && signbit(f))
	{
		PRINT("-0.0");
		return;
	}
	PRINTF("%.17g", f);
}

void c_emit_const_int_literal(GenContext *c, const ExprConst *ec, Type *type)
{
	if (type && c_type_is_int128(type))
	{
		c_emit_const_int128(c, type, ec->ixx.i.high, ec->ixx.i.low);
		return;
	}
	if (type && type_is_unsigned(type))
	{
		PRINTF("%" PRIu64 "ULL", int_to_u64(ec->ixx));
		return;
	}

	int64_t val = int_to_i64(ec->ixx);
	if (val == INT64_MIN)
	{
		PRINT("(-9223372036854775807LL - 1LL)");
	}
	else if (val == INT32_MIN)
	{
		PRINT("(-2147483647 - 1)");
	}
	else
	{
		PRINTF("%" PRId64 "LL", val);
	}
}

// `ptr` in parentheses, as a pointer an offset can be added to: C3 counts a void pointer in bytes.
static void c_emit_const_pointer_offset(GenContext *c, Expr *ptr, Type *type)
{
	PRINTF("((%s)(", type_flatten(type)->pointer->type_kind == TYPE_VOID ? "char*" : c_type_name(c, type));
	c_emit_const_init_expr(c, ptr, type);
	PRINT("))");
}

// Writes what c_can_emit_static_initializer accepts.
void c_emit_const_init_expr(GenContext *c, Expr *expr, Type *type)
{
	type              = c_safe_type_lower(type);
	const char *tname = c_type_name(c, type);
	switch (expr->expr_kind)
	{
		case EXPR_MAKE_ANY:
			PRINT("{ .ptr = (void*)(");
			c_emit_const_init_expr(c, expr->make_any_expr.inner, type_voidptr);
			PRINT("), .typeid = ");
			c_emit_const_init_expr(c, expr->make_any_expr.typeid, type_typeid);
			PRINT(" }");
			return;
		case EXPR_MAKE_SLICE:
			PRINT("{ .ptr = (void*)(");
			c_emit_const_init_expr(c, expr->make_slice_expr.ptr, type_voidptr);
			PRINTF("), .len = %llu }", (unsigned long long)expr->make_slice_expr.len);
			return;
		case EXPR_SLICE:
		{
			Expr *parent = exprptr(expr->slice_expr.expr);
			PRINT("{ .ptr = (void*)(");
			c_emit_const_pointer_offset(c, parent, type_get_ptr(type->array.base));
			PRINTF(" + %lld), .len = %lld }", (long long)expr->slice_expr.range.start_index, (long long)expr->slice_expr.range.len_index);
			return;
		}
		case EXPR_POINTER_OFFSET:
			PRINTF("(%s)(", tname);
			c_emit_const_pointer_offset(c, exprptr(expr->pointer_offset_expr.ptr), expr->type);
			PRINT(" + ");
			c_emit_const_init_expr(c, exprptr(expr->pointer_offset_expr.offset), type_sz);
			PRINT(")");
			return;
		case EXPR_SUBSCRIPT_ADDR:
			PRINTF("(%s)&", tname);
			c_emit_const_element(c, exprptr(expr->subscript_expr.expr), expr->subscript_expr.index);
			return;
		case EXPR_UNARY:
		{
			ASSERT(expr->unary_expr.operator == UNARYOP_ADDR || expr->unary_expr.operator == UNARYOP_TADDR);
			Expr *inner = expr->unary_expr.expr;
			PRINTF("(%s)&", tname);
			if (c_emit_const_lvalue(NULL, inner))
			{
				c_emit_const_lvalue(c, inner);
				return;
			}
			Type *inner_type  = c_safe_type_lower(inner->type);
			bool is_aggregate = c_type_is_aggregate(inner_type);
			bool prev         = c->in_packed_copy;
			c->in_packed_copy = false;
			PRINTF(is_aggregate ? "((%s)" : "((%s){ ", c_type_name(c, inner_type));
			c_emit_const_init_expr(c, inner, inner_type);
			PRINT(is_aggregate ? ")" : " })");
			c->in_packed_copy = prev;
			return;
		}
		case EXPR_RECAST:
		case EXPR_ADDR_CONVERSION:
		case EXPR_RVALUE:
		case EXPR_INT_TO_PTR:
		case EXPR_PTR_TO_INT:
		case EXPR_EXT_TRUNC:
			PRINTF("(%s)(", tname);
			c_emit_const_init_expr(c, expr->inner_expr, type);
			PRINT(")");
			return;
		case EXPR_VECTOR_FROM_ARRAY:
		case EXPR_VECTOR_TO_ARRAY:
			c_emit_const_init_expr(c, expr->inner_expr, type);
			return;
		case EXPR_SCALAR_TO_VECTOR:
			PRINT("{ { ");
			for (ArrayIndex i = 0; i < type->array.len; i++)
			{
				if (i) PRINT(", ");
				c_emit_const_init_expr(c, expr->inner_expr, type->array.base);
			}
			PRINT(" } }");
			return;
		case EXPR_CONST:
			break;
		default:
			error_exit("C backend: a constant of type '%s' can't be written as a C constant here.", type_to_error_string(expr->type));
	}
	switch (expr->const_expr.const_kind)
	{
		case CONST_TYPEID:
		{
			Type *tval = expr->const_expr.typeid;
			PRINTF("(c3typeid_t)&%s", c_typeid_ref(c, tval));
			return;
		}
		case CONST_INTEGER:
			c_emit_const_int_literal(c, &expr->const_expr, type);
			return;
		case CONST_FLOAT:
			if (c_type_is_half(type))
			{
				PRINTF("__C3_%s_INIT(0x%04X, ", type->type_kind == TYPE_F16 ? "F16" : "BF16", (unsigned)c_float_const_bits(type, expr->const_expr.fxx.f));
				c_emit_const_float_literal(c, expr->const_expr.fxx.f);
				PRINT(")");
				return;
			}
			c_emit_const_float_literal(c, expr->const_expr.fxx.f);
			return;
		case CONST_BOOL:
			PRINT(expr->const_expr.b ? "true" : "false");
			return;
		case CONST_POINTER:
			if (expr->const_expr.ptr)
			{
				PRINTF("(void*)(uintptr_t)0x%" PRIx64 "ULL", expr->const_expr.ptr);
			}
			else
			{
				PRINT(c_type_zero_literal(type));
			}
			return;
		case CONST_STRING:
		case CONST_BYTES:
			if (type->type_kind == TYPE_SLICE)
			{
				PRINT("{ .ptr = (void*)");
				c_emit_string_literal(c, expr->const_expr.bytes.ptr, expr->const_expr.bytes.len);
				PRINTF(", .len = %llu }", (unsigned long long)expr->const_expr.bytes.len);
			}
			else if (type->type_kind == TYPE_ARRAY)
			{
				PRINT("{ { ");
				c_emit_string_literal(c, expr->const_expr.bytes.ptr, expr->const_expr.bytes.len);
				PRINT(" } }");
			}
			else
			{
				c_emit_string_literal(c, expr->const_expr.bytes.ptr, expr->const_expr.bytes.len);
			}
			return;
		case CONST_REF:
		{
			Decl *d = expr->const_expr.global_ref;
			d       = c_decl_unwrap(d);
			if (d->decl_kind == DECL_FUNC || c_is_file_global(d))
			{
				PRINTF("(%s)&%s", tname, c_decl_ref(c, d));
			}
			else
			{
				VariableId vid = c_get_or_create_decl_var(c, d);
				PRINTF("(%s)&___var_%d", tname, vid);
			}
			return;
		}
		case CONST_ENUM:
			if (c_type_is_int128(type))
			{
				c_emit_const_int128(c, type, 0, expr->const_expr.enum_val->enum_constant.inner_ordinal);
				return;
			}
			PRINTF("%d", expr->const_expr.enum_val->enum_constant.inner_ordinal);
			return;
		case CONST_FAULT:
			if (expr->const_expr.fault)
			{
				const char *fsym = c_fault_ref(c, expr->const_expr.fault);
				PRINTF("(c3fault_t)&%s", fsym);
			}
			else
			{
				PRINTF("%s", c_type_zero_literal(type));
			}
			return;
		case CONST_INITIALIZER:
			c_emit_const_initializer_rec(c, expr->const_expr.initializer);
			return;
		case CONST_SLICE:
		{
			ConstInitializer *init = expr->const_expr.slice_init;
			if (!init || init->kind == CONST_INIT_ZERO)
			{
				PRINT("{0}");
				return;
			}
			int len           = (int)type_lowering(init->type)->array.len;
			bool prev         = c->in_packed_copy;
			c->in_packed_copy = false;
			PRINTF("{ .ptr = (%s[%d]){ ", c_type_name(c, c_safe_type_lower(type->array.base)), len);
			c_emit_const_elements(c, init);
			PRINTF(" }, .len = %d }", len);
			c->in_packed_copy = prev;
			return;
		}
		default:
			UNREACHABLE_VOID
	}
}

// A C3 constant is `const` in C unless C cannot write its initializer statically: it is then assigned at startup.
static bool c_global_is_c_const(Decl *var)
{
	return var->var.kind == VARDECL_CONST && (!var->var.init_expr || c_can_emit_static_initializer(var->var.init_expr));
}

static void c_emit_global_decl_here(GenContext *c, Decl *var);
static void c_emit_global_def_here(GenContext *c, Decl *var);
static void c_emit_global_fault_def(GenContext *c, Decl *var, const char *linkage);

void c_emit_global_decl(GenContext *c, Decl *var)
{
	ByteBuffer *prev = c_decl_stream_enter(c, c->decl_buffer);
	c_emit_global_decl_here(c, var);
	c->buffer = prev;
}

// Whether C can write the enum's associated values for `param` statically. If not, they are assigned at startup.
bool c_enum_assoc_is_static(Decl *enum_decl, Decl *param)
{
	FOREACH(Decl *, value, enum_decl->enums.values)
	{
		if (!c_can_emit_static_initializer(value->enum_constant.associated[param->var.index])) return false;
	}
	return true;
}

void c_emit_enum_assoc_decl(GenContext *c, Decl *enum_decl, Decl *param)
{
	const char *arr_name = c_get_enum_assoc_name(enum_decl, param);
	if (htable_get(&c->emitted_global_decls, (void *)arr_name)) return;
	htable_set(&c->emitted_global_decls, (void *)arr_name, (void *)1);
	ByteBuffer *prev = c_decl_stream_enter(c, c->decl_buffer);
	ASSERT(param->type);
	Type *ptype      = c_safe_type_lower(param->type);
	c_emit_type_forward_decl(c, ptype);
	PRINTF("extern %s%s %s[%d];\n", c_enum_assoc_is_static(enum_decl, param) ? "const " : "", c_type_name(c, ptype), arr_name, vec_size(enum_decl->enums.values));
	c->buffer = prev;
}

// The fault of an optional global is the symbol `name.f`, as in the LLVM backend: objects of both may share it. An
// internal one is only shared when weak. Otherwise it is `name..f`, as `app.x.f` may also be a function.
static const char *c_global_fault_symbol(Decl *var)
{
	const char *internal = c_get_internal_symbol(var);
	if (internal) return str_printf(decl_should_weaken(var) ? "%s.f" : "%s..f", internal);
	const char *asm_name = c_decl_needs_asm_label(var) ? c_get_decl_asm_name(var) : c_get_decl_name(var);
	bool is_verbatim     = var->extname && var->extname[0] == '\x01';
	const char *prefix   = compiler.platform.object_format == OBJ_FORMAT_MACHO && !is_verbatim ? "_" : "";
	return str_printf("%s%s.f", prefix, asm_name);
}

static void c_emit_global_decl_here(GenContext *c, Decl *var)
{
	if (!var || var->replacement || var->is_template)
	{
		return;
	}
	var = decl_raw(var);
	if (!var || var->decl_kind != DECL_VAR || !c_is_file_global(var))
	{
		return;
	}

	const char *vname = c_get_decl_name(var);
	if (htable_get(&c->emitted_global_decls, (void *)vname))
	{
		return;
	}
	htable_set(&c->emitted_global_decls, (void *)vname, (void *)1);

	bool is_internal = c_global_is_internal(var);
	// A static declaration elsewhere would define a second copy.
	ASSERT(!is_internal || !c->current_module || var->unit->module == c->current_module);
	// C has no declaration of a static thread local that isn't its definition.
	if (is_internal && var->var.is_threadlocal)
	{
		c_emit_global_def_here(c, var);
		c_emit_global_fault_def(c, var, "static ");
		return;
	}

	Type *var_type = c_decl_type(var);
	ASSERT(var_type && var_type->type_kind != TYPE_VOID);

	c_emit_type_forward_decl(c, var_type);
	const char *tname     = c_type_name(c, var_type);
	const char *align_str = c_align_attr_str(var, var_type);
	PRINT(c_decl_export_attrs(var, false));
	const char *linkage = is_internal ? "static " : (decl_may_be_missing(var) ? "extern __c3_weak_extern " : "extern ");
	PRINT(linkage);
	if (c_global_is_c_const(var))
	{
		PRINT("const ");
	}
	if (var->var.is_threadlocal)
	{
		PRINT("__c3_thread_local ");
	}
	PRINTF("%s%s %s", align_str, tname, vname);
	if (c_decl_needs_asm_label(var))
	{
		PRINTF(" __asm__(\"%s\")", c_get_decl_asm_name(var));
	}
	if (!is_internal) PRINT(c_internal_symbol_label(var));
	PRINT(";\n");
	if (is_internal)
	{
		c_emit_global_fault_def(c, var, "static ");
	}
	else if (IS_OPTIONAL(var))
	{
		const char *symbol = c_global_fault_symbol(var);
		PRINTF("%s%sc3fault_t %s __asm__(\"%s\");\n", linkage, var->var.is_threadlocal ? "__c3_thread_local " : "", c_get_global_fault_name(var), symbol);
		if (compiler.platform.os == OS_TYPE_WIN32) PRINTF("__C3_ALTERNATE_NAME(\"%s\", \"%s\")\n", c_get_global_fault_name(var), symbol);
	}
}

void c_emit_global_def(GenContext *c, Decl *var)
{
	if (!var || var->replacement || var->is_template)
	{
		return;
	}
	var = decl_raw(var);
	if (!var || var->decl_kind != DECL_VAR || !c_is_file_global(var))
	{
		return;
	}
	if (var->is_extern || (c_global_is_internal(var) && var->var.is_threadlocal))
	{
		c_emit_global_decl(c, var);
		return;
	}
	c_emit_global_def_here(c, var);
}

static void c_emit_global_fault_def(GenContext *c, Decl *var, const char *linkage)
{
	if (!IS_OPTIONAL(var)) return;
	const char *name = c_get_global_fault_name(var);
	PRINTF("%s%sc3fault_t %s", linkage, var->var.is_threadlocal ? "__c3_thread_local " : "", name);
	if (c_global_is_internal(var))
	{
		PRINT(" = NULL;\n");
		return;
	}
	const char *symbol = c_global_fault_symbol(var);
	PRINTF(" __asm__(\"%s\") = NULL;\n", symbol);
	if (compiler.platform.os == OS_TYPE_WIN32) PRINTF("__C3_ALTERNATE_NAME(\"%s\", \"%s\")\n", symbol, name);
}

static void c_emit_global_def_here(GenContext *c, Decl *var)
{
	const char *vname = c_get_decl_name(var);
	if (htable_get(&c->emitted_global_defs, (void *)vname))
	{
		return;
	}
	htable_set(&c->emitted_global_defs, (void *)vname, (void *)1);

	Type *var_type = c_decl_type(var);
	ASSERT(var_type && var_type->type_kind != TYPE_VOID);

	// The initializer may declare what it references, so it is rendered first.
	ByteBuffer init_buf;
	byte_buffer_init(&init_buf, 0);
	ByteBuffer *prev = c->buffer;
	c->buffer        = &init_buf;
	if (var->var.init_expr && c_can_emit_static_initializer(var->var.init_expr))
	{
		c_emit_const_init_expr(c, var->var.init_expr, var_type);
	}
	else
	{
		PRINT("{0}");
	}
	c->buffer = prev;

	c_emit_type_forward_decl(c, var_type);
	const char *tname     = c_type_name(c, var_type);
	const char *align_str = c_align_attr_str(var, var_type);
	bool is_internal      = c_global_is_internal(var);
	bool is_weak          = !is_internal && decl_should_weaken(var);
	PRINT(c_decl_export_attrs(var, true));
	if (var->attrs_resolved && var->attrs_resolved->section)
	{
		PRINTF("__C3_SECTION_VAR(\"%s\") ", var->attrs_resolved->section);
	}
	if (is_internal) PRINT("static ");
	if (is_weak) PRINT("__c3_linkonce ");
	if (c_global_is_c_const(var))
	{
		PRINT("const ");
	}
	if (var->var.is_threadlocal)
	{
		PRINT("__c3_thread_local ");
	}
	PRINTF("%s%s %s%s = ", align_str, tname, vname, is_internal ? "" : c_internal_symbol_label(var));
	c_write_bytes(c, init_buf.bytes.ptr, init_buf.write_idx);
	PRINT(";\n");
	byte_buffer_free(&init_buf);
	if (is_internal)
	{
		// Defines the fault slot: C has no declaration of a static thread local.
		c_emit_global_decl(c, var);
		return;
	}
	c_emit_global_fault_def(c, var, is_weak ? "__c3_linkonce " : "");
}

static const char *c_method_selector(Decl *method, const char *macro)
{
	uint64_t words[2];
	stable_identifier_hash(method->name, words);
	return str_printf("%s(0x%" PRIx64 "ULL, 0x%" PRIx64 "ULL)", macro, words[1], words[0]);
}

// The C expression finding the function that a call to `method` runs, or NULL.
const char *c_find_method_str(CValue any, Decl *method)
{
	return str_printf("__c3_find_method(___var_%d.typeid, %s)", any.var, c_method_selector(method, "__c3_u128_make"));
}

// Adds an @dynamic method to its type at startup, before any @init. Interface calls find it from there, also those of
// other link units, compiled by either backend.
void c_emit_method_registration(GenContext *c, Decl *method)
{
	const char *fn_name = c_get_decl_name(method);
	const char *type    = c_typeid_ref(c, decl_find_method_target(method)->type);
	const char *prefix  = compiler.platform.object_format == OBJ_FORMAT_MACHO ? "_" : "";
	scratch_buffer_clear();
	scratch_buffer_set_extern_decl_name(method, true);
	const char *symbol = scratch_buffer_copy();
	PRINTF("__c3_linkonce __c3_method_t __c3_method_%s __C3_DOLLAR_SYM(\"%s$ct.dyn.%s\") = { (void *)%s, __C3_METHOD_UNREGISTERED, %s };\n",
	       fn_name, prefix, symbol, fn_name, c_method_selector(method, "__C3_U128_INIT"));
	const char *name = str_printf("__c3_register_%s", fn_name);
	PRINTF("__C3_INIT(1) __C3_STATICS_INIT_FN void %s(void) { __c3_register_method(&%s, &__c3_method_%s); }\n", name, type, fn_name);
	PRINTF("__C3_INIT_ENTRY(%s, \".CRT$XCA00001\")\n\n", name);
	c_add_startup_function(name);
}

#include "c_runtime_header.h"

// The type a typeid's `inner` refers to; NULL when the kind has none.
static Type *c_runtime_type_inner(Type *t)
{
	switch (t->type_kind)
	{
		case TYPE_POINTER:
			return t->pointer;
		case TYPE_SLICE:
		case TYPE_ARRAY:
		case TYPE_FLEXIBLE_ARRAY:
		case ALL_VECTORS:
			return t->array.base;
		case TYPE_ENUM:
			return type_base(t);
		case TYPE_CONSTSET:
		case TYPE_TYPEDEF:
			return type_inline(t);
		case TYPE_BITSTRUCT:
			return t->decl->strukt.container_type->type;
		case TYPE_OPTIONAL:
			return t->optional;
		default:
			return NULL;
	}
}

static void c_add_runtime_type_dep(HTable *emitted_types, Type ***all_types, Type *dep)
{
	if (!dep) return;
	// A typeid referenced by an emitted typeid must exist even when sema did not mark the type live.
	if (!c_type_is_resolved(dep) || !c_type_has_typeid(dep)) return;
	dep = dep->canonical;
	const char *sym = c_typeid_name(dep);
	if (!htable_get(emitted_types, (void *)sym))
	{
		htable_set(emitted_types, (void *)sym, (void *)1);
		vec_add(*all_types, dep);
	}
}

static Type **c_collect_runtime_types(HTable *emitted_types)
{
	htable_init(emitted_types, 4096);
	Type **all_types = NULL;
	c_add_runtime_type_dep(emitted_types, &all_types, type_void);

	// Recorded typeids are referenced by emitted code, so liveness must not filter them.
	bool use_recorded = strip_unused() && c_needed_typeids_vec;
	FOREACH(Type *, t, use_recorded ? c_needed_typeids_vec : compiler.context.type)
	{
		if (!use_recorded && strip_unused() && !t->is_live) continue;
		c_add_runtime_type_dep(emitted_types, &all_types, t);
	}

	for (int i = 0; i < vec_size(all_types); i++)
	{
		c_add_runtime_type_dep(emitted_types, &all_types, type_find_parent_type(all_types[i]));
		c_add_runtime_type_dep(emitted_types, &all_types, c_runtime_type_inner(all_types[i]));
	}

	return all_types;
}

void c_emit_runtime_header(const char *dir)
{
	const char *header_path = file_append_path(dir, "__c3_runtime.h");
	FILE *f                 = file_open_write(header_path);
	if (!f)
	{
		error_exit("Failed to open output runtime header '%s'.", header_path);
	}

	// The runtime header is target neutral text; the target's 128-bit integer alignment comes from C3's layout.
	fprintf(f, "#define __C3_INT128_ALIGN %d\n", (int)type_abi_alignment(type_i128));
	if (compiler.platform.big_endian) fputs("#define __C3_BIG_ENDIAN 1\n", f);
	fwrite(c_runtime_header_boilerplate, 1, c_runtime_header_boilerplate_len, f);

	Type *scalars[] = { type_bool, type_ichar, type_short, type_int, type_long, type_i128, type_float16, type_bfloat, type_float, type_double, type_voidptr };
	for (size_t i = 0; i < ELEMENTLEN(scalars); i++)
	{
		Type *t          = scalars[i];
		const char *name = c_type_name(NULL, t);
		const char *id   = c_sanitize_name(name);
		fprintf(f, "__C3_ASSERT_LAYOUT(sizeof(%s) == %d, %s_size);\n", name, (int)type_size(t), id);
		fprintf(f, "__C3_ASSERT_LAYOUT(__C3_ALIGNOF(%s) == %d, %s_align);\n", name, (int)type_abi_alignment(t), id);
	}
	fprintf(f, "__C3_ASSERT_LAYOUT(sizeof(int) == %d, c_int_size);\n", (int)type_size(type_cint));
	fprintf(f, "__C3_ASSERT_LAYOUT(sizeof(long) == %d, c_long_size);\n\n", compiler.platform.width_c_long / 8);

	// The C compiler must build for the target, as C3 chose the stdlib's platform code and every layout for it.
	const char *arch = NULL;
	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_X86: arch = "defined(__i386__) || defined(_M_IX86)"; break;
		case ARCH_TYPE_X86_64: arch = "defined(__x86_64__) || defined(_M_X64)"; break;
		case ARCH_TYPE_AARCH64: arch = "defined(__aarch64__) || defined(_M_ARM64)"; break;
		case ARCH_TYPE_ARM:
		case ARCH_TYPE_THUMB: arch = "defined(__arm__) || defined(_M_ARM)"; break;
		case ARCH_TYPE_RISCV32: arch = "defined(__riscv) && __riscv_xlen == 32"; break;
		case ARCH_TYPE_RISCV64: arch = "defined(__riscv) && __riscv_xlen == 64"; break;
		case ARCH_TYPE_WASM32: arch = "defined(__wasm32__)"; break;
		case ARCH_TYPE_WASM64: arch = "defined(__wasm64__)"; break;
		case ARCH_TYPE_XTENSA: arch = "defined(__XTENSA__) || defined(__xtensa__)"; break;
		case ARCH_TYPE_AVR: arch = "defined(__AVR__)"; break;
		default: break;
	}
	const char *os = NULL;
	switch (compiler.platform.os)
	{
		case OS_TYPE_LINUX: os = "defined(__linux__)"; break;
		case OS_TYPE_ANDROID: os = "defined(__ANDROID__)"; break;
		case OS_TYPE_WIN32: os = "defined(_WIN32)"; break;
		case OS_DARWIN_TYPES: os = "defined(__APPLE__)"; break;
		case OS_TYPE_FREEBSD: os = "defined(__FreeBSD__)"; break;
		case OS_TYPE_NETBSD: os = "defined(__NetBSD__)"; break;
		case OS_TYPE_OPENBSD: os = "defined(__OpenBSD__)"; break;
		case OS_TYPE_EMSCRIPTEN: os = "defined(__EMSCRIPTEN__)"; break;
		case OS_TYPE_WASI: os = "defined(__wasi__)"; break;
		default: break;
	}
	if (arch) fprintf(f, "#if !(%s)\n#error \"C3: the C compiler doesn't build for the target's architecture (%s)\"\n#endif\n", arch, compiler.platform.target_triple);
	if (os) fprintf(f, "#if !(%s)\n#error \"C3: the C compiler doesn't build for the target's OS (%s)\"\n#endif\n", os, compiler.platform.target_triple);
	fputs("\n", f);

	// Named after the output, as another C3 library in the same program has its own.
	const char *name = c_sanitize_name(compiler.build.output_name ? compiler.build.output_name : compiler.build.name ? compiler.build.name : "c3");
	fprintf(f, "#if defined(__C3_UNORDERED_STRUCTORS)\n#define __C3_RUN_INITS __c3_run_inits_%s\n#define __C3_RUN_FINIS __c3_run_finis_%s\n", name, name);
	fputs("void __C3_RUN_INITS(void);\nvoid __C3_RUN_FINIS(void);\n#endif\n\n", f);

	// Program specific declarations go in the files using them, keeping this header constant.
	const char *void_symbol = c_typeid_asm_name(type_void);
	fprintf(f, "extern c3type_info_t __c3_typeid_void __C3_DOLLAR_SYM(\"%s\");\n%s\n", void_symbol, c_shared_name("__c3_typeid_void", void_symbol));

	fclose(f);
}

static int c_enum_name_count(Type *type)
{
	return type->type_kind == TYPE_ENUM ? (int)vec_size(type->decl->enums.values) : 0;
}

GenContext *c_emit_runtime_c(const char *dir)
{
	const char *base_name  = "__c3_runtime";
	const char *c_filename = file_append_path(dir, "__c3_runtime.c");
	FILE *f                = file_open_write(c_filename);
	if (!f)
	{
		error_exit("Failed to open output runtime C file '%s'.", c_filename);
	}

	GenContext *c = cmalloc(sizeof(GenContext));
	*c            = (GenContext){
	    .file            = f,
	    .base_name       = base_name,
	    .c_filename      = c_filename,
	    .object_filename = file_append_path(dir, str_printf("%s%s", base_name, get_object_extension())),
	    .current_module  = NULL,
	};

	fputs("/* Generated by C3 Compiler */\n", f);
	fputs("#include \"__c3_runtime.h\"\n\n", f);
	fputs("#if defined(__TINYC__)\n__attribute__((weak, visibility(\"hidden\"))) void *__dso_handle = (void *)&__dso_handle;\n#endif\n\n", f);

	HTable emitted_types;
	Type **all_types = c_collect_runtime_types(&emitted_types);

	// parentof and inner refer to each other. An enum's names are part of its type info, so it has a type of its own here.
	FOREACH(Type *, t, all_types)
	{
		if (t->type_kind == TYPE_VOID) continue;
		const char *sym       = c_typeid_name(t);
		const char *type_name = "c3type_info_t";
		if (c_enum_name_count(t))
		{
			type_name = str_printf("struct %s", sym);
			fprintf(f, "%s { __C3_TYPE_INFO_FIELDS c3string_t names[%d]; };\n", type_name, c_enum_name_count(t));
		}
		const char *symbol = c_typeid_asm_name(t);
		fprintf(f, "extern %s %s __C3_DOLLAR_SYM(\"%s\");\n%s", type_name, sym, symbol, c_shared_name(sym, symbol));
	}

	FOREACH(Type *, t, all_types)
	{
		const char *sym   = c_typeid_name(t);
		Type *parent_type = type_find_parent_type(t);
		Type *inner_type  = c_runtime_type_inner(t);
		int name_count    = c_enum_name_count(t);

		size_t len = 0;
		switch (t->type_kind)
		{
			case TYPE_ARRAY:
			case ALL_VECTORS:
				len = t->array.len;
				break;
			case TYPE_ENUM:
			case TYPE_CONSTSET:
				len = vec_size(t->decl->enums.values);
				break;
			case TYPE_STRUCT:
			case TYPE_UNION:
				len = vec_size(t->decl->strukt.members);
				break;
			default:
				break;
		}

		fprintf(f, "__c3_linkonce %s%s %s = { .kind = %d, .parentof = %s%s, .size = %zu, .inner = %s%s, .len = %zu",
		        name_count ? "struct " : "", name_count ? sym : "c3type_info_t", c_shared_def(sym), type_get_introspection_kind(t->type_kind),
		        parent_type ? "(c3typeid_t)&" : "NULL", parent_type ? c_typeid_name(parent_type) : "", (size_t)type_size(t),
		        inner_type ? "(c3typeid_t)&" : "NULL", inner_type ? c_typeid_name(inner_type) : "", len);
		if (name_count) fputs(", .names = { ", f);
		for (int i = 0; i < name_count; i++)
		{
			const char *name = t->decl->obfuscate ? str_printf(".enum.%d", i) : t->decl->enums.values[i]->name;
			fprintf(f, "%s{ \"%s\", %zu }", i ? ", " : "", name, strlen(name));
		}
		fputs(name_count ? " } };\n" : " };\n", f);
	}

	HTable emitted_fault_defs;
	htable_init(&emitted_fault_defs, 1024);
	FOREACH(Module *, mod, compiler.context.module_list)
	{
		FOREACH(CompilationUnit *, unit, mod->units)
		{
			FOREACH(Decl *, d, unit->faults)
			{
				if (!d || d->decl_kind != DECL_FAULT || (strip_unused() && !d->is_live))
				{
					continue;
				}
				const char *sym = c_fault_symbol_name(d);
				if (htable_get(&emitted_fault_defs, (void *)sym))
				{
					continue;
				}
				htable_set(&emitted_fault_defs, (void *)sym, (void *)1);

				const char *module_name = d->unit->module->name->module;
				const char *last        = strrchr(module_name, ':');
				const char *new_name    = str_printf("%s::%s", last ? last + 1 : module_name, d->name);
				if (d->obfuscate) new_name = "<FAULT>";
				fprintf(f, "__c3_linkonce const c3string_t %s __asm__(\"%s\") = { \"%s\", %zu };\n", c_shared_def(sym), c_fault_asm_name(d), new_name, strlen(new_name));
			}
		}
	}
	fputs("\n", f);
	if (compiler.build.single_module != SINGLE_MODULE_ON) c_emit_unordered_structors(c, NULL);
	c->c_file_size = (size_t)ftell(f);
	fclose(f);
	return c;
}