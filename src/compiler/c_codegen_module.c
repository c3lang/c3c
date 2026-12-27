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
				PRINTF("{ 0x%04X }", (unsigned)c_float_const_bits(type, expr->const_expr.fxx.f));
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
				PRINTF("(c3fault_t)%s", fsym);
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
	PRINT(is_internal ? "static " : "extern ");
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
	PRINT(";\n");
	if (is_internal)
	{
		c_emit_global_fault_def(c, var, "static ");
	}
	else if (IS_OPTIONAL(var))
	{
		PRINTF("extern %sc3fault_t %s__f;\n", var->var.is_threadlocal ? "__c3_thread_local " : "", vname);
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
	PRINTF("%s%sc3fault_t %s__f = NULL;\n", linkage, var->var.is_threadlocal ? "__c3_thread_local " : "", c_get_decl_name(var));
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
	PRINTF("%s%s %s = ", align_str, tname, vname);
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

typedef struct
{
	Decl *dyn_fn;
	Decl ***out_impls;
} DynamicImplSearch;

static void c_find_dyn_impl_visitor(GenContext *c, Decl *m, void *ud)
{
	(void)c;
	DynamicImplSearch *search = (DynamicImplSearch *)ud;
	Decl *dyn_fn              = search->dyn_fn;
	if (!m || m->decl_kind != DECL_FUNC || !m->name)
	{
		return;
	}
	// As in LLVM, only `@dynamic` methods can be reached through dynamic dispatch.
	if (m->func_decl.attr_interface_method || !m->func_decl.attr_dynamic)
	{
		return;
	}
	if (strcmp(m->name, dyn_fn->name) != 0)
	{
		return;
	}
	if (strip_unused() && !m->is_live)
	{
		return;
	}

	Signature *dyn_sig  = &dyn_fn->func_decl.signature;
	Signature *m_sig    = &m->func_decl.signature;
	int dyn_param_count = vec_size(dyn_sig->params);
	if (vec_size(m_sig->params) != dyn_param_count)
	{
		return;
	}

	Type *dyn_rtype = c_safe_type_lower(typeget(dyn_sig->rtype));

	Type *m_rtype   = c_safe_type_lower(typeget(m_sig->rtype));

	if (m_rtype != dyn_rtype && strcmp(c_type_name(NULL, m_rtype), c_type_name(NULL, dyn_rtype)) != 0)
	{
		return;
	}
	// The lowered types drop the optional, which changes how the function returns.
	if (c_signature_ret(m_sig).optional != c_signature_ret(dyn_sig).optional)
	{
		return;
	}

	for (int p_i = 1; p_i < dyn_param_count; p_i++)
	{
		Type *pt1 = c_decl_type(dyn_sig->params[p_i]);
		Type *pt2 = c_decl_type(m_sig->params[p_i]);
		if (pt1 != pt2 && strcmp(c_type_name(NULL, pt1), c_type_name(NULL, pt2)) != 0)
		{
			return;
		}
	}

	FOREACH(Decl *, existing, *(search->out_impls))
	{
		if (existing == m)
		{
			return;
		}
	}
	vec_add(*(search->out_impls), m);
}

static void c_emit_dynamic_dispatcher_here(GenContext *c, Decl *dyn_fn);

void c_emit_dynamic_dispatcher(GenContext *c, Decl *dyn_fn)
{
	ByteBuffer *prev = c->buffer;
	if (c->dispatch_buffer) c->buffer = c->dispatch_buffer;
	c_emit_dynamic_dispatcher_here(c, dyn_fn);
	c->buffer = prev;
}

static void c_emit_dynamic_dispatcher_here(GenContext *c, Decl *dyn_fn)
{
	if (!dyn_fn || !dyn_fn->name)
	{
		return;
	}
	dyn_fn = c_decl_unwrap(dyn_fn);
	if (!dyn_fn || !dyn_fn->name)
	{
		return;
	}

	const char *fn_decl_name = c_get_decl_name(dyn_fn);
	const char *disp_name    = c_intern(str_printf("__c3_dyn_%s", fn_decl_name));
	if (htable_get(&c->decl_names, (void *)disp_name))
	{
		return;
	}
	htable_set(&c->decl_names, (void *)disp_name, (void *)1);

	Decl **impls             = NULL;
	DynamicImplSearch search = {.dyn_fn = dyn_fn, .out_impls = &impls};
	// The method may be called through an interface inheriting from an unused one.
	c->traverse_unused_interfaces = true;
	c_traverse_all_modules(c, c_find_dyn_impl_visitor, &search);
	c->traverse_unused_interfaces = false;

	FOREACH(Decl *, impl, impls)
	{
		c_emit_function_decl(c, impl);
	}

	const char *resolve_name = c_intern(str_printf("__c3_dyn_resolve_%s", fn_decl_name));
	htable_set(&c->decl_names, (void *)resolve_name, (void *)1);

	PRINTF("static inline void *%s(c3typeid_t ___typeid) {\n", resolve_name);
	PRINTF("\tif (!___typeid) { return NULL; }\n");
	PRINTF("\tfor (c3typeid_t ___t = ___typeid; ___t != NULL; ___t = ___t->parentof) {\n");
	FOREACH(Decl *, impl, impls)
	{
		Type *target_type        = c_get_method_target_type(impl);
		const char *impl_fn_name = c_get_decl_name(impl);
		if (target_type)
		{
			const char *tsym = c_typeid_ref(c, target_type);
			PRINTF("\t\tif (___t == (c3typeid_t)&%s) { return (void *)&%s; }\n", tsym, impl_fn_name);
		}
	}
	PRINTF("\t}\n");
	PRINTF("\treturn NULL;\n");
	PRINTF("}\n\n");

	Signature *sig = &dyn_fn->func_decl.signature;
	CRet ret       = c_signature_ret(sig);
	// An optional value is written through ___ret_out, forwarded in front of self.
	const char *ret_kw  = (ret.optional || ret.value) ? "return " : "";
	const char *ret_out = (ret.optional && ret.value) ? "___ret_out, " : "";
	int param_count    = vec_size(sig->params);
	const char **names = NULL;
	// The arguments forwarded after self: zero sized parameters are not passed.
	const char *args = "";
	for (int i = 0; i < param_count; i++)
	{
		vec_add(names, i ? str_printf("___p%d", i) : "___self");
		Type *ptype = c_decl_type(sig->params[i]);
		if (!i || (c_type_is_resolved(ptype) && type_size(ptype) == 0)) continue;
		args = str_printf(c_param_is_split(ptype) ? "%s, ___p%d_ptr, ___p%d_len" : "%s, ___p%d", args, i, i);
	}
	PRINTF("static inline %s {\n", c_signature_str(c, sig, disp_name, (CSigOpts){ .names = names, .self_type = type_any }));

	for (int pass = 0; pass < 2; pass++)
	{
		FOREACH(Decl *, impl, impls)
		{
			Type *target_type = c_get_method_target_type(impl);
			c_emit_type_forward_decl(c, target_type);
			Signature *m_sig  = &impl->func_decl.signature;
			Decl *first_p     = (m_sig->params && vec_size(m_sig->params) > 0) ? m_sig->params[0] : NULL;
			Type *first_ptype = first_p ? c_decl_type(first_p) : NULL;
			if (first_ptype)
			{
				c_emit_type_forward_decl(c, first_ptype);
			}
			bool pass_by_val     = first_ptype && !type_is_pointer(first_ptype) && !c_param_by_ref(first_ptype);
			const char *self_arg = pass_by_val
			                           ? str_printf("*(%s*)___self.ptr", c_type_name(c, first_ptype))
			                           : str_printf(c_param_by_ref(first_ptype) ? "(%s*)___self.ptr" : "(%s)___self.ptr", c_type_name(c, first_ptype));

			const char *tsym         = c_typeid_ref(c, target_type);
			const char *impl_fn_name = c_get_decl_name(impl);
			if (pass == 0)
			{
				PRINTF("\tif ((c3typeid_t)___self.typeid == (c3typeid_t)&%s) {\n", tsym);
			}
			else
			{
				PRINTF("\tif (__c3_type_matches((c3typeid_t)___self.typeid, (c3typeid_t)&%s)) {\n", tsym);
			}
			PRINTF("\t\t%s%s(%s%s%s);\n", ret_kw, impl_fn_name, ret_out, self_arg, args);
			if (!ret_kw[0]) PRINT("\t\treturn;\n");
			PRINTF("\t}\n");
		}
	}

	// Unreachable: the call checks first (c_emit_call_expr), with its location.
	const char *saved_name = c->cur_func_name;
	c->cur_func_name       = dyn_fn->name;
	c_emit_panic_fn(c, PANIC_FN_NO_METHOD, dyn_fn->loc, &dyn_fn->name, NULL);
	c->cur_func_name = saved_name;
	if (ret.optional)
	{
		PRINT("\treturn NULL;\n");
	}
	else if (ret.value)
	{
		PRINTF("\treturn (%s)%s;\n", c_type_name(c, ret.value), c_type_zero_literal(ret.value));
	}
	PRINTF("}\n\n");
}

#include "c_runtime_header.h"

// The parent (inline base) and inner (pointee, element, ...) types a typeid refers to; NULL when the kind has none.
static void c_get_runtime_type_dependencies(Type *t, Type **out_parent, Type **out_inner)
{
	Type *parent = NULL;
	if (t->type_kind == TYPE_TYPEDEF)
	{
		parent = t->decl->distinct->type;
	}
	else if (t->type_kind == TYPE_CONSTSET && t->decl->is_substruct)
	{
		parent = t->decl->enums.type_info->type;
	}
	else if (t->type_kind == TYPE_STRUCT && t->decl->is_substruct)
	{
		parent = t->decl->strukt.members[0]->type;
	}

	Type *inner = NULL;
	switch (t->type_kind)
	{
		case TYPE_POINTER:
			inner = t->pointer;
			break;
		case TYPE_SLICE:
		case TYPE_ARRAY:
		case TYPE_VECTOR:
		case TYPE_SIMD_VECTOR:
			inner = t->array.base;
			break;
		case TYPE_ENUM:
		case TYPE_CONSTSET:
			inner = enum_inner_type(t);
			break;
		case TYPE_TYPEDEF:
			inner = t->decl->distinct->type;
			break;
		case TYPE_BITSTRUCT:
			inner = t->decl->strukt.container_type->type;
			break;
		case TYPE_OPTIONAL:
			inner = t->optional;
			break;
		default:
			break;
	}

	if (out_parent) *out_parent = parent;
	if (out_inner) *out_inner = inner;
}

static void c_add_runtime_type_dep(HTable *emitted_types, Type ***all_types, Type *dep)
{
	if (!dep) return;
	// A typeid referenced by an emitted typeid must exist even when sema did not mark the type live.
	if (!c_type_is_resolved(dep) || !c_type_has_typeid(dep)) return;
	dep = c_unwrap_alias(dep);
	const char *sym = c_typeid_name(dep);
	if (strcmp(sym, "__c3_typeid_void") == 0) return;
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

	// Recorded typeids are referenced by emitted code, so liveness must not filter them.
	bool use_recorded = strip_unused() && c_needed_typeids_vec;
	FOREACH(Type *, t, use_recorded ? c_needed_typeids_vec : compiler.context.type)
	{
		if (!use_recorded && strip_unused() && !t->is_live) continue;
		c_add_runtime_type_dep(emitted_types, &all_types, t);
	}

	for (int i = 0; i < vec_size(all_types); i++)
	{
		Type *t = all_types[i];
		Type *parent = NULL;
		Type *inner  = NULL;
		c_get_runtime_type_dependencies(t, &parent, &inner);
		c_add_runtime_type_dep(emitted_types, &all_types, parent);
		c_add_runtime_type_dep(emitted_types, &all_types, inner);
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
	fputs("extern const c3type_info_t __c3_typeid_void;\n\n", f);

	fclose(f);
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
	fputs("__c3_linkonce const c3type_info_t __c3_typeid_void = { .kind = 0, .parentof = NULL, .dtable = NULL, .size = 0, .inner = NULL, .len = 0, .name = \"void\", .names = NULL };\n", f);

	HTable emitted_types;
	Type **all_types = c_collect_runtime_types(&emitted_types);

	// parentof and inner refer to each other.
	FOREACH(Type *, t, all_types)
	{
		const char *sym = c_typeid_name(t);
		if (strcmp(sym, "__c3_typeid_void") == 0) continue;
		fprintf(f, "extern const c3type_info_t %s;\n", sym);
	}

	FOREACH(Type *, t, all_types)
	{
		const char *sym = c_typeid_name(t);
		if (strcmp(sym, "__c3_typeid_void") == 0)
		{
			continue;
		}
		int kind               = type_get_introspection_kind(c_unwrap_alias(t)->type_kind);
		Type *parent_type = NULL;
		Type *inner_type  = NULL;
		c_get_runtime_type_dependencies(t, &parent_type, &inner_type);
		const char *parent_sym = parent_type ? str_printf("&%s", c_typeid_name(parent_type)) : "NULL";
		const char *inner_sym  = inner_type  ? str_printf("&%s", c_typeid_name(inner_type))  : "NULL";
		size_t sz              = c_get_type_size(t);

		size_t len = 0;
		if (c_type_is_vec_or_arr(t))
		{
			len = (size_t)t->array.len;
		}
		else if ((t->type_kind == TYPE_ENUM || t->type_kind == TYPE_CONSTSET) && t->decl && t->decl->enums.values)
		{
			len = (size_t)vec_size(t->decl->enums.values);
		}

		const char *name_str = t->name ? t->name : "anon";
		int val_count        = (t->type_kind == TYPE_ENUM && t->decl && t->decl->enums.values && !t->decl->obfuscate)
		                           ? vec_size(t->decl->enums.values)
		                           : 0;

		fprintf(f, "__c3_linkonce const c3type_info_t %s = { .kind = %d, .parentof = (const struct c3type_info__ *)%s, .dtable = NULL, .size = %zu, .inner = (const struct c3type_info__ *)%s, .len = %zu, .name = \"%s\", .names = ",
		        sym, kind, parent_sym, sz, inner_sym, len, name_str);
		if (!val_count)
		{
			fputs("NULL };\n", f);
			continue;
		}
		fputs("(const c3string_t[]){ ", f);
		FOREACH_IDX(i, Decl *, ev, t->decl->enums.values)
		{
			fprintf(f, "%s{ \"%s\", %zu }", i ? ", " : "", ev->name, strlen(ev->name));
		}
		fputs(" } };\n", f);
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
				fprintf(f, "__c3_linkonce const char %s[] = \"%s\";\n", sym, new_name);
			}
		}
	}
	fputs("\n", f);
	if (compiler.build.single_module != SINGLE_MODULE_ON) c_emit_unordered_structors(c, NULL);
	c->c_file_size = (size_t)ftell(f);
	fclose(f);
	return c;
}