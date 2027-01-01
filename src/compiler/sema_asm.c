// Copyright (c) 2022-2026 Christoffer Lerno and contributors. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.

#include "sema_internal.h"
#include "compiler/asm/aarch64.h"
#include "compiler/asm/x86.h"
#include "compiler/asm/riscv.h"


#define MAX_ASM_OPERANDS 256

static inline bool sema_check_asm_arg(SemaContext *context, AsmInlineBlock *block, AsmInstruction *instr, AsmArgType *arg_type, Expr *expr);
static inline bool sema_analyse_asm_instruction(SemaContext *context, AsmInlineBlock *block, Ast *asm_stmt);

// Add a single clobber to a block.
static inline void sema_add_clobber(AsmInlineBlock *block, int index)
{
	clobbers_add(&block->clobbers, index);
}

// Add a full clobber mask to the clobbers.
static inline void sema_add_clobbers(AsmInlineBlock *block, Clobbers *clobbers)
{
	for (int i = 0; i < CLOBBER_FLAG_ELEMENTS; i++)
	{
		block->clobbers.mask[i] |= clobbers->mask[i];
	}
}


static bool asm_reg_is_stack_pointer(AsmRegister *reg)
{
	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_X86:
		case ARCH_TYPE_X86_64:
			return reg->clobber_index == X86_RSP;
		case ARCH_TYPE_RISCV32:
		case ARCH_TYPE_RISCV64:
			return reg->clobber_index == RISCV_X2;
		default:
			// The index is shared with the zero register.
			return str_eq(reg->name, "$sp");
	}
}

// Pushing overwrites locals in the red zone, and LLVM saves rbp by pushing it before the asm.
static bool sema_check_asm_stack(SemaContext *context, Ast *stmt, SourceLocId loc)
{
	if (context->call_env.is_naked_fn) return true;
	uint64_t clobbers = stmt->asm_block_stmt.block->clobbers.mask[0];
	if (!asm_target_is_x86())
	{
		if (!(clobbers & 1ULL << (asm_target_is_aarch64() ? AARCH64_R29 : RISCV_X8))) return true;
		sema_error_at(context, loc, "The frame pointer may only be changed in '@naked' functions, as it may be needed to find local variables.");
		return false;
	}
	if (stmt->asm_block_stmt.is_aligned || !(clobbers & (1ULL << X86_RSP | 1ULL << X86_RBP))) return true;
	sema_error_at(context, loc, "Changing the stack or frame pointer requires 'asm @align', as it may otherwise overwrite local variables.");
	return false;
}

static AsmArgBits asm_address_bits(void)
{
	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_X86:
		case ARCH_TYPE_RISCV32: return ARG_BITS_32;
		case ARCH_TYPE_X86_64:  return ARG_BITS_32 | ARG_BITS_64;
		default:                return ARG_BITS_64;
	}
}


static inline Type *max_supported_imm_int(bool is_signed, AsmArgType *arg)
{
	// We don't support i128 as imm ints as no targets do.
	int ibits = arg_bits_max(arg->imm_arg_ibits, 64);
	int ubits = arg_bits_max(arg->imm_arg_ubits, 64);
	if (!ibits && !ubits) return NULL;
	if (!ubits || (is_signed && ibits)) return type_int_signed_by_bitsize(next_highest_power_of_2(ibits));
	return type_int_unsigned_by_bitsize(next_highest_power_of_2(ubits));
}

static inline Ast *sema_asm_find_label(AsmInlineBlock *block, const char *name)
{
	FOREACH(Ast *, label, block->labels)
	{
		if (label->asm_label == name) return label;
	}
	return NULL;
}

/**
 * Add the use of an operand, a variable uses the same operand for the entire block. decl is NULL for expressions.
 */
static bool sema_asm_add_operand(SemaContext *context, AsmInlineBlock *block, AsmArgType *arg_type, Expr *expr, Decl *decl)
{
	// The compiler may use any register or the stack to pass an operand, which isn't saved in a naked function.
	if (context->call_env.is_naked_fn && expr->expr_asm_arg.kind != ASM_ARG_SYMBOL)
	{
		RETURN_SEMA_ERROR(expr, "Variables and expressions can't be used in the asm of a '@naked' function.");
	}
	ExprAsmArg *arg = &expr->expr_asm_arg;
	bool is_read = !arg_type->is_write || arg_type->is_readwrite;
	AsmOperand *operand = NULL;
	FOREACH_IDX(i, AsmOperand *, other, block->operands)
	{
		// Anything already written may not share a register with something that is still used, like a value or an address.
		if (other->is_output && (is_read || arg->kind == ASM_ARG_MEMVAR)) other->early_clobber = true;
		if (!decl || other->decl != decl || other->kind != arg->kind) continue;
		operand = other;
		arg->index = i;
	}
	if (!operand)
	{
		arg->index = vec_size(block->operands);
		if (arg->index == MAX_ASM_OPERANDS) RETURN_SEMA_ERROR(expr, "Too many operands in the asm block.");
		operand = CALLOCS(AsmOperand);
		operand->kind = arg->kind;
		operand->expr_id = arg->expr_id;
		operand->decl = decl;
		vec_add(block->operands, operand);
	}
	if (is_read && (!operand->is_output || arg->kind == ASM_ARG_MEMVAR)) operand->is_input = true;
	if (arg_type->is_write)
	{
		operand->is_output = operand->is_changed = true;
		if (arg_type->is_early_clobber) operand->early_clobber = true;
	}
	return true;
}
static inline bool sema_asm_imm_fits(Int i, AsmArgType *arg_type)
{
	// There are no targets with more than 64 bit immediates.
	int ibits = arg_bits_max(arg_type->imm_arg_ibits, 64);
	int ubits = arg_bits_max(arg_type->imm_arg_ubits, 64);
	// 64 bit instructions sign extend smaller immediates.
	if (!i.i.high && ibits && (arg_type->ireg_bits & ARG_BITS_64) && i.i.low >= (uint64_t)(INT64_MIN >> (64 - ibits))) return true;
	if (int_is_neg(i)) return ibits && int_fits(i, TYPE_I64) && int_to_i64(i) >= INT64_MIN >> (64 - ibits);
	if (i.i.high) return false;
	if (ubits && i.i.low <= UINT64_MAX >> (64 - ubits)) return true;
	return ibits && i.i.low <= (uint64_t)INT64_MAX >> (64 - ibits);
}

static inline bool sema_check_asm_arg_const_int(SemaContext *context, AsmInstruction *instr, AsmArgType *arg_type, Expr *expr, Expr *int_expr)
{
	Int i = int_expr->const_expr.ixx;
	Type *type = max_supported_imm_int(type_kind_is_signed(i.type), arg_type);
	if (!type)
	{
		RETURN_SEMA_ERROR(expr, "'%s' does not support a direct integer constant here.", instr->name);
	}
	if (!sema_asm_imm_fits(i, arg_type))
	{
		RETURN_SEMA_ERROR(expr, "'%s' expected %s limited to %d bits.", instr->name, type_quoted_error_string(type),
				  arg_bits_max(type_is_signed(type) ? arg_type->imm_arg_ibits : arg_type->imm_arg_ubits, 64));
	}
	expr->expr_asm_arg.kind = ASM_ARG_INT;
	expr->expr_asm_arg.is_neg = int_is_neg(i);
	expr->expr_asm_arg.value = i.i.low;
	expr->type = type;
	return true;
}

static inline bool sema_check_asm_address_reg(SemaContext *context, AsmInlineBlock *block, AsmInstruction *instr, bool is_write, Expr *expr, int *bits)
{
	AsmArgType address_type = { .ireg_bits = asm_address_bits() }; // NOLINT
	switch (expr->expr_asm_arg.kind)
	{
		case ASM_ARG_REG:
		{
			AsmRegister *reg = asm_reg_by_name(&compiler.platform, expr->expr_asm_arg.reg.name);
			if (reg && !(reg->bits & address_type.ireg_bits)) RETURN_SEMA_ERROR(expr, "'%s' has the wrong size to be used in an address.", reg->name);
			break;
		}
		case ASM_ARG_REGVAR:
		case ASM_ARG_MEMADDR:
			break;
		default:
			RETURN_SEMA_ERROR(expr, "A register was expected here.");
	}
	if (!sema_check_asm_arg(context, block, instr, &address_type, expr)) return false;
	if (expr->expr_asm_arg.kind == ASM_ARG_VALUE && is_write)
	{
		AsmOperand *operand = block->operands[expr->expr_asm_arg.index];
		Decl *decl = operand->decl;
		if (decl && decl->decl_kind == DECL_VAR && decl->var.kind == VARDECL_CONST) RETURN_SEMA_ERROR(expr, "A constant can't be written to.");
		operand->is_changed = true;
	}
	*bits = expr->expr_asm_arg.kind == ASM_ARG_REG
		? arg_bits_max(expr->expr_asm_arg.reg.ref->bits, 0)
		: (int)type_bit_size(expr->type);
	return true;
}

INLINE bool asm_is_stack_pointer(Expr *expr)
{
	return expr->expr_asm_arg.kind == ASM_ARG_REG && asm_reg_is_stack_pointer(expr->expr_asm_arg.reg.ref);
}
// This is an argument [rdx + rsi * 2 + 1] etc
static inline bool sema_check_asm_arg_addr(SemaContext *context, AsmInlineBlock *block, AsmInstruction *instr, AsmArgType *arg_type, Expr *expr)
{
	if (!arg_type->is_address)
	{
		RETURN_SEMA_ERROR(expr, "An address cannot appear in this slot.");
	}
	ExprAsmArg *asm_arg = &expr->expr_asm_arg;
	Expr *base = exprptr(asm_arg->base);
	int base_bits;
	if (!sema_check_asm_address_reg(context, block, instr, arg_type->is_write, base, &base_bits)) return false;
	if (base->expr_asm_arg.kind == ASM_ARG_REGVAR)
	{
		Decl *decl = block->operands[base->expr_asm_arg.index]->decl;
		if (arg_type->is_write && decl->var.in_param && !decl->var.out_param)
		{
			RETURN_SEMA_ERROR(base, "'in' parameters may not be assigned to.");
		}
		if ((!arg_type->is_write || arg_type->is_readwrite) && decl->var.out_param && !decl->var.in_param)
		{
			RETURN_SEMA_ERROR(base, "'out' parameters may not be read.");
		}
	}
	bool is_x86 = asm_target_is_x86();
	Expr *index = exprptrzero(asm_arg->idx);
	if (index)
	{
		if (asm_target_is_riscv())
		{
			RETURN_SEMA_ERROR(index, "RISC-V addresses can't have an index, only a constant offset.");
		}
		int index_bits;
		if (!sema_check_asm_address_reg(context, block, instr, arg_type->is_write, index, &index_bits)) return false;
		if (base_bits != index_bits)
		{
			RETURN_SEMA_ERROR(expr, "The index register size (%d) does not match the base register size (%d).", index_bits, base_bits);
		}
		switch (asm_arg->offset_type)
		{
			case ASM_SCALE_1:
			case ASM_SCALE_2:
			case ASM_SCALE_4:
			case ASM_SCALE_8:
				break;
			case ASM_SCALE_SHL:
				// The parser places the shift in the offset
				if (asm_arg->offset < 0 || asm_arg->offset > 3) RETURN_SEMA_ERROR(expr, "The index may only be shifted by 0-3.");
				asm_arg->offset_type = ASM_SCALE_1 + (AsmOffsetType)asm_arg->offset;
				asm_arg->offset = 0;
				break;
			default:
				RETURN_SEMA_ERROR(expr, "The index can't be shifted right on this target.");
		}
		if (asm_arg->neg_idx) RETURN_SEMA_ERROR(expr, "The index can't be subtracted on this target.");
		if (is_x86 && asm_is_stack_pointer(index))
		{
			if (asm_arg->offset_type != ASM_SCALE_1 || asm_is_stack_pointer(base))
			{
				RETURN_SEMA_ERROR(index, "The stack pointer can't be used as an index.");
			}
			ExprId old_base = asm_arg->base;
			asm_arg->base = asm_arg->idx;
			asm_arg->idx = old_base;
		}
	}

	block->clobbers.memory = true;

	int64_t offset = asm_arg->offset;
	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_RISCV32:
		case ARCH_TYPE_RISCV64:
			if (offset < 0 || offset > (asm_arg->neg_offset ? -INT12_MIN : INT12_MAX))
			{
				RETURN_SEMA_ERROR(expr, "RISC-V offset limited to 12-bits signed.");
			}
			break;
		case ARCH_TYPE_X86:
		case ARCH_TYPE_X86_64:
			if (offset < 0 || offset > (asm_arg->neg_offset ? -(int64_t)INT32_MIN : INT32_MAX))
			{
				RETURN_SEMA_ERROR(expr, "The offset is limited to 32 bits signed.");
			}
			break;
		default:
			if (offset && index) RETURN_SEMA_ERROR(expr, "An address can't have both an index and an offset on this target.");
			break;
	}
	return true;
}

// Check if this argument is a valid register
static inline bool sema_check_asm_arg_reg(SemaContext *context, AsmInlineBlock *block, AsmArgType *arg_type, Expr *expr)
{
	const char *name = expr->expr_asm_arg.reg.name;
	AsmRegister *reg = expr->expr_asm_arg.reg.ref = asm_reg_by_name(&compiler.platform, name);
	if (!reg) RETURN_SEMA_ERROR(expr, "Expected a valid register name.");
	bool is_valid = false;
	// Does the instruction allow a register of this size?
	switch (reg->type)
	{
		case ASM_REG_INT:
			is_valid = (arg_type->ireg_bits & reg->bits) != 0;
			break;
		case ASM_REG_FLOAT:
			is_valid = (arg_type->float_bits & reg->bits) != 0;
			break;
		case ASM_REG_CTRL:
			is_valid = arg_type->is_ctrl;
			break;
		case ASM_REF_FVEC:
		case ASM_REG_IVEC:
			is_valid = (arg_type->vec_bits & reg->bits) != 0;
			break;
	}
	for (int i = 0; i < MAX_ASM_FIXED_REGS; i++)
	{
		if (arg_type->fixed_regs[i] == reg) is_valid = true;
	}
	if (!is_valid)
	{
		if (arg_type->fixed_regs[0]) RETURN_SEMA_ERROR(expr, "'%s' is not valid in this slot, only specific registers like '%s' are.", reg->name, arg_type->fixed_regs[0]->name);
		RETURN_SEMA_ERROR(expr, "'%s' is not valid in this slot.", reg->name);
	}
	// If we're writing to the register, then it needs to be clobbered.
	if (arg_type->is_write)
	{
		sema_add_clobber(block, reg->clobber_index);
	}
	return true;
}

static bool sema_asm_check_type(SemaContext *context, AsmArgType *arg_type, Expr *expr, Type *original_type)
{
	Type *type = type_flatten(original_type);
	if (type_is_pointer_type(type)) type = type_uptr->canonical;
	expr->type = type;
	AsmArgBits bits;
	if (type_is_integer(type))
	{
		bits = arg_type->ireg_bits;
	}
	else if (type_is_float(type))
	{
		bits = arg_type->float_bits;
	}
	else
	{
		RETURN_SEMA_ERROR(expr, "%s is not supported as an argument.", type_quoted_error_string(original_type));
	}
	if (!bits)
	{
		if (arg_type->fixed_regs[0]) RETURN_SEMA_ERROR(expr, "This slot only accepts specific registers, like '%s'.", arg_type->fixed_regs[0]->name);
		if (arg_type->is_address) RETURN_SEMA_ERROR(expr, "The value needs to be in memory here, use the address of a variable, like '[&foo]'.");
		RETURN_SEMA_ERROR(expr, "%s was not expected here.", type_is_integer(type) ? "An integer" : "A floating point value");
	}
	int size = (int)type_bit_size(type);
	if (arg_bits_max(bits, size) == size) return true;
	if (type_is_float(type))
	{
		RETURN_SEMA_ERROR(expr, "%s is not supported in this position, convert it to a valid type.",
		                  type_quoted_error_string(original_type));
	}
	RETURN_SEMA_ERROR(expr, "%s is not supported in this position, convert it to a valid type, like %s.",
	                  type_quoted_error_string(original_type), type_quoted_error_string(type_int_signed_by_bitsize(arg_bits_max(bits, 64))));
}

// Resolve the identifier in `foo`, `&foo` and `[&foo]`
static inline Decl *sema_analyse_asm_ident(SemaContext *context, Expr *expr)
{
	Expr *ident = exprptr(expr->expr_asm_arg.expr_id);
	if (!sema_analyse_expr(context, ident, EVAL_PLAIN)) return NULL;
	if (IS_OPTIONAL(ident))
	{
		SEMA_ERROR(expr, "Optional variables are not allowed in asm.");
		return NULL;
	}
	if (ident->expr_kind == EXPR_IDENTIFIER)
	{
		Decl *decl = ident->ident_expr;
		if (decl->decl_kind == DECL_FUNC || decl->decl_kind == DECL_VAR) return decl;
	}
	SEMA_ERROR(expr, "Expected a variable or a function.");
	return NULL;
}

// Get the label if the argument has the name of one.
static inline Ast *sema_asm_label_from_ident(AsmInlineBlock *block, Expr *expr)
{
	Expr *ident = exprptr(expr->expr_asm_arg.expr_id);
	if (ident->expr_kind != EXPR_UNRESOLVED_IDENTIFIER || !ident->unresolved_ident_expr.is_const || ident->unresolved_ident_expr.path) return NULL;
	return sema_asm_find_label(block, ident->unresolved_ident_expr.ident);
}

// This is handling a plain foo
static inline bool sema_check_asm_var(SemaContext *context, AsmInlineBlock *block, AsmArgType *arg_type, Expr *expr)
{
	Decl *decl = sema_analyse_asm_ident(context, expr);
	if (!decl) return false;
	if (decl->decl_kind == DECL_FUNC)
	{
		RETURN_SEMA_ERROR(expr, "A function needs to be passed by address, use '&%s'.", decl->name);
	}
	if (!sema_asm_check_type(context, arg_type, expr, decl->type)) return false;
	if (arg_type->is_write) decl_write(decl);
	return sema_asm_add_operand(context, block, arg_type, expr, decl);
}

// This is handling [&foo]
static inline bool sema_check_asm_memvar(SemaContext *context, AsmInlineBlock *block, AsmArgType *arg_type, Expr *expr)
{
	if (!arg_type->is_address) RETURN_SEMA_ERROR(expr, "This slot does not accept an address.");
	Ast *label = sema_asm_label_from_ident(block, expr);
	if (label)
	{
		expr->expr_asm_arg.kind = ASM_ARG_MEMLABEL;
		expr->expr_asm_arg.label = label->asm_label;
		return true;
	}
	Decl *decl = sema_analyse_asm_ident(context, expr);
	if (!decl) return false;
	if (decl->decl_kind == DECL_FUNC) RETURN_SEMA_ERROR(expr, "The memory of a function can't be accessed.");
	if (arg_type->is_write)
	{
		if (decl->var.kind == VARDECL_CONST) RETURN_SEMA_ERROR(expr, "A constant can't be written to.");
		decl_write(decl);
	}
	decl_addr(decl);
	expr->type = decl->type;
	return sema_asm_add_operand(context, block, arg_type, expr, decl);
}

static Expr *sema_asm_addr_of(SemaContext *context, Expr *ident)
{
	Expr *addr = expr_new(EXPR_UNARY, ident->loc);
	addr->unary_expr = (ExprUnary) { .operator = UNARYOP_ADDR, .expr = ident };
	return sema_analyse_expr_rvalue(context, addr) ? addr : NULL;
}

// This is pure &foo
static inline bool sema_check_asm_arg_addrof(SemaContext *context, AsmInlineBlock *block, AsmArgType *arg_type, Expr *expr)
{
	ExprAsmArg *arg = &expr->expr_asm_arg;
	if (sema_asm_label_from_ident(block, expr))
	{
		RETURN_SEMA_ERROR(expr, "The address of a label can't be used here, use 'LABEL' to jump to it, or '[&LABEL]' for the memory at the label.");
	}
	Decl *decl = sema_analyse_asm_ident(context, expr);
	if (!decl) return false;
	Expr *addr = sema_asm_addr_of(context, exprptr(arg->expr_id));
	if (!addr) return false;
	if (decl->decl_kind == DECL_FUNC && arg_type->is_label)
	{
		arg->kind = ASM_ARG_SYMBOL;
		return sema_asm_add_operand(context, block, arg_type, expr, decl);
	}
	if (arg_type->is_write)
	{
		RETURN_SEMA_ERROR(expr, "This slot is written to, you can't use an address for that, maybe you intended [&foo] or similar?");
	}
	if (!sema_asm_check_type(context, arg_type, expr, addr->type)) return false;
	arg->kind = ASM_ARG_VALUE;
	arg->expr_id = exprid(addr);
	return sema_asm_add_operand(context, block, arg_type, expr, decl);
}

static inline bool sema_check_asm_arg_value(SemaContext *context, AsmInlineBlock *block, AsmInstruction *instr, AsmArgType *arg_type, Expr *expr)
{
	Expr *inner = exprptr(expr->expr_asm_arg.expr_id);
	Ast *label = sema_asm_label_from_ident(block, expr);
	if (label)
	{
		if (!arg_type->is_label) RETURN_SEMA_ERROR(expr, "A label can't be used in this slot.");
		expr->expr_asm_arg.kind = ASM_ARG_LABEL;
		expr->expr_asm_arg.label = label->asm_label;
		return true;
	}
	if (arg_type->is_label && !arg_type->imm_arg_ibits && inner->expr_kind == EXPR_UNRESOLVED_IDENTIFIER && inner->unresolved_ident_expr.is_const && !inner->unresolved_ident_expr.path)
	{
		RETURN_SEMA_ERROR(expr, "There is no label '%s' in this asm block.", inner->unresolved_ident_expr.ident);
	}

	if (!sema_analyse_expr_rvalue(context, inner)) return false;
	if (IS_OPTIONAL(inner)) RETURN_SEMA_ERROR(expr, "Optional values are not allowed in asm.");
	if (expr_is_const_int(inner)) return sema_check_asm_arg_const_int(context, instr, arg_type, expr, inner);
	if (arg_type->is_write)
	{
		RETURN_SEMA_ERROR(expr, "This position is written to, you can't use an expression for that.");
	}
	if (!sema_asm_check_type(context, arg_type, expr, inner->type)) return false;
	return sema_asm_add_operand(context, block, arg_type, expr, NULL);
}

static inline bool sema_check_asm_arg(SemaContext *context, AsmInlineBlock *block, AsmInstruction *instr, AsmArgType *arg_type, Expr *expr)
{
	switch (expr->expr_asm_arg.kind)
	{
		case ASM_ARG_INT:
		case ASM_ARG_LABEL:
		case ASM_ARG_MEMLABEL:
		case ASM_ARG_SYMBOL:
			UNREACHABLE
		case ASM_ARG_REG:
			return sema_check_asm_arg_reg(context, block, arg_type, expr);
		case ASM_ARG_ADDR:
			return sema_check_asm_arg_addr(context, block, instr, arg_type, expr);
		case ASM_ARG_VALUE:
			return sema_check_asm_arg_value(context, block, instr, arg_type, expr);
		case ASM_ARG_REGVAR:
			return sema_check_asm_var(context, block, arg_type, expr);
		case ASM_ARG_MEMVAR:
			return sema_check_asm_memvar(context, block, arg_type, expr);
		case ASM_ARG_MEMADDR:
			return sema_check_asm_arg_addrof(context, block, arg_type, expr);
	}
	UNREACHABLE
}

static inline bool sema_analyse_asm_label(SemaContext *context, AsmInlineBlock *block, Ast *label)
{
	Ast *other = sema_asm_find_label(block, label->asm_label);
	if (other)
	{
		SEMA_ERROR(label, "Duplicate ASM label '%s'.", label->asm_label);
		SEMA_NOTE(other, "The previous definition was here.");
		return false;
	}
	vec_add(block->labels, label);
	block->has_jumps = true;
	return true;
}

// A register holds a copy of the variable, so changes aren't visible to the memory and vice versa.
static inline bool sema_check_asm_shared_vars(SemaContext *context, AsmInlineBlock *block)
{
	FOREACH(AsmOperand *, var, block->operands)
	{
		if (var->kind != ASM_ARG_REGVAR) continue;
		FOREACH(AsmOperand *, other, block->operands)
		{
			if (other->decl != var->decl || other->kind == ASM_ARG_REGVAR || (!var->is_changed && !other->is_changed)) continue;
			const char *name = var->decl->name;
			RETURN_SEMA_ERROR(exprptr(var->expr_id), "'%s' is changed in the asm block, so it can't be used both by value and by address, either always use '%s' or '[&%s]'.", name, name, name);
		}
	}
	return true;
}

bool sema_analyse_asm_block(SemaContext *context, Ast *stmt)
{
	AsmInlineBlock *block = stmt->asm_block_stmt.block;
	FOREACH(Expr *, clobber, block->clobber_regs)
	{
		AsmRegister *reg = clobber->expr_asm_arg.kind == ASM_ARG_REG ? asm_reg_by_name(&compiler.platform, clobber->expr_asm_arg.reg.name) : NULL;
		if (!reg) RETURN_SEMA_ERROR(clobber, "Expected a valid register name.");
		sema_add_clobber(block, reg->clobber_index);
		if (!sema_check_asm_stack(context, stmt, clobber->loc)) return false;
	}
	// Labels may be used before they are defined.
	for (AstId id = block->asm_stmt; id; id = astptr(id)->next)
	{
		Ast *ast = astptr(id);
		if (ast->ast_kind == AST_ASM_LABEL && !sema_analyse_asm_label(context, block, ast)) return false;
	}

	for (AstId id = block->asm_stmt; id; id = astptr(id)->next)
	{
		Ast *ast = astptr(id);
		if (ast->ast_kind == AST_ASM_LABEL) continue;
		if (!sema_analyse_asm_instruction(context, block, ast)) return false;
		if (!sema_check_asm_stack(context, stmt, ast->loc)) return false;
	}
	if (context->call_env.is_naked_fn)
	{
		block->clobbers = (Clobbers) { 0 };
	}

	if (!sema_check_asm_shared_vars(context, block)) return false;

	// With jumps a register might be read before it is written or not written at all, so the order of the
	// instructions no longer says anything, so we need the clobber :(
	if (block->has_jumps)
	{
		FOREACH(AsmOperand *, operand, block->operands)
		{
			if (operand->kind == ASM_ARG_REGVAR && operand->is_output) operand->is_input = operand->early_clobber = true;
		}
	}

	// In the template the outputs come first, then the inputs.
	int number = 0;
	FOREACH(AsmOperand *, output, block->operands)
	{
		if (output->is_output) output->number = number++;
	}
	FOREACH(AsmOperand *, input, block->operands)
	{
		if (!input->is_output) input->number = number++;
	}
	return true;
}

// The first register decides if an AArch64 instruction is 32 or 64 bits.
static bool sema_check_asm_aarch64_imm(SemaContext *context, AsmInstruction *instr, Expr **args)
{
	if (!args) return true;
	Expr *first = args[0];
	switch (first->expr_asm_arg.kind)
	{
		case ASM_ARG_REG:
			if (first->expr_asm_arg.reg.ref->bits != ARG_BITS_32) return true;
			break;
		case ASM_ARG_REGVAR:
		case ASM_ARG_VALUE:
			if (type_bit_size(type_flatten(first->type)) != 32) return true;
			break;
		default:
			return true;
	}
	FOREACH(Expr *, arg, args)
	{
		ExprAsmArg *imm = &arg->expr_asm_arg;
		if (imm->kind != ASM_ARG_INT) continue;
		if (imm->is_neg ? (int64_t)imm->value >= INT32_MIN : imm->value <= UINT32_MAX) continue;
		RETURN_SEMA_ERROR(arg, "'%s' expected %s limited to 32 bits.", instr->name, type_quoted_error_string(imm->is_neg ? type_int : type_uint));
	}
	return true;
}

static bool sema_check_asm_no_rex(SemaContext *context, AsmInlineBlock *block, AsmRegister *high_byte, Expr *arg, bool in_address)
{
	ExprAsmArg *asm_arg = &arg->expr_asm_arg;
	bool needs_rex = false;
	switch (asm_arg->kind)
	{
		case ASM_ARG_ADDR:
		{
			Expr *index = exprptrzero(asm_arg->idx);
			return sema_check_asm_no_rex(context, block, high_byte, exprptr(asm_arg->base), true)
				&& (!index || sema_check_asm_no_rex(context, block, high_byte, index, true));
		}
		case ASM_ARG_REG:
		{
			AsmRegister *reg = asm_arg->reg.ref;
			// The low byte of rsp, rbp, rsi and rdi needs the prefix.
			needs_rex = reg->clobber_index >= (reg->bits == ARG_BITS_8 ? X86_RSP : X86_R8) || (reg->bits == ARG_BITS_64 && !in_address);
			break;
		}
		case ASM_ARG_REGVAR:
		case ASM_ARG_VALUE:
			needs_rex = type_bit_size(arg->type) == 64 && !in_address;
			block->operands[asm_arg->index]->no_rex = true;
			break;
		default:
			break;
	}
	if (needs_rex) RETURN_SEMA_ERROR(arg, "This requires a REX prefix, so it can't be used in the same instruction as '%s'.", high_byte->name);
	return true;
}

// $ah, $bh, $ch and $dh can't be encoded in an instruction with a REX prefix.
static bool sema_check_asm_x64_high_byte(SemaContext *context, AsmInlineBlock *block, Expr **args)
{
	AsmRegister *high_byte = NULL;
	FOREACH(Expr *, arg, args)
	{
		if (arg->expr_asm_arg.kind != ASM_ARG_REG) continue;
		AsmRegister *reg = arg->expr_asm_arg.reg.ref;
		if (reg->bits == ARG_BITS_8 && reg->name[2] == 'h') high_byte = reg;
	}
	if (!high_byte) return true;
	FOREACH(Expr *, arg, args)
	{
		if (!sema_check_asm_no_rex(context, block, high_byte, arg, false)) return false;
	}
	return true;
}

// Replaces the constant with its bytes in memory.
static bool sema_analyse_asm_emit(SemaContext *context, AsmInlineBlock *block, Expr *data)
{
	if (!sema_analyse_ct_expr(context, data)) return false;
	// The bytes might be a jump.
	block->has_jumps = true;
	Type *type = type_flatten(data->type);
	ExprConst *value = &data->const_expr;
	if (expr_is_const_bytes(data) || expr_is_const_string(data))
	{

		ArrayIndex len = type->type_kind == TYPE_ARRAY ? type->array.len : value->bytes.len + (expr_is_const_string(data) ? 1 : 0);
		char *bytes = calloc_string(len + 1);
		memcpy(bytes, value->bytes.ptr, len < value->bytes.len ? len : value->bytes.len);
		value->const_kind = CONST_BYTES;
		value->bytes.ptr = bytes;
		value->bytes.len = len;
		return true;
	}
	uint64_t words[2];
	float f;
	double d;
	const void *memory;
	if (expr_is_const_int(data))
	{
		words[0] = value->ixx.i.low;
		words[1] = value->ixx.i.high;
		memory = words;
	}
	else if (expr_is_const_float(data) && type->type_kind == TYPE_F32)
	{
		f = (float)value->fxx.f;
		memory = &f;
	}
	else if (expr_is_const_float(data) && type->type_kind == TYPE_F64)
	{
		d = (double)value->fxx.f;
		memory = &d;
	}
	else
	{
		RETURN_SEMA_ERROR(data, "'emit' expects a constant integer, float, double, string or bytes.");
	}
	int size = (int)type_size(type);
	ASSERT(!compiler.platform.big_endian);
	char *bytes = calloc_string(size);
	memcpy(bytes, memory, size);
	value->const_kind = CONST_BYTES;
	value->bytes.ptr = bytes;
	value->bytes.len = size;
	return true;
}

static inline bool sema_analyse_asm_instruction(SemaContext *context, AsmInlineBlock *block, Ast *asm_stmt)
{
	Expr **args = asm_stmt->asm_stmt.args;
	if (asm_stmt->asm_stmt.instruction == kw_emit) return sema_analyse_asm_emit(context, block, args[0]);
	int arg_count = vec_size(args);
	AsmInstruction *instr = asm_instr_by_name(asm_stmt->asm_stmt.instruction, arg_count);
	if (!instr) RETURN_SEMA_ERROR(asm_stmt, "Unknown instruction for the current target.");

	// Check arguments
	int expected_params = instr->param_count;
	if (expected_params != arg_count)
	{
		RETURN_SEMA_ERROR(asm_stmt, "Too %s arguments to instruction '%s', expected %d.",
						  expected_params > arg_count ? "few" : "many",
						  instr->name, expected_params);
	}

	// Sema check each argument, first the ones that are read and then the ones that are written.
	bool memory_operands = false;
	for (int i = 0; i < arg_count * 2; i++)
	{
		Expr *arg = args[i % arg_count];
		AsmArgType *param = &instr->param[i % arg_count];
		if (param->is_write != (i >= arg_count)) continue;
		if (!sema_check_asm_arg(context, block, instr, param, arg)) return false;
		AsmArgKind kind = arg->expr_asm_arg.kind;
		// A relative jump might skip instructions.
		if (param->is_label && kind == ASM_ARG_INT) block->has_jumps = true;
		if (kind != ASM_ARG_ADDR && kind != ASM_ARG_MEMVAR && kind != ASM_ARG_MEMLABEL) continue;
		if (memory_operands) RETURN_SEMA_ERROR(arg, "'%s' can only have a single memory operand.", instr->name);
		memory_operands = true;
	}

	if (asm_target_is_aarch64() && !sema_check_asm_aarch64_imm(context, instr, args)) return false;
	if (compiler.platform.arch == ARCH_TYPE_X86_64 && !sema_check_asm_x64_high_byte(context, block, args)) return false;

	// Add clobbers
	sema_add_clobbers(block, &instr->mask);
	return true;
}
