// Copyright (c) 2022 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.
#include "codegen_internal.h"

static void codegen_asm_label(const char *label)
{
	scratch_buffer_printf("${:private}%s.${:uid}", label);
}

static void codegen_asm_int(ExprAsmArg *arg)
{
	if (arg->is_neg)
	{
		scratch_buffer_append_signed_int((int64_t)arg->value);
	}
	else
	{
		scratch_buffer_append_unsigned_int(arg->value);
	}
}

static void codegen_asm_operand(AsmInlineBlock *block, Expr *expr)
{
	AsmOperand *operand = block->operands[expr->expr_asm_arg.index];
	Type *type = type_flatten(exprptr(operand->expr_id)->type);
	const char *modifier = NULL;
	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_X86:
		case ARCH_TYPE_X86_64:
			// Print the symbol without any decoration
			if (operand->kind == ASM_ARG_SYMBOL) modifier = "P";
			break;
		case ARCH_TYPE_AARCH64:
		case ARCH_TYPE_AARCH64_BE:
			if (operand->kind != ASM_ARG_REGVAR && operand->kind != ASM_ARG_VALUE) break;
			if (type_is_float(type))
			{
				int size = (int)type_bit_size(type);
				modifier = size == 16 ? "h" : size == 32 ? "s" : size == 64 ? "d" : "q";
				break;
			}
			// The default is to use the 64 bit register
			if (type_bit_size(type) == 32) modifier = "w";
			break;
		default:
			break;
	}
	if (modifier)
	{
		scratch_buffer_printf("${%d:%s}", operand->number, modifier);
	}
	else
	{
		scratch_buffer_printf("$%d", operand->number);
	}
}
// A register, or something passed in one
static void codegen_asm_reg(AsmInlineBlock *block, Expr *expr)
{
	ExprAsmArg *arg = &expr->expr_asm_arg;
	if (arg->kind != ASM_ARG_REG)
	{
		codegen_asm_operand(block, expr);
		return;
	}
	if (asm_target_is_x86()) scratch_buffer_append_char('%');
	const char *name = &arg->reg.ref->name[1];
	const char *arrangement = asm_target_is_aarch64() ? strchr(name, '_') : NULL;
	if (arrangement)
	{
		scratch_buffer_append_len(name, (size_t)(arrangement - name));
		scratch_buffer_append_char('.');
		name = arrangement + 1;
	}
	scratch_buffer_append(name);
}

static void codegen_asm_address(AsmInlineBlock *block, ExprAsmArg *address)
{
	Expr *base = exprptr(address->base);
	Expr *index = exprptrzero(address->idx);
	const char *sign = address->neg_offset ? "-" : "";
	unsigned long long offset = (unsigned long long)address->offset;
	int shift = index ? (int)(address->offset_type - ASM_SCALE_1) : 0;
	if (asm_target_is_aarch64())
	{
		scratch_buffer_append_char('[');
		codegen_asm_reg(block, base);
		if (offset) scratch_buffer_printf(",%s%llu", sign, offset);
		if (index)
		{
			scratch_buffer_append_char(',');
			codegen_asm_reg(block, index);
		}
		if (shift) scratch_buffer_printf(",lsl #%d", shift);
		scratch_buffer_append_char(']');
		return;
	}
	if (offset || asm_target_is_riscv()) scratch_buffer_printf("%s%llu", sign, offset);
	scratch_buffer_append_char('(');
	codegen_asm_reg(block, base);
	if (index)
	{
		scratch_buffer_append_char(',');
		codegen_asm_reg(block, index);
		scratch_buffer_printf(",%d", 1 << shift);
	}
	scratch_buffer_append_char(')');
}

static void codegen_asm_arg(AsmInlineBlock *block, Expr *expr)
{
	ExprAsmArg *arg = &expr->expr_asm_arg;
	switch (arg->kind)
	{
		case ASM_ARG_INT:
			if (asm_target_is_x86()) scratch_buffer_append("$$");
			codegen_asm_int(arg);
			return;
		case ASM_ARG_REG:
		case ASM_ARG_VALUE:
		case ASM_ARG_REGVAR:
		case ASM_ARG_SYMBOL:
		case ASM_ARG_MEMVAR:
			codegen_asm_reg(block, expr);
			return;
		case ASM_ARG_LABEL:
			codegen_asm_label(arg->label);
			return;
		case ASM_ARG_MEMLABEL:
			codegen_asm_label(arg->label);
			if (compiler.platform.arch == ARCH_TYPE_X86_64) scratch_buffer_append("(%rip)");
			return;
		case ASM_ARG_ADDR:
			codegen_asm_address(block, arg);
			return;
		case ASM_ARG_MEMADDR:
			break;
	}
	UNREACHABLE_VOID
}

static void codegen_asm_emit(Expr *data)
{
	const char *bytes = data->const_expr.bytes.ptr;
	ArrayIndex len = data->const_expr.bytes.len;
	for (ArrayIndex i = 0; i < len; i++)
	{
		// LLVM and gcc count a line as an instruction to see how far a branch is, so a line can't be longer than that.
		if (i % 4)
		{
			scratch_buffer_printf(", %u", (uint8_t)bytes[i]);
			continue;
		}
		scratch_buffer_printf(i ? "\n.byte %u" : ".byte %u", (uint8_t)bytes[i]);
	}
	scratch_buffer_append_char('\n');
}

const char *codegen_create_asm(Ast *ast)
{
	ASSERT(ast->ast_kind == AST_ASM_BLOCK_STMT);
	scratch_buffer_clear();
	AsmInlineBlock *block = ast->asm_block_stmt.block;
	for (AstId next = block->asm_stmt; next; next = astptr(next)->next)
	{
		Ast *stmt = astptr(next);
		if (stmt->ast_kind == AST_ASM_LABEL)
		{
			codegen_asm_label(stmt->asm_label);
			scratch_buffer_append(":\n");
			continue;
		}
		if (stmt->asm_stmt.instruction == kw_emit)
		{
			codegen_asm_emit(stmt->asm_stmt.args[0]);
			continue;
		}
		scratch_buffer_append(stmt->asm_stmt.instruction);
		scratch_buffer_append_char(' ');
		bool is_x86 = asm_target_is_x86();
		int arg_count = vec_size(stmt->asm_stmt.args);
		AsmInstruction *instr = asm_instr_by_name(stmt->asm_stmt.instruction, arg_count);
		for (int i = 0; i < arg_count; i++)
		{
			if (i > 0) scratch_buffer_append(", ");
			// AT&T syntax has the arguments in reverse order, and uses '*' for indirect jumps and calls.
			int index = is_x86 ? arg_count - 1 - i : i;
			Expr *arg = stmt->asm_stmt.args[index];
			AsmArgKind kind = arg->expr_asm_arg.kind;
			if (is_x86 && instr->param[index].is_label && kind != ASM_ARG_LABEL && kind != ASM_ARG_SYMBOL) scratch_buffer_append_char('*');
			codegen_asm_arg(block, arg);
		}
		scratch_buffer_append_char('\n');
	}
	return scratch_buffer_copy();
}


// The class of register to use for an operand.
const char *codegen_asm_reg_constraint(AsmOperand *operand, Type *type)
{
	type = type_flatten(type);
	if (type_is_float(type) && asm_target_is_aarch64()) return "w";
	if (type_is_float(type) && asm_target_is_riscv()) return "f";
	bool is_byte = type_bit_size(type) == 8;
	// "Q" is a, b, c and d, "R" is the eight registers not needing a REX prefix.
	if (operand->no_rex) return is_byte ? "Q" : "R";
	// Only the first four registers have a low byte on x86.
	return compiler.platform.arch == ARCH_TYPE_X86 && is_byte ? "q" : "r";
}