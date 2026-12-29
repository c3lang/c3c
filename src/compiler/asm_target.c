// Copyright (c) 2022-2023 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.
#include "compiler_internal.h"
#include "compiler/asm/x86.h"
#include "compiler/asm/aarch64.h"
#include "compiler/asm/riscv.h"

#define ASM_PTR_HASH(name__) (uint32_t)(((uintptr_t)name__  * 31) ^ ((uintptr_t)name__ >> 15))

static const Clobbers NO_CLOBBER = { .mask[0] = 0 };


INLINE AsmInstruction *insert_instruction_named(PlatformTarget *target, const char *name)
{
	TokenType token_type = TOKEN_IDENT;
	unsigned len = (unsigned)strlen(name);
	const char *interned = symtab_add(name, len, fnv1a(name, len), &token_type);
	uint32_t hash = ASM_PTR_HASH(interned);
	uint32_t slot = hash & ASM_INSTRUCTION_MASK;
	while (1)
	{
		AsmInstruction *instr = &target->instructions[slot];
		ASSERT(instr->name != interned);
		if (!instr->name)
		{
			instr->name = interned;
			return instr;
		}
		slot = (slot + 1) & ASM_INSTRUCTION_MASK;
	}
}

INLINE AsmArgBits parse_bits(const char **desc)
{
	if (str_start_with(*desc, "80"))
	{
		*desc += 2;
		return ARG_BITS_80;
	}
	if (str_start_with(*desc, "8"))
	{
		*desc += 1;
		return ARG_BITS_8;
	}
	if (str_start_with(*desc, "16"))
	{
		*desc += 2;
		return ARG_BITS_16;
	}
	if (str_start_with(*desc, "20"))
	{
		*desc += 2;
		return ARG_BITS_20;
	}
	if (str_start_with(*desc, "32"))
	{
		*desc += 2;
		return ARG_BITS_32;
	}
	if (str_start_with(*desc, "64"))
	{
		*desc += 2;
		return ARG_BITS_64;
	}
	if (str_start_with(*desc, "128"))
	{
		*desc += 3;
		return ARG_BITS_128;
	}
	if (memcmp("12", *desc, 2) == 0)
	{
		*desc += 2;
		return ARG_BITS_12;
	}
	if (str_start_with(*desc, "256"))
	{
		*desc += 3;
		return ARG_BITS_256;
	}
	if (str_start_with(*desc, "512"))
	{
		*desc += 3;
		return ARG_BITS_512;
	}
	if (str_start_with(*desc, "6"))
	{
		*desc += 1;
		return ARG_BITS_6;
	}
	if (str_start_with(*desc, "5"))
	{
		*desc += 1;
		return ARG_BITS_5;
	}
	error_exit("Invalid bits: %s.", *desc);
	UNREACHABLE // NOLINT
}

INLINE AsmRegister *parse_fixed_reg(PlatformTarget *target, const char **desc)
{
	const char *start = *desc;
	while (**desc && **desc != '/' && **desc != ',') (*desc)++;
	TokenType token_type = TOKEN_CT_IDENT;
	int len = (int)(*desc - start);
	AsmRegister *reg = asm_reg_by_name(target, symtab_add(start, len, fnv1a(start, len), &token_type));
	if (!reg) error_exit("Unknown register: %s.", start);
	return reg;
}

INLINE AsmArgType decode_arg_type(PlatformTarget *target, const char **desc)
{
	AsmArgType arg_type = { .is_readwrite = false };
	if (**desc == 'w')
	{
		arg_type.is_write = true;
		if ((*desc)[1] == '&')
		{
			arg_type.is_early_clobber = true;
			(*desc)++;
		}
		ASSERT((*desc)[1] == ':');
		*desc += 2;
	}
	else if (**desc == 'r' && (*desc)[1] == 'w')
	{
		arg_type.is_readwrite = true;
		arg_type.is_write = true;
		ASSERT((*desc)[2] == ':');
		*desc += 3;
	}
	int fixed_regs = 0;
	char c;
	while ((c = ((*desc)++)[0]) != 0 && c != ',')
	{
		switch (c)
		{
			case 'r':
				arg_type.ireg_bits |= parse_bits(desc);
				goto NEXT;
			case 'm':
				if (memcmp("mem", &(*desc)[-1], 3) == 0)
				{
					arg_type.is_address = true;
					*desc += 2;
					goto NEXT;
				}
				error_exit("Unexpected string %s", &(*desc)[-1]);
			case 'l':
				if (memcmp("label", &(*desc)[-1], 5) == 0)
				{
					arg_type.is_label = true;
					*desc += 4;
					goto NEXT;
				}
				error_exit("Unexpected string %s", &(*desc)[-1]);
			case 'c':
				if (memcmp("ctrl", &(*desc)[-1], 4) == 0)
				{
					arg_type.is_ctrl = true;
					*desc += 3;
					goto NEXT;
				}
				error_exit("Unexpected string %s", &(*desc)[-1]);
			case '$':
				ASSERT(fixed_regs < MAX_ASM_FIXED_REGS);
				(*desc)--;
				arg_type.fixed_regs[fixed_regs++] = parse_fixed_reg(target, desc);
				goto NEXT;
			case 'v':
				arg_type.vec_bits |= parse_bits(desc);
				goto NEXT;
			case 'i':
				if (memcmp("mm", *desc, 2) == 0)
				{
					*desc += 2;
					c = **desc;
					if (c == 'i')
					{
						(*desc)++;
						arg_type.imm_arg_ibits |= parse_bits(desc);
						goto NEXT;
					}
					if (c == 'u')
					{
						(*desc)++;
						arg_type.imm_arg_ubits |= parse_bits(desc);
						goto NEXT;
					}
					AsmArgBits bits = parse_bits(desc);
					arg_type.imm_arg_ibits |= bits;
					arg_type.imm_arg_ubits |= bits;
					goto NEXT;
				}
			default:
				error_exit("Unexpected string '%s'.", &(*desc)[-1]);
		}
NEXT:
		switch (**desc)
		{
			case '/':
				(*desc)++;
				continue;
			case ',':
				(*desc)++;
				while (**desc == ' ') (*desc)++;
				FALLTHROUGH;
			case 0:
				return arg_type;
			default:
				error_exit("Expected '/' or end: '%s'.", *desc);
		}
	}
	return arg_type;
}

static inline AsmInstruction *reg_instr_clob(PlatformTarget *target, const char *name, Clobbers mask, const char *args)
{
	AsmInstruction *instr = insert_instruction_named(target, name);
	instr->mask = mask;
	int param_count = 0;
	while (args && args[0])
	{
		ASSERT(param_count < MAX_ASM_INSTRUCTION_PARAMS);
		instr->param[param_count++] = decode_arg_type(target, &args);
	}
	instr->param_count = param_count;
	for (int i = 0; i < param_count; i++)
	{
		if (target->arch == ARCH_TYPE_X86) instr->param[i].ireg_bits &= ~ARG_BITS_64;
		if (target->arch == ARCH_TYPE_RISCV32 && instr->param[i].ireg_bits) instr->param[i].ireg_bits = ARG_BITS_32;
	}
	return instr;
}

static inline void reg_instr(PlatformTarget *target, const char *name, const char *args)
{
	reg_instr_clob(target, name, NO_CLOBBER, args);
}

INLINE void reg_register(PlatformTarget *target, const char *name, AsmRegisterType reg_type, AsmArgBits bits, unsigned clobber_id)
{
	TokenType token_type = TOKEN_CT_IDENT;
	unsigned len = (unsigned)strlen(name);
	const char *interned = symtab_add(name, len, fnv1a(name, len), &token_type);
	uint32_t hash = ASM_PTR_HASH(interned);
	uint32_t slot = hash & ASM_REGISTER_MASK;
	while (1)
	{
		AsmRegister *reg = &target->registers[slot];
		ASSERT(reg->name != interned);
		if (!reg->name)
		{
			*reg = (AsmRegister) { .name = interned, .type = reg_type, .bits = bits, .clobber_index = clobber_id };
			target->register_count++;
			return;
		}
		slot = (slot + 1) & ASM_REGISTER_MASK;
	}
}

INLINE void reg_register_list(PlatformTarget *target, const char **names, int count, AsmRegisterType param, int bitsize, int first_clobber)
{
	for (int i = 0; i < count; i++) reg_register(target, names[i], param, bitsize, i + first_clobber);
}

AsmInstruction *asm_instr_by_name(const char *name)
{
	uint32_t hash = ASM_PTR_HASH(name);
	uint32_t slot = hash & ASM_INSTRUCTION_MASK;
	while (1)
	{
		AsmInstruction *inst = &compiler.platform.instructions[slot];
		if (inst->name == name) return inst;
		if (inst->name == NULL) return NULL;
		slot = (slot + 1) & ASM_INSTRUCTION_MASK;
	}
}

AsmRegister *asm_reg_by_name(PlatformTarget *target, const char *name)
{
	uint32_t hash = ASM_PTR_HASH(name);
	uint32_t slot = hash & ASM_REGISTER_MASK;
	while (1)
	{
		AsmRegister *reg = &target->registers[slot];
		const char *reg_name = reg->name;
		if (reg_name == name) return reg;
		if (!reg_name) return NULL;
		slot = (slot + 1) & ASM_REGISTER_MASK;
	}
}


static void init_asm_aarch64(PlatformTarget *target)
{
	Clobbers cc_flag_mask = clobbers_make(AARCH64_CC, -1);
	target->clobber_name_list = Aarch64ClobberNames;
	target->extra_clobbers = NULL;

	// All registers that aren't preserved by a call, x18 is reserved on some platforms.
	Clobbers call_mask = clobbers_make_from(cc_flag_mask, AARCH64_R30, -1);
	for (int i = 0; i < 18; i++) clobbers_add(&call_mask, AARCH64_R0 + i);
	for (int i = 0; i < 32; i++) clobbers_add(&call_mask, AARCH64_Q0 + i);
	for (int i = AARCH64_P0; i <= AARCH64_FFR; i++) clobbers_add(&call_mask, i);
	if (!os_is_apple(target->os) && target->os != OS_TYPE_WIN32 && target->os != OS_TYPE_ANDROID && target->environment_type != ENV_TYPE_ANDROID) clobbers_add(&call_mask, AARCH64_R18);

	reg_instr(target, "abs", "w:r32/r64, r32/r64");
	reg_instr(target, "adc", "w:r32/r64, r32/r64, r32/r64");
	reg_instr_clob(target, "adcs", cc_flag_mask, "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "add", "w:r32/r64, r32/r64, immu12/r32/r64");
	reg_instr_clob(target, "adds", cc_flag_mask, "w:r32/r64, r32/r64, immu12/r32/r64");
	reg_instr(target, "adr", "w:r64, label/imm32");
	reg_instr(target, "adrp", "w:r64, imm64");
	reg_instr(target, "and", "w:r32/r64, r32/r64, imm64/r32/r64");
	reg_instr_clob(target, "ands", cc_flag_mask, "w:r32/r64, r32/r64, imm64/r32/r64");
	reg_instr(target, "asr", "w:r32/r64, r32/r64, immu6/r32/r64");
	reg_instr(target, "b", "label/imm64");
	reg_instr(target, "b.al", "label/imm64");
	static const char *conditions[] = { "eq", "ne", "cs", "hs", "cc", "lo", "mi", "pl", "vs", "vc", "hi", "ls", "ge", "lt", "gt", "le" };
	for (int i = 0; i < (int)ELEMENTLEN(conditions); i++)
	{
		reg_instr(target, str_printf("b.%s", conditions[i]), "label/imm64");
		reg_instr(target, str_printf("b%s", conditions[i]), "label/imm64");
	}
	reg_instr(target, "bfi", "rw:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "bfm", "rw:r32/r64, r32/r64, immu6, immu6");
	reg_instr(target, "bfxil", "rw:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "bic", "w:r32/r64, r32/r64, r32/r64");
	reg_instr_clob(target, "bics", cc_flag_mask, "w:r32/r64, r32/r64, r32/r64");
	reg_instr_clob(target, "bl", call_mask, "label/imm64");
	reg_instr_clob(target, "blr", call_mask, "r64");
	reg_instr(target, "br", "r64");
	reg_instr(target, "brk", "immu16");
	reg_instr(target, "cbnz", "r32/r64, label/imm64");
	reg_instr(target, "cbz", "r32/r64, label/imm64");
	reg_instr_clob(target, "cfinv", cc_flag_mask, NULL);
	reg_instr(target, "cls", "w:r32/r64, r32/r64");
	reg_instr(target, "clz", "w:r32/r64, r32/r64");
	reg_instr_clob(target, "cmn", cc_flag_mask, "r32/r64, r32/r64/immu12");
	reg_instr_clob(target, "cmp", cc_flag_mask, "r32/r64, r32/r64/immu12");
	reg_instr(target, "cnt", "w:r32/r64, r32/r64");
	reg_instr(target, "ctz", "w:r32/r64, r32/r64");
	reg_instr(target, "eon", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "eor", "w:r32/r64, r32/r64, imm64/r32/r64");
	reg_instr(target, "extr", "w:r32/r64, r32/r64, r32/r64, immu6");
	reg_instr(target, "hlt", "immu16");
	reg_instr(target, "ldar", "w:r32/r64, mem");
	reg_instr(target, "ldarb", "w:r32, mem");
	reg_instr(target, "ldarh", "w:r32, mem");
	reg_instr(target, "ldaxp", "w:r32/r64, w:r32/r64, mem");
	reg_instr(target, "ldaxr", "w:r32/r64, mem");
	reg_instr(target, "ldaxrb", "w:r32, mem");
	reg_instr(target, "ldaxrh", "w:r32, mem");
	reg_instr(target, "ldr", "w:r32/r64, mem");
	reg_instr(target, "ldrb", "w:r32, mem");
	reg_instr(target, "ldrsb", "w:r32/r64, mem");
	reg_instr(target, "ldrh", "w:r32, mem");
	reg_instr(target, "ldrsh", "w:r32/r64, mem");
	reg_instr(target, "ldrsw", "w:r64, mem");
	reg_instr(target, "ldp", "w:r32/r64, w:r32/r64, mem");
	reg_instr(target, "ldpsw", "w:r64, w:r64, mem");
	reg_instr(target, "ldxp", "w:r32/r64, w:r32/r64, mem");
	reg_instr(target, "ldxr", "w:r32/r64, mem");
	reg_instr(target, "ldxrb", "w:r32, mem");
	reg_instr(target, "ldxrh", "w:r32, mem");
	reg_instr(target, "lsl", "w:r32/r64, r32/r64, immu6/r32/r64");
	reg_instr(target, "lslv", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "lsr", "w:r32/r64, r32/r64, immu6/r32/r64");
	reg_instr(target, "lsrv", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "madd", "w:r32/r64, r32/r64, r32/r64, r32/r64");
	reg_instr(target, "mneg", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "mov", "w:r32/r64, r32/r64/imm64");
	reg_instr(target, "movk", "rw:r32/r64, immu16");
	reg_instr(target, "movn", "w:r32/r64, immu16");
	reg_instr(target, "movz", "w:r32/r64, immu16");
	reg_instr(target, "msub", "w:r32/r64, r32/r64, r32/r64, r32/r64");
	reg_instr(target, "mul", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "mvn", "w:r32/r64, r32/r64");
	reg_instr(target, "neg", "w:r32/r64, r32/r64");
	reg_instr_clob(target, "negs", cc_flag_mask, "w:r32/r64, r32/r64");
	reg_instr(target, "ngc", "w:r32/r64, r32/r64");
	reg_instr_clob(target, "ngcs", cc_flag_mask, "w:r32/r64, r32/r64");
	reg_instr(target, "nop", NULL);
	reg_instr(target, "orn", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "orr", "w:r32/r64, r32/r64, r32/r64/imm64");
	reg_instr(target, "rbit", "w:r32/r64, r32/r64");
	reg_instr(target, "ret", NULL);
	reg_instr(target, "rev", "w:r32/r64, r32/r64");
	reg_instr(target, "rev16", "w:r32/r64, r32/r64");
	reg_instr(target, "rev32", "w:r64, r64");
	reg_instr(target, "ror", "w:r32/r64, r32/r64, r32/r64/immu6");
	reg_instr(target, "rorv", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "sbc", "w:r32/r64, r32/r64, r32/r64");
	reg_instr_clob(target, "sbcs", cc_flag_mask, "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "sbfiz", "w:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "sbfm", "w:r32/r64, r32/r64, immu6, immu6");
	reg_instr(target, "sbfx", "w:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "sdiv", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "smaddl", "w:r64, r32, r32, r64");
	reg_instr(target, "smax", "w:r32/r64, r32/r64, r32/r64/immi8");
	reg_instr(target, "smin", "w:r32/r64, r32/r64, r32/r64/immi8");
	reg_instr(target, "smnegl", "w:r64, r32, r32");
	reg_instr(target, "smsubl", "w:r64, r32, r32, r64");
	reg_instr(target, "smulh", "w:r64, r64, r64");
	reg_instr(target, "smull", "w:r64, r32, r32");
	reg_instr(target, "stlr", "r32/r64, w:mem");
	reg_instr(target, "stlrb", "r32, w:mem");
	reg_instr(target, "stlrh", "r32, w:mem");
	reg_instr(target, "stlxp", "w&:r32, r32/r64, r32/r64, w:mem");
	reg_instr(target, "stlxr", "w&:r32, r32/r64, w:mem");
	reg_instr(target, "stlxrb", "w&:r32, r32, w:mem");
	reg_instr(target, "stlxrh", "w&:r32, r32, w:mem");
	reg_instr(target, "stp", "r32/r64, r32/r64, w:mem");
	reg_instr(target, "str", "r32/r64, w:mem");
	reg_instr(target, "strb", "r32, w:mem");
	reg_instr(target, "strh", "r32, w:mem");
	reg_instr(target, "stxp", "w&:r32, r32/r64, r32/r64, w:mem");
	reg_instr(target, "stxr", "w&:r32, r32/r64, w:mem");
	reg_instr(target, "stxrb", "w&:r32, r32, w:mem");
	reg_instr(target, "stxrh", "w&:r32, r32, w:mem");
	reg_instr(target, "sub", "w:r32/r64, r32/r64, immu12/r32/r64");
	reg_instr_clob(target, "subs", cc_flag_mask, "w:r32/r64, r32/r64, immu12/r32/r64");
	reg_instr_clob(target, "svc", clobbers_make_from(cc_flag_mask, AARCH64_R0, AARCH64_R1, -1), "immu16");
	reg_instr(target, "sxtb", "w:r32/r64, r32");
	reg_instr(target, "sxth", "w:r32/r64, r32");
	reg_instr(target, "sxtw", "w:r64, r32");
	reg_instr(target, "tbnz", "r32/r64, immu6, label/imm64");
	reg_instr(target, "tbz", "r32/r64, immu6, label/imm64");
	reg_instr_clob(target, "tst", cc_flag_mask, "r32/r64, r32/r64/imm64");
	reg_instr(target, "ubfiz", "w:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "ubfm", "w:r32/r64, r32/r64, immu6, immu6");
	reg_instr(target, "ubfx", "w:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "udiv", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "umaddl", "w:r64, r32, r32, r64");
	reg_instr(target, "umax", "w:r32/r64, r32/r64, r32/r64/immu8");
	reg_instr(target, "umin", "w:r32/r64, r32/r64, r32/r64/immu8");
	reg_instr(target, "umnegl", "w:r64, r32, r32");
	reg_instr(target, "umsubl", "w:r64, r32, r32, r64");
	reg_instr(target, "umulh", "w:r64, r64, r64");
	reg_instr(target, "umull", "w:r64, r32, r32");
	reg_instr(target, "uxtb", "w:r32, r32");
	reg_instr(target, "uxth", "w:r32, r32");

	reg_register_list(target, aarch64_quad_regs, 32, ASM_REG_INT, ARG_BITS_64, AARCH64_R0);
	reg_register_list(target, aarch64_long_regs, 32, ASM_REG_INT, ARG_BITS_32, AARCH64_R0);
	reg_register_list(target, aarch64_f128_regs, 32, ASM_REG_FLOAT, ARG_BITS_128, AARCH64_Q0);
	reg_register_list(target, aarch64_double_regs, 32, ASM_REG_FLOAT, ARG_BITS_64, AARCH64_Q0);
	reg_register_list(target, aarch64_float_regs, 32, ASM_REG_FLOAT, ARG_BITS_32, AARCH64_Q0);
	reg_register_list(target, aarch64_f16_regs, 32, ASM_REG_FLOAT, ARG_BITS_16, AARCH64_Q0);
	reg_register_list(target, aarch64_f8_regs, 32, ASM_REG_FLOAT, ARG_BITS_8, AARCH64_Q0);
	reg_register_list(target, aarch64_v8b_regs, 32, ASM_REG_IVEC, ARG_BITS_64, AARCH64_FIRST_RV_CLOBBER);
	reg_register_list(target, aarch64_v16b_regs, 32, ASM_REG_IVEC, ARG_BITS_128, AARCH64_FIRST_RV_CLOBBER);
	reg_register_list(target, aarch64_v4h_regs, 32, ASM_REG_IVEC, ARG_BITS_64, AARCH64_FIRST_RV_CLOBBER);
	reg_register_list(target, aarch64_v8h_regs, 32, ASM_REG_IVEC, ARG_BITS_128, AARCH64_FIRST_RV_CLOBBER);
	reg_register_list(target, aarch64_v2s_regs, 32, ASM_REG_IVEC, ARG_BITS_64, AARCH64_FIRST_RV_CLOBBER);
	reg_register_list(target, aarch64_v4s_regs, 32, ASM_REG_IVEC, ARG_BITS_128, AARCH64_FIRST_RV_CLOBBER);
	reg_register_list(target, aarch64_v1d_regs, 32, ASM_REG_IVEC, ARG_BITS_64, AARCH64_FIRST_RV_CLOBBER);
	reg_register_list(target, aarch64_v2d_regs, 32, ASM_REG_IVEC, ARG_BITS_128, AARCH64_FIRST_RV_CLOBBER);
	reg_register(target, "$sp", ASM_REG_INT, ARG_BITS_64, AARCH64_R31);
}

static void init_asm_wasm(PlatformTarget *target)
{
	error_exit("WASM asm not complete.");
}

static void init_asm_arm(PlatformTarget *target)
{
	error_exit("ARM asm not complete.");
}

static void init_asm_riscv(PlatformTarget *target)
{
	target->clobber_name_list = RISCVClobberNames;
	target->extra_clobbers = NULL;
	bool is_rv64 = target->arch == ARCH_TYPE_RISCV64;

	// ra, t0-t6, a0-a7, ft0-ft11, fa0-fa7
	Clobbers call_mask = clobbers_make(RISCV_X1, -1);
	for (int i = RISCV_X5; i <= RISCV_X7; i++) clobbers_add(&call_mask, i);
	for (int i = RISCV_X10; i <= RISCV_X17; i++) clobbers_add(&call_mask, i);
	for (int i = RISCV_X28; i <= RISCV_X31; i++) clobbers_add(&call_mask, i);
	// fs0-fs11 are only preserved up to the float size of the ABI.
	bool preserves_double = target->riscv.flen == 8;
	for (int i = RISCV_F0; i <= RISCV_F31; i++)
	{
		if (preserves_double && (i == RISCV_F8 || i == RISCV_F9 || (i >= RISCV_F18 && i <= RISCV_F27))) continue;
		clobbers_add(&call_mask, i);
	}
	// The vector registers are neither preserved by calls nor system calls.
	Clobbers ecall_mask = clobbers_make(RISCV_X10, RISCV_X11, -1);
	for (int i = RISCV_V0; i <= RISCV_V31; i++)
	{
		clobbers_add(&call_mask, i);
		clobbers_add(&ecall_mask, i);
	}

	// On RV32 r64 is a 32 bit register
	// math
	reg_instr(target, "add", "w:r64, r64, r64");
	reg_instr(target, "sub", "w:r64, r64, r64");
	reg_instr(target, "addi", "w:r64, r64, immi12");
	reg_instr(target, "neg", "w:r64, r64");
	// bit
	reg_instr(target, "and", "w:r64, r64, r64");
	reg_instr(target, "or", "w:r64, r64, r64");
	reg_instr(target, "xor", "w:r64, r64, r64");
	reg_instr(target, "not", "w:r64, r64");
	reg_instr(target, "andi", "w:r64, r64, immi12");
	reg_instr(target, "ori", "w:r64, r64, immi12");
	reg_instr(target, "xori", "w:r64, r64, immi12");
	// shift
	reg_instr(target, "sll", "w:r64, r64, r64");
	reg_instr(target, "srl", "w:r64, r64, r64");
	reg_instr(target, "sra", "w:r64, r64, r64");
	reg_instr(target, "slli", is_rv64 ? "w:r64, r64, immu6" : "w:r64, r64, immu5");
	reg_instr(target, "srli", is_rv64 ? "w:r64, r64, immu6" : "w:r64, r64, immu5");
	reg_instr(target, "srai", is_rv64 ? "w:r64, r64, immu6" : "w:r64, r64, immu5");
	// load
	reg_instr(target, "li", is_rv64 ? "w:r64, imm64" : "w:r64, imm32");
	reg_instr(target, "lui", "w:r64, immu20");
	reg_instr(target, "auipc", "w:r64, immu20");
	reg_instr(target, "la", "w:r64, label");
	reg_instr(target, "mv", "w:r64, r64");
	if (is_rv64) reg_instr(target, "ld", "w:r64, mem");
	reg_instr(target, "lw", "w:r64, mem");
	reg_instr(target, "lh", "w:r64, mem");
	reg_instr(target, "lhu", "w:r64, mem");
	reg_instr(target, "lb", "w:r64, mem");
	reg_instr(target, "lbu", "w:r64, mem");
	// store
	if (is_rv64) reg_instr(target, "sd", "r64, w:mem");
	reg_instr(target, "sw", "r64, w:mem");
	reg_instr(target, "sh", "r64, w:mem");
	reg_instr(target, "sb", "r64, w:mem");
	// Misc
	reg_instr(target, "nop", NULL);
	reg_instr(target, "ebreak", NULL);
	reg_instr_clob(target, "ecall", ecall_mask, NULL);
	// Jump
	reg_instr(target, "j", "label/immi32");
	reg_instr_clob(target, "jal", call_mask, "w:r64, label/immi32");
	reg_instr_clob(target, "jalr", call_mask, "w:r64, r64, immi12");
	reg_instr(target, "jr", "r64");
	reg_instr_clob(target, "call", call_mask, "label");
	reg_instr_clob(target, "tail", call_mask, "label");
	reg_instr(target, "ret", NULL);
	// Branch
	reg_instr(target, "beq", "r64, r64, label/immi16");
	reg_instr(target, "bne", "r64, r64, label/immi16");
	reg_instr(target, "blt", "r64, r64, label/immi16");
	reg_instr(target, "bge", "r64, r64, label/immi16");
	reg_instr(target, "bltu", "r64, r64, label/immi16");
	reg_instr(target, "bgeu", "r64, r64, label/immi16");
	reg_instr(target, "bgt", "r64, r64, label/immi16");
	reg_instr(target, "ble", "r64, r64, label/immi16");
	reg_instr(target, "bgtu", "r64, r64, label/immi16");
	reg_instr(target, "bleu", "r64, r64, label/immi16");
	reg_instr(target, "beqz", "r64, label/immi16");
	reg_instr(target, "bnez", "r64, label/immi16");
	reg_instr(target, "blez", "r64, label/immi16");
	reg_instr(target, "bgez", "r64, label/immi16");
	reg_instr(target, "bltz", "r64, label/immi16");
	reg_instr(target, "bgtz", "r64, label/immi16");
	// Set
	reg_instr(target, "slt", "w:r64, r64, r64");
	reg_instr(target, "slti", "w:r64, r64, immi12");
	reg_instr(target, "sltu", "w:r64, r64, r64");
	reg_instr(target, "sltiu", "w:r64, r64, immi12");
	reg_instr(target, "seqz", "w:r64, r64");
	reg_instr(target, "snez", "w:r64, r64");
	reg_instr(target, "sltz", "w:r64, r64");
	reg_instr(target, "sgtz", "w:r64, r64");
	// CSR
	reg_instr(target, "csrw", "w:ctrl/immu12, r64");
	reg_instr(target, "csrr", "w:r64, ctrl/immu12");
	reg_instr(target, "csrrw", "w:r64, rw:ctrl/immu12, r64");
	reg_instr(target, "csrrs", "w:r64, rw:ctrl/immu12, r64");
	reg_instr(target, "csrrc", "w:r64, rw:ctrl/immu12, r64");
	reg_instr(target, "csrrwi", "w:r64, rw:ctrl/immu12, immu5");
	reg_instr(target, "csrrsi", "w:r64, rw:ctrl/immu12, immu5");
	reg_instr(target, "csrrci", "w:r64, rw:ctrl/immu12, immu5");
	// Interrupt
	reg_instr(target, "wfi", NULL);
	reg_instr(target, "mret", NULL);

	AsmArgBits bits = is_rv64 ? ARG_BITS_64 : ARG_BITS_32;
	reg_register_list(target, riscv_gp_integer_regs, 32, ASM_REG_INT, bits, RISCV_X0);
	reg_register_list(target, riscv_arg_integer_regs, 8, ASM_REG_INT, bits, RISCV_X10);
	reg_register_list(target, riscv_temp_integer_regs, 3, ASM_REG_INT, bits, RISCV_X5);
	reg_register_list(target, &riscv_temp_integer_regs[3], 4, ASM_REG_INT, bits, RISCV_X28);
	reg_register_list(target, riscv_save_integer_regs, 2, ASM_REG_INT, bits, RISCV_X8);
	reg_register_list(target, &riscv_save_integer_regs[2], 10, ASM_REG_INT, bits, RISCV_X18);
	reg_register_list(target, riscv_machine_integer_regs, 7, ASM_REG_CTRL, bits, RISCV_MIE);
	reg_register(target, "$ra", ASM_REG_INT, bits, RISCV_X1);
	reg_register(target, "$sp", ASM_REG_INT, bits, RISCV_X2);
	reg_register(target, "$gp", ASM_REG_INT, bits, RISCV_X3);
	reg_register(target, "$tp", ASM_REG_INT, bits, RISCV_X4);
	reg_register(target, "$fp", ASM_REG_INT, bits, RISCV_X8);
	reg_register(target, "$zero", ASM_REG_INT, bits, RISCV_X0);
}

static void init_asm_ppc(PlatformTarget *target)
{
	error_exit("PPC asm not complete.");
}

static void init_asm_x86(PlatformTarget* target)
{
	Clobbers rax_mask = clobbers_make(X86_RAX, -1);
	Clobbers cc_flag_mask = clobbers_make(X86_CC, -1);
	Clobbers rax_cc_mask = clobbers_make_from(cc_flag_mask, X86_RAX, -1);
	Clobbers rcx_cc_mask = clobbers_make_from(cc_flag_mask, X86_RCX, -1); 
	Clobbers rax_rdx_cc_mask = clobbers_make_from(cc_flag_mask, X86_RAX, X86_RDX, -1);
	Clobbers xmm_0_7_cc_mask = clobbers_make_from(cc_flag_mask, X86_XMM0, X86_XMM1, X86_XMM2, X86_XMM3, X86_XMM4, X86_XMM5, X86_XMM6, X86_XMM7, -1);
	Clobbers xmm_0_2_xmm_4_6_cc_mask = clobbers_make_from(cc_flag_mask, X86_XMM0, X86_XMM1, X86_XMM2, X86_XMM4, X86_XMM5, X86_XMM6, -1);
	Clobbers xmm_0_6_cc_mask = clobbers_make_from(cc_flag_mask, X86_XMM0, X86_XMM1, X86_XMM2, X86_XMM3, X86_XMM4, X86_XMM5, X86_XMM6, -1);
	Clobbers xmm0_mask = clobbers_make(X86_XMM0, -1);
	Clobbers xmm0_cc_mask = clobbers_make_from(cc_flag_mask, X86_XMM0, -1);
	Clobbers rax_xmm0_cc_mask = clobbers_make_from(cc_flag_mask, X86_RAX, X86_XMM0, -1);
	Clobbers lo16_vec_mask = clobbers_make(X86_XMM0, X86_XMM1, X86_XMM2, X86_XMM3, X86_XMM4, X86_XMM5, X86_XMM6, X86_XMM7,
			X86_XMM8, X86_XMM9, X86_XMM10, X86_XMM11, X86_XMM12, X86_XMM13, X86_XMM14, X86_XMM15, -1); 

	bool is_x64 = target->arch == ARCH_TYPE_X86_64;

	target->clobber_name_list = is_x64 ? X64ClobberNames : X86ClobberNames;

	target->extra_clobbers = "~{flags},~{dirflag},~{fpsr}";

	if (target->arch == ARCH_TYPE_X86)
	{
		reg_register_list(target, x86_long_regs, 8, ASM_REG_INT, ARG_BITS_32, X86_RAX);
		reg_register_list(target, x86_word_regs, 8, ASM_REG_INT, ARG_BITS_16, X86_RAX);
		reg_register_list(target, x86_low_byte_regs, 4, ASM_REG_INT, ARG_BITS_8, X86_RAX);
		reg_register_list(target, x86_high_byte_regs, 4, ASM_REG_INT, ARG_BITS_8, X86_RAX);
		reg_register_list(target, x86_float_regs, 8, ASM_REG_FLOAT, ARG_BITS_80, X86_ST0);
		reg_register_list(target, x86_xmm_regs, 8, ASM_REF_FVEC, ARG_BITS_128, X86_XMM0);
		reg_register_list(target, x86_ymm_regs, 8, ASM_REF_FVEC, ARG_BITS_256, X86_XMM0);
		reg_register_list(target, x86_zmm_regs, 8, ASM_REF_FVEC, ARG_BITS_512, X86_XMM0);
		reg_register_list(target, x86_control_regs, 4, ASM_REG_CTRL, ARG_BITS_32, X86_CR0);
	}
	else
	{
		reg_register_list(target, x64_quad_regs, 16, ASM_REG_INT, ARG_BITS_64, X86_RAX);
		reg_register_list(target, x86_long_regs, 16, ASM_REG_INT, ARG_BITS_32, X86_RAX);
		reg_register_list(target, x86_word_regs, 16, ASM_REG_INT, ARG_BITS_16, X86_RAX);
		reg_register_list(target, x86_low_byte_regs, 16, ASM_REG_INT, ARG_BITS_8, X86_RAX);
		reg_register_list(target, x86_high_byte_regs, 4, ASM_REG_INT, ARG_BITS_8, X86_RAX);
		reg_register_list(target, x86_xmm_regs, 16, ASM_REF_FVEC, ARG_BITS_128, X86_XMM0);
		reg_register_list(target, x86_ymm_regs, 16, ASM_REF_FVEC, ARG_BITS_256, X86_XMM0);
		reg_register_list(target, x86_zmm_regs, 16, ASM_REF_FVEC, ARG_BITS_512, X86_XMM0);
		reg_register_list(target, x86_control_regs, 4, ASM_REG_CTRL, ARG_BITS_64, X86_CR0);
	}
	// All registers that aren't preserved by a call.
	Clobbers call_mask = clobbers_make_from(cc_flag_mask, X86_RAX, X86_RCX, X86_RDX, X86_RSI, X86_RDI, X86_R8, X86_R9, X86_R10, X86_R11, -1);
	if (!is_x64) call_mask = clobbers_make_from(cc_flag_mask, X86_RAX, X86_RCX, X86_RDX, -1);
	for (int i = X86_XMM0; i <= (is_x64 ? X86_R31 : X86_MM7); i++) clobbers_add(&call_mask, i);
	// Linux and macOS only change the result registers, rcx and r11, the others also change caller-saved registers.
	Clobbers syscall_mask = clobbers_make_from(cc_flag_mask, X86_RAX, X86_RDX, X86_R11, X86_RCX, -1);
	if (target->os != OS_TYPE_LINUX && !os_is_apple(target->os)) syscall_mask = call_mask;
	Clobbers stack_mask = clobbers_make(X86_RSP, -1);
	// Older Linux versions zero r8-r11 on int 0x80
	Clobbers int_mask = is_x64 ? clobbers_make_from(rax_cc_mask, X86_R8, X86_R9, X86_R10, X86_R11, -1) : rax_cc_mask;
	// The BSDs return 64 bit results in eax and edx.
	if (!is_x64 && target->os != OS_TYPE_LINUX) clobbers_add(&int_mask, X86_RDX);
	Clobbers rdi_mask = clobbers_make(X86_RDI, -1);
	Clobbers rcx_mask = clobbers_make(X86_RCX, -1);

	if (!is_x64)
	{
		reg_instr_clob(target, "aaa", rax_cc_mask, NULL);
		reg_instr_clob(target, "into", cc_flag_mask, NULL);
		reg_instr_clob(target, "pushl", stack_mask, "r32/mem/imm32");
		reg_instr_clob(target, "popl", stack_mask, "w:r32/mem");
	}
	if (is_x64)
	{
		reg_instr_clob(target, "syscall", syscall_mask, NULL);
		reg_instr_clob(target, "pushq", stack_mask, "r64/mem/immi32");
		reg_instr_clob(target, "popq", stack_mask, "w:r64/mem");
		reg_instr_clob(target, "adcq", cc_flag_mask, "rw:r64/mem, r64/mem/immi32/immi8");
		reg_instr_clob(target, "addq", cc_flag_mask, "rw:r64/mem, r64/mem/immi32/immi8");
		reg_instr(target, "bswapq", "rw:r64");
		reg_instr_clob(target, "cltq", rax_mask, NULL);
		reg_instr(target, "cmovaq", "rw:r64, r64/mem");
		reg_instr(target, "cmovaeq", "rw:r64, r64/mem");
		reg_instr(target, "cmovbq", "rw:r64, r64/mem");
		reg_instr(target, "cmovbeq", "rw:r64, r64/mem");
		reg_instr_clob(target, "cmpxchgq", rax_cc_mask, "rw:r64/mem, r64");
		reg_instr_clob(target, "cmpxchg16b", rax_rdx_cc_mask, "rw:mem");
		reg_instr_clob(target, "decq", cc_flag_mask, "rw:r64/mem");
		reg_instr_clob(target, "divq",  rax_rdx_cc_mask, "r64/mem");
		reg_instr_clob(target, "idivq", rax_rdx_cc_mask, "r64/mem");
		reg_instr(target, "movsbq", "w:r64, r8/mem");
		reg_instr(target, "movzbq", "w:r64, r8/mem");
		reg_instr(target, "movswq", "w:r64, r16/mem");
		reg_instr(target, "movzwq", "w:r64, r16/mem");
		reg_instr(target, "movslq", "w:r64, r32/mem");
		reg_instr(target, "movq", "w:r64/mem/ctrl, r64/mem/ctrl/imm64"); // Seg
		reg_instr_clob(target, "orq", cc_flag_mask, "rw:r64/mem, r64/mem/immi32");
		reg_instr_clob(target, "negq", cc_flag_mask, "rw:r64/mem");
		reg_instr(target, "notq", "rw:r64/mem");
		reg_instr_clob(target, "xorq", cc_flag_mask, "rw:r64/mem, r64/mem/immi32");
		reg_instr_clob(target, "mulq", rax_rdx_cc_mask, "r64/mem");
		reg_instr_clob(target, "subq", cc_flag_mask, "rw:r64/mem, r64/mem/immi32");
		reg_instr_clob(target, "incq", cc_flag_mask, "rw:r64/mem");
		reg_instr_clob(target, "iretq", cc_flag_mask, NULL);
		reg_instr(target, "stui", NULL);
		reg_instr(target, "clui", NULL);
		reg_instr(target, "senduipi", "r64");
		reg_instr_clob(target, "uiret", cc_flag_mask, NULL);
		reg_instr_clob(target, "xaddq", cc_flag_mask, "rw:r64/mem, rw:r64");
		reg_instr(target, "xchgq", "rw:r64/mem, rw:r64/mem");
		reg_instr_clob(target, "cmpq", cc_flag_mask, "r64/mem, r64/mem/immi32");
		reg_instr_clob(target, "testq", cc_flag_mask, "r64/mem, r64/immi32");
		reg_instr(target, "leaq", "w:r64, mem");
	}
	reg_instr_clob(target, "adcb", cc_flag_mask, "rw:r8/mem, r8/mem/imm8");
	reg_instr_clob(target, "adcw", cc_flag_mask, "rw:r16/mem, r16/mem/imm16/immi8");
	reg_instr_clob(target, "adcl", cc_flag_mask, "rw:r32/mem, r32/mem/imm32/immi8");

	reg_instr_clob(target, "addb", cc_flag_mask, "rw:r8/mem, r8/mem/imm8");
	reg_instr_clob(target, "addw", cc_flag_mask, "rw:r16/mem, r16/mem/imm16/immi8");
	reg_instr_clob(target, "addl", cc_flag_mask, "rw:r32/mem, r32/mem/imm32/immi8");

	reg_instr(target, "addpd", "rw:v128, v128/mem");
	reg_instr(target, "addps", "rw:v128, v128/mem");
	reg_instr(target, "addsd", "rw:v128, v128/mem");
	reg_instr(target, "addss", "rw:v128, v128/mem");
	reg_instr(target, "vaddpd", "w:v128/v256/v512, v128/v256/v512, v128/v256/v512/mem");
	reg_instr(target, "vaddps", "w:v128/v256/v512, v128/v256/v512, v128/v256/v512/mem");
	reg_instr(target, "vaddsd", "w:v128, v128, v128/mem");
	reg_instr(target, "vaddss", "w:v128, v128, v128/mem");
	reg_instr(target, "bswapl", "rw:r32");
	for (int i = 0; i < 3; i++)
	{
		static const char *suffix = "bwl";
		int bits = 8 << i;
		reg_instr_clob(target, str_printf("cmp%c", suffix[i]), cc_flag_mask, str_printf("r%d/mem, r%d/mem/imm%d", bits, bits, bits));
		reg_instr_clob(target, str_printf("test%c", suffix[i]), cc_flag_mask, str_printf("r%d/mem, r%d/imm%d", bits, bits, bits));
	}
	reg_instr(target, "leaw", "w:r16, mem");
	reg_instr(target, "leal", "w:r32, mem");

	// Shifts
	static const char *shifts[] = { "shl", "sal", "shr", "sar", "rol", "ror", "rcl", "rcr" };
	for (int i = 0; i < (int)ELEMENTLEN(shifts); i++)
	{
		reg_instr_clob(target, shifts[i], cc_flag_mask, "rw:r8/r16/r32/r64, $cl/immu8");
		reg_instr_clob(target, str_printf("%sb", shifts[i]), cc_flag_mask, "rw:r8/mem, $cl/immu8");
		reg_instr_clob(target, str_printf("%sw", shifts[i]), cc_flag_mask, "rw:r16/mem, $cl/immu8");
		reg_instr_clob(target, str_printf("%sl", shifts[i]), cc_flag_mask, "rw:r32/mem, $cl/immu8");
		if (is_x64) reg_instr_clob(target, str_printf("%sq", shifts[i]), cc_flag_mask, "rw:r64/mem, $cl/immu8");
	}

	// Jumps and calls
	reg_instr(target, "jmp", is_x64 ? "label/r64/mem" : "label/r32/mem");
	reg_instr_clob(target, "call", clobbers_make_from(call_mask, X86_RSP, -1), is_x64 ? "label/r64/mem" : "label/r32/mem");
	static const char *jumps[] = {
		"ja", "jae", "jb", "jbe", "jc", "je", "jg", "jge", "jl", "jle", "jna", "jnae", "jnb", "jnbe", "jnc", "jne", "jng",
		"jnge", "jnl", "jnle", "jno", "jnp", "jns", "jnz", "jo", "jp", "jpe", "jpo", "js", "jz", "jecxz"
	};
	for (int i = 0; i < (int)ELEMENTLEN(jumps); i++) reg_instr(target, jumps[i], "label");
	if (is_x64) reg_instr(target, "jrcxz", "label");
	reg_instr_clob(target, "loop", rcx_mask, "label");
	reg_instr_clob(target, "loope", rcx_mask, "label");
	reg_instr_clob(target, "loopne", rcx_mask, "label");

	reg_instr_clob(target, "cbtw", rax_mask, NULL);
	reg_instr_clob(target, "cwtl", rax_mask, NULL);
	reg_instr_clob(target, "clc", cc_flag_mask, NULL);
	reg_instr_clob(target, "cld", cc_flag_mask, NULL);
	reg_instr(target, "clflush", "mem");
	reg_instr(target, "cmovaw", "rw:r16, r16/mem");
	reg_instr(target, "cmoval", "rw:r32, r32/mem");
	reg_instr(target, "cmovaew", "rw:r16, r16/mem");
	reg_instr(target, "cmovael", "rw:r32, r32/mem");
	reg_instr(target, "cmovbw", "rw:r16, r16/mem");
	reg_instr(target, "cmovbl", "rw:r32, r32/mem");
	reg_instr(target, "cmovbew", "rw:r16, r16/mem");
	reg_instr(target, "cmovbel", "rw:r32, r32/mem");
	reg_instr_clob(target, "cmpxchgb", rax_cc_mask,   "rw:r8/mem, r8");
	reg_instr_clob(target, "cmpxchgw", rax_cc_mask,   "rw:r16/mem, r16");
	reg_instr_clob(target, "cmpxchgl", rax_cc_mask,   "rw:r32/mem, r32");
	reg_instr_clob(target, "cmpxchg8b", rax_rdx_cc_mask, "rw:mem");
	reg_instr_clob(target, "decb", cc_flag_mask, "rw:r8/mem");
	reg_instr_clob(target, "decw", cc_flag_mask, "rw:r16/mem");
	reg_instr_clob(target, "decl", cc_flag_mask, "rw:r32/mem");
	reg_instr_clob(target, "divb",  rax_rdx_cc_mask, "r8/mem");
	reg_instr_clob(target, "divw",  rax_rdx_cc_mask, "r16/mem");
	reg_instr_clob(target, "divl",  rax_rdx_cc_mask, "r32/mem");
	reg_instr_clob(target, "idivb", rax_rdx_cc_mask, "r8/mem");
	reg_instr_clob(target, "idivw", rax_rdx_cc_mask, "r16/mem");
	reg_instr_clob(target, "idivl", rax_rdx_cc_mask, "r32/mem");

	reg_instr(target, "movb", "w:r8/mem, r8/mem/imm8");
	reg_instr(target, "movsbw", "w:r16, r8/mem");
	reg_instr(target, "movzbw", "w:r16, r8/mem");
	reg_instr(target, "movsbl", "w:r32, r8/mem");
	reg_instr(target, "movzbl", "w:r32, r8/mem");
	reg_instr(target, "movw", "w:r16/mem, r16/mem/imm16"); // Add seg
	reg_instr(target, "movswl", "w:r32, r16/mem");
	reg_instr(target, "movzwl", "w:r32, r16/mem");
	reg_instr(target, "movl", is_x64 ? "w:r32/mem, r32/mem/imm32" : "w:r32/mem/ctrl, r32/mem/ctrl/imm32");
	//reg_instr("mov", "wAARG_SEG | AARG_W, AARG_R16 | AARG_R64, 0); // Seg
	/*
	reg_instr("movabsb", AARG_R8 | AARG_IMM64, AARG_R8 | AARG_IMM64, 0); // Missing segment
	reg_instr("movawsw", AARG_R16 | AARG_IMM64, AARG_R16 | AARG_IMM64, 0); // Missing segment
	reg_instr("movalsl", AARG_R32 | AARG_IMM64, AARG_R32 | AARG_IMM64, 0); // Missing segment
	reg_instr("movaqsq", AARG_R64 | AARG_IMM64, AARG_R64 | AARG_IMM64, 0); // Missing segment*/
	reg_instr(target, "nop", NULL);
	reg_instr(target, "nopw", "r16/mem");
	reg_instr(target, "nopl", "r32/mem");
	reg_instr_clob(target, "orb", cc_flag_mask, "rw:r8/mem, r8/mem/imm8");
	reg_instr_clob(target, "orw", cc_flag_mask, "rw:r16/mem, r16/mem/imm16");
	reg_instr_clob(target, "orl", cc_flag_mask, "rw:r32/mem, r32/mem/imm32");
	reg_instr_clob(target, "negb", cc_flag_mask, "rw:r8/mem");
	reg_instr_clob(target, "negw", cc_flag_mask, "rw:r16/mem");
	reg_instr_clob(target, "negl", cc_flag_mask, "rw:r32/mem");
	reg_instr(target, "notb", "rw:r8/mem");
	reg_instr(target, "notw", "rw:r16/mem");
	reg_instr(target, "notl", "rw:r32/mem");
	reg_instr_clob(target, "xorb", cc_flag_mask, "rw:r8/mem, r8/mem/imm8");
	reg_instr_clob(target, "xorw", cc_flag_mask, "rw:r16/mem, r16/mem/imm16");
	reg_instr_clob(target, "xorl", cc_flag_mask, "rw:r32/mem, r32/mem/imm32");
	reg_instr_clob(target, "mulb", rax_cc_mask, "r8/mem");
	reg_instr_clob(target, "mulw", rax_rdx_cc_mask, "r16/mem");
	reg_instr_clob(target, "mull", rax_rdx_cc_mask, "r32/mem");
	reg_instr_clob(target, "subb", cc_flag_mask, "rw:r8/mem, r8/mem/imm8");
	reg_instr_clob(target, "subw", cc_flag_mask, "rw:r16/mem, r16/mem/imm16");
	reg_instr_clob(target, "subl", cc_flag_mask, "rw:r32/mem, r32/mem/imm32");
	reg_instr_clob(target, "cpuid",  clobbers_make_from(cc_flag_mask, X86_RAX, X86_RBX, X86_RCX, X86_RDX, -1), NULL);
	reg_instr(target, "hlt", NULL);
	reg_instr(target, "in", "w:$al/$ax/$eax, $dx/immu8");
	reg_instr_clob(target, "incb", cc_flag_mask, "rw:r8/mem");
	reg_instr_clob(target, "incw", cc_flag_mask, "rw:r16/mem");
	reg_instr_clob(target, "incl", cc_flag_mask, "rw:r32/mem");
	reg_instr_clob(target, "insb", rdi_mask, NULL);
	reg_instr_clob(target, "insw", rdi_mask, NULL);
	reg_instr_clob(target, "insl", rdi_mask, NULL);
	reg_instr_clob(target, "int", int_mask, "immu8");
	reg_instr_clob(target, "int3", cc_flag_mask, NULL);
	reg_instr_clob(target, "int1", cc_flag_mask, NULL);
	reg_instr(target, "invd", NULL);
	reg_instr(target, "invpcid", is_x64 ? "r64, mem" : "r32, mem");
	reg_instr(target, "invlpg", "mem");
	reg_instr(target, "invlpga", is_x64 ? "$ecx, $rax" : "$ecx, $eax");
	reg_instr_clob(target, "iret", cc_flag_mask, NULL);
	reg_instr_clob(target, "iretl", cc_flag_mask, NULL);
	reg_instr_clob(target, "iretw", cc_flag_mask, NULL);
	reg_instr_clob(target, "rdtsc",  clobbers_make_from(rax_mask, X86_RDX, -1), NULL);
	reg_instr_clob(target, "rdtscp",  clobbers_make_from(rax_mask, X86_RDX, X86_RCX, -1), NULL);
	reg_instr(target, "ret", NULL);
	reg_instr_clob(target, "push", stack_mask, "imm8");
	reg_instr_clob(target, "pushw", stack_mask, "r16/mem/imm16");
	reg_instr_clob(target, "popw", stack_mask, "w:r16/mem");

	reg_instr_clob(target, "xaddb", cc_flag_mask, "rw:r8/mem,  rw:r8");
	reg_instr_clob(target, "xaddw", cc_flag_mask, "rw:r16/mem, rw:r16");
	reg_instr_clob(target, "xaddl", cc_flag_mask, "rw:r32/mem, rw:r32");
	reg_instr(target, "xchgb", "rw:r8/mem, rw:r8/mem");
	reg_instr(target, "xchgw", "rw:r16/mem, rw:r16/mem");
	reg_instr(target, "xchgl", "rw:r32/mem, rw:r32/mem");

	reg_instr_clob(target, "xgetbv", rax_rdx_cc_mask , NULL);

	// BMI1
	reg_instr_clob(target, "andn", cc_flag_mask, "w:r32/r64, r32/r64, r32/r64/mem");
	reg_instr_clob(target, "bextr", cc_flag_mask, "w:r32/r64, r32/r64/mem, r32/r64");
	reg_instr_clob(target, "blsi", cc_flag_mask, "w:r32/r64, r32/r64/mem");
	reg_instr_clob(target, "blsmsk", cc_flag_mask, "w:r32/r64, r32/r64/mem");
	reg_instr_clob(target, "blsr", cc_flag_mask, "w:r32/r64, r32/r64/mem");
	reg_instr_clob(target, "tzcnt", cc_flag_mask, "w:r16/r32/r64, r16/r32/r64/mem");

	// LZCNT
	reg_instr_clob(target, "lzcnt", cc_flag_mask, "w:r16/r32/r64, r16/r32/r64/mem");

	// BMI2
	reg_instr_clob(target, "bzhi", cc_flag_mask, "w:r32/r64, r32/r64/mem, r32/r64");
	reg_instr(target, "mulx", "w:r32/r64, w:r32/r64, r32/r64/mem");
	reg_instr(target, "pdep", "w:r32/r64, r32/r64, r32/r64/mem");
	reg_instr(target, "pext", "w:r32/r64, r32/r64, r32/r64/mem");
	reg_instr(target, "rorx", "w:r32/r64, r32/r64/mem, imm8");
	reg_instr(target, "sarx", "w:r32/r64, r32/r64/mem, r32/r64");
	reg_instr(target, "shlx", "w:r32/r64, r32/r64/mem, r32/r64");
	reg_instr(target, "shrx", "w:r32/r64, r32/r64/mem, r32/r64");

	// ADX
	reg_instr_clob(target, "adcx", cc_flag_mask, "rw:r32/r64, r32/r64/mem");
	reg_instr_clob(target, "adox", cc_flag_mask, "rw:r32/r64, r32/r64/mem");

	// PCLMULQDQ
	reg_instr(target, "pclmulqdq", "rw:v128, v128/mem, imm8");
	reg_instr(target, "vpclmulqdq", "w:v128/v256/v512, v128/v256/v512, v128/v256/v512/mem, imm8");

	// SSE4.2 and VEX versions (no EVEX PCMPGTQ)
	// Wish I could split crc32[l,q] here since it's got weird encodings, but AT&T does it's suffixes off of
	// the source here, which I thought was worse. Ideally this has no suffixes anyway.
	reg_instr_clob(target, "crc32", cc_flag_mask, "rw:r32/r64, r8/r16/r32/r64");
	reg_instr_clob(target, "pcmpestri", rcx_cc_mask, "v128, v128, imm8");
	reg_instr_clob(target, "vpcmpestri", rcx_cc_mask, "v128, v128, imm8");
	reg_instr_clob(target, "pcmpestrm", xmm0_cc_mask, "v128, v128, imm8");
	reg_instr_clob(target, "vpcmpestrm", xmm0_cc_mask, "v128, v128, imm8");
	reg_instr_clob(target, "pcmpistri", rcx_cc_mask, "v128, v128, imm8");
	reg_instr_clob(target, "vpcmpistri", rcx_cc_mask, "v128, v128, imm8");
	reg_instr_clob(target, "popcnt", cc_flag_mask, "w:r16/r32/r64, r16/r32/r64/mem");
	reg_instr(target, "pcmpgtq", "rw:v128, v128/mem");
	reg_instr(target, "vpcmpgtq", "w:v128/v256, v128/v256, v128/v256/mem");

	// VZERO*
	reg_instr_clob(target, "vzeroupper", lo16_vec_mask, NULL);
	reg_instr_clob(target, "vzeroall", lo16_vec_mask, NULL);

	// AES VAES
	reg_instr(target, "aesdec", "rw:v128, v128/mem");
	reg_instr(target, "vaesdec", "w:v128/v256/v512, v128/v256/v512, v128/v256/v512/mem");
	reg_instr(target, "aesdeclast", "rw:v128, v128/mem");
	reg_instr(target, "vaesdeclast", "w:v128/v256/v512, v128/v256/v512, v128/v256/v512/mem");
	reg_instr(target, "aesenc", "rw:v128, v128/mem");
	reg_instr(target, "vaesenc", "w:v128/v256/v512, v128/v256/v512, v128/v256/v512/mem");
	reg_instr(target, "aesenclast", "rw:v128, v128/mem");
	reg_instr(target, "vaesenclast", "w:v128/v256/v512, v128/v256/v512, v128/v256/v512/mem");
	reg_instr(target, "aesimc", "w:v128, v128/mem");
	reg_instr(target, "vaesimc", "w:v128, v128/mem");
	reg_instr(target, "aeskeygenassist", "w:v128, v128/mem, imm8");
	reg_instr(target, "vaeskeygenassist", "w:v128, v128/mem, imm8");

	// AESKLE
	reg_instr_clob(target, "aesdec128kl", cc_flag_mask, "rw:v128, mem"); // 384 bit mem load
	reg_instr_clob(target, "aesdec256kl", cc_flag_mask, "rw:v128, mem"); // 512 bit mem load
	reg_instr_clob(target, "aesenc128kl", cc_flag_mask, "rw:v128, mem"); // 384 bit mem load
	reg_instr_clob(target, "aesenc256kl", cc_flag_mask, "rw:v128, mem"); // 512 bit mem load
	reg_instr_clob(target, "encodekey128", xmm_0_2_xmm_4_6_cc_mask, "w:r32, r32");
	reg_instr_clob(target, "encodekey256", xmm_0_6_cc_mask, "w:r32, r32");

	// AES_WIDE
	reg_instr_clob(target, "aesdecwide128kl", xmm_0_7_cc_mask, "mem"); // 384 bit mem load
	reg_instr_clob(target, "aesdecwide256kl", xmm_0_7_cc_mask, "mem"); // 512 bit mem load
	reg_instr_clob(target, "aesencwide128kl", xmm_0_7_cc_mask, "mem"); // 384 bit mem load
	reg_instr_clob(target, "aesencwide256kl", xmm_0_7_cc_mask, "mem"); // 512 bit mem load

	// KEY_LOCKER
	reg_instr_clob(target, "loadiwkey", rax_xmm0_cc_mask, "v128, v128");

	// SHA
	reg_instr(target, "sha1msg1", "rw:v128, v128/mem");
	reg_instr(target, "sha1msg2", "rw:v128, v128/mem");
	reg_instr(target, "sha1nexte", "rw:v128, v128/mem");
	reg_instr(target, "sha1rnds4", "rw:v128, v128/mem, imm8");
	reg_instr(target, "sha256msg1", "rw:v128, v128/mem");
	reg_instr(target, "sha256msg2", "rw:v128, v128/mem");
	reg_instr_clob(target, "sha256rnds2", xmm0_mask, "rw:v128, v128/mem");

	// SHA512
	reg_instr(target, "vsha512msg1", "rw:v256, v128");
	reg_instr(target, "vsha512msg2", "rw:v256, v256");
	reg_instr(target, "vsha512rnds2", "rw:v256, v256, v128");

	// SM3
	reg_instr(target, "vsm3msg1", "rw:v128, v128, v128/mem");
	reg_instr(target, "vsm3msg2", "rw:v128, v128, v128/mem");
	reg_instr(target, "vsm3rnds2", "rw:v128, v128, v128/mem, imm8");

	// SM4
	reg_instr(target, "vsm4key4", "w:v128/v256, v128/v256, v128/v256/mem");
	reg_instr(target, "vsm4rnds4", "w:v128/v256, v128/v256, v128/v256/mem");

	// RDRAND
	reg_instr_clob(target, "rdrand", cc_flag_mask, "w:r16/r32/r64");

	// RDSEED
	reg_instr_clob(target, "rdseed", cc_flag_mask, "w:r16/r32/r64");

	// LGDT, LIDT
	reg_instr(target, "lgdt", "mem");
	reg_instr(target, "lidt", "mem");
}

bool asm_is_supported(ArchType arch)
{
	switch (arch)
	{
		case ARCH_TYPE_X86:
		case ARCH_TYPE_X86_64:
		case ARCH_TYPE_RISCV32:
		case ARCH_TYPE_RISCV64:
		case ARCH_TYPE_AARCH64:
			return true;
		default:
			return false;
	}
}

static void scratch_append_bit(const char *name, const char *string, bool *has_print_reg)
{
	if (*has_print_reg)
	{
		scratch_buffer_append("/");
	}
	else
	{
		*has_print_reg = true;
	}
	scratch_buffer_append(name);
	scratch_buffer_append(string);
}

static void scratch_append_bits(const char *name, AsmArgBits bits)
{
	bool has_print = false;
	if (bits & ARG_BITS_512) scratch_append_bit(name, "512", &has_print);
	if (bits & ARG_BITS_256) scratch_append_bit(name, "256", &has_print);
	if (bits & ARG_BITS_128) scratch_append_bit(name, "128", &has_print);
	if (bits & ARG_BITS_80) scratch_append_bit(name, "80", &has_print);
	if (bits & ARG_BITS_64) scratch_append_bit(name, "64", &has_print);
	if (bits & ARG_BITS_32) scratch_append_bit(name, "32", &has_print);
	if (bits & ARG_BITS_20) scratch_append_bit(name, "20", &has_print);
	if (bits & ARG_BITS_16) scratch_append_bit(name, "16", &has_print);
	if (bits & ARG_BITS_12) scratch_append_bit(name, "12", &has_print);
	if (bits & ARG_BITS_8) scratch_append_bit(name, "8", &has_print);
	if (bits & ARG_BITS_6) scratch_append_bit(name, "6", &has_print);
	if (bits & ARG_BITS_5) scratch_append_bit(name, "5", &has_print);
}

static void arm_arg_to_scratch(AsmArgType type)
{
	scratch_buffer_clear();
	if (type.is_write && !type.is_readwrite) scratch_buffer_append("w");
	if (type.is_readwrite)  scratch_buffer_append("rw");
	if (type.is_early_clobber) scratch_buffer_append("&");
	if (scratch_buffer_len()) scratch_buffer_append(":");
	bool has_print = false;
	if (type.imm_arg_ubits)
	{
		scratch_append_bits("immu", type.imm_arg_ubits);
		has_print = true;
	}
	if (type.imm_arg_ibits)
	{
		if (has_print) scratch_buffer_append("/");
		scratch_append_bits("imm", type.imm_arg_ibits);
		has_print = true;
	}
	if (type.ireg_bits)
	{
		if (has_print) scratch_buffer_append("/");
		scratch_append_bits("r", type.ireg_bits);
		has_print = true;
	}
	if (type.float_bits)
	{
		if (has_print) scratch_buffer_append("/");
		scratch_append_bits("f", type.float_bits);
		has_print = true;
	}
	if (type.vec_bits)
	{
		if (has_print) scratch_buffer_append("/");
		scratch_append_bits("v", type.vec_bits);
		has_print = true;
	}
	if (type.is_label)
	{
		if (has_print) scratch_buffer_append("/");
		scratch_buffer_append("label");
		has_print = true;
	}
	if (type.is_ctrl)
	{
		if (has_print) scratch_buffer_append("/");
		scratch_buffer_append("ctrl");
		has_print = true;
	}
	if (type.is_address)
	{
		if (has_print) scratch_buffer_append("/");
		scratch_buffer_append("mem");
		has_print = true;
	}
	for (int i = 0; i < MAX_ASM_FIXED_REGS && type.fixed_regs[i]; i++)
	{
		if (has_print) scratch_buffer_append("/");
		scratch_buffer_append(type.fixed_regs[i]->name);
		has_print = true;
	}
}

static int comp(const void *a_ptr, const void *b_ptr)
{
	const AsmInstruction *a = a_ptr;
	const AsmInstruction *b = b_ptr;
	if (a->name == b->name) return 0;
	if (!a->name) return -1;
	if (!b->name) return 1;
	return strcmp(a->name, b->name);
}

static void print_arch_asm(PlatformTarget *target)
{
	AsmInstruction instructions[ASM_INSTRUCTION_MAX];
	memcpy(instructions, target->instructions, sizeof(target->instructions));
	qsort(instructions, ASM_INSTRUCTION_MAX, sizeof(instructions[0]), comp);
	printf("+------------+--------------------------------+-----------------------------------------------------------------------+\n");
	printf("| instr      | clobbers                       | args                                                                  |\n");
	printf("+------------+--------------------------------+-----------------------------------------------------------------------+\n");
	for (int i = 0; i < ASM_INSTRUCTION_MAX; i++)
	{
		AsmInstruction *instruction = &instructions[i];
		if (!instruction->name) continue;
		printf("| %-10s | ", instruction->name);
		scratch_buffer_clear();
		Clobbers clobbers = instruction->mask;
		for (int cl = 0; cl < MAX_CLOBBER_FLAGS; cl++)
		{
			if (!(clobbers.mask[cl / 64] & (1ULL << (cl % 64)))) continue;
			const char *name = target->clobber_name_list[cl];
			if (!name) continue;
			scratch_buffer_append(name);
			scratch_buffer_append(", ");
		}
		if (scratch_buffer_len()) scratch_buffer_delete(2);
		printf("%-30s | ", scratch_buffer_to_string());
		int len = 0;
		for (int j = 0; j < instruction->param_count; j++)
		{
			if (j != 0)
			{
				len += 2;
				printf(", ");
			}
			arm_arg_to_scratch(instruction->param[j]);
			printf("%s", scratch_buffer_to_string());
			len += scratch_buffer_len();
		}
		for (int j = 0; j < 70 - len; j++) printf(" ");
		printf("|\n");
	}
	printf("+------------+--------------------------------+-----------------------------------------------------------------------+\n");
}
void print_asm(PlatformTarget *target)
{
	init_asm(target);
	switch (target->arch)
	{
		case ARCH_TYPE_X86_64:
		case ARCH_TYPE_X86:
		case ARCH_TYPE_AARCH64:
		case ARCH_TYPE_AARCH64_32:
		case ARCH_TYPE_AARCH64_BE:
		case ARCH_TYPE_RISCV32:
		case ARCH_TYPE_RISCV64:
			print_arch_asm(target);
			return;
		default:
			printf("Printing ASM for target is not yet supported.");
			return;
	}
}
void init_asm(PlatformTarget *target)
{
	if (target->asm_initialized) return;
	target->asm_initialized = true;
	switch (target->arch)
	{
		case ARCH_TYPE_X86_64:
		case ARCH_TYPE_X86:
			init_asm_x86(target);
			return;
		case ARCH_TYPE_AARCH64:
		case ARCH_TYPE_AARCH64_BE:
			init_asm_aarch64(target);
			return;
		case ARCH_TYPE_ARM:
		case ARCH_TYPE_ARMB:
		case ARCH_TYPE_THUMB:
		case ARCH_TYPE_THUMBEB:
			init_asm_arm(target);
			return;
		case ARCH_TYPE_WASM64:
		case ARCH_TYPE_WASM32:
			init_asm_wasm(target);
			return;
		case ARCH_TYPE_AVR:
			error_exit("AVR asm support not yet available.");
		case ARCH_TYPE_XTENSA:
			error_exit("Xtensa asm support not yet available.");
		case ARCH_TYPE_UNKNOWN:
			error_exit("Unknown arch does not support asm.");
			UNREACHABLE_VOID
		case ARCH_TYPE_PPC:
		case ARCH_TYPE_PPC64:
		case ARCH_TYPE_PPC64LE:
			init_asm_ppc(target);
			return;
		case ARCH_TYPE_RISCV32:
		case ARCH_TYPE_RISCV64:
			init_asm_riscv(target);
			return;
		case ARCH_UNSUPPORTED:
			error_exit("Arch is unsupported and does not support inline asm.");
	}
	UNREACHABLE_VOID
}
