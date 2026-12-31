// Copyright (c) 2022-2023 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.
#include "compiler/asm/asm_internal.h"

#define ASM_PTR_HASH(name__) (uint32_t)(((uintptr_t)name__  * 31) ^ ((uintptr_t)name__ >> 15))

static const Clobbers NO_CLOBBER = { .mask[0] = 0 };


// The same name may be used with different numbers of arguments.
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
			case 'f':
				arg_type.float_bits |= parse_bits(desc);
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

void reg_instr_clob(PlatformTarget *target, const char *name, Clobbers mask, const char *args)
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
	ASSERT(asm_instr_by_name(instr->name, param_count) == instr);
	for (int i = 0; i < param_count; i++)
	{
		if (target->arch == ARCH_TYPE_X86) instr->param[i].ireg_bits &= ~ARG_BITS_64;
		if (target->arch == ARCH_TYPE_RISCV32 && instr->param[i].ireg_bits) instr->param[i].ireg_bits = ARG_BITS_32;
	}
}

void reg_instr(PlatformTarget *target, const char *name, const char *args)
{
	reg_instr_clob(target, name, NO_CLOBBER, args);
}

void reg_instr_list(PlatformTarget *target, Clobbers mask, const char *args, const char **names)
{
	for (; *names; names++) reg_instr_clob(target, *names, mask, args);
}

void reg_register(PlatformTarget *target, const char *name, AsmRegisterType reg_type, AsmArgBits bits, unsigned clobber_id)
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

void reg_register_list(PlatformTarget *target, const char **names, int count, AsmRegisterType param, int bitsize, int first_clobber)
{
	for (int i = 0; i < count; i++) reg_register(target, names[i], param, bitsize, i + first_clobber);
}

// Returns another version of the instruction if there is none with the right number of arguments.
AsmInstruction *asm_instr_by_name(const char *name, int arg_count)
{
	uint32_t hash = ASM_PTR_HASH(name);
	uint32_t slot = hash & ASM_INSTRUCTION_MASK;
	AsmInstruction *found = NULL;
	while (1)
	{
		AsmInstruction *inst = &compiler.platform.instructions[slot];
		if (!inst->name) return found;
		if (inst->name == name)
		{
			if (inst->param_count == arg_count) return inst;
			found = inst;
		}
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


static void init_asm_wasm(PlatformTarget *target)
{
	error_exit("WASM asm not complete.");
}

static void init_asm_arm(PlatformTarget *target)
{
	error_exit("ARM asm not complete.");
}

static void init_asm_ppc(PlatformTarget *target)
{
	error_exit("PPC asm not complete.");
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
	if (a->name == b->name) return a->param_count - b->param_count;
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
