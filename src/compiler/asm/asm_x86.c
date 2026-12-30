// Copyright (c) 2022-2023 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.
#include "compiler/asm/asm_internal.h"
#include "compiler/asm/x86.h"
#include "compiler/asm/x86_instructions.h"

void init_asm_x86(PlatformTarget* target)
{
	Clobbers cc_flag_mask = clobbers_make(X86_CC, -1);
	Clobbers rax_cc_mask = clobbers_make_from(cc_flag_mask, X86_RAX, -1);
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
	Clobbers rcx_mask = clobbers_make(X86_RCX, -1);

	if (!is_x64)
	{
		reg_instr_clob(target, "aaa", rax_cc_mask, NULL);
		reg_instr_clob(target, "into", cc_flag_mask, NULL);
		reg_instr(target, "invpcid", "r32, mem");
		reg_instr_clob(target, "pushl", stack_mask, "r32/mem/imm32");
		reg_instr_clob(target, "popl", stack_mask, "w:r32/mem");
	}
	if (is_x64)
	{
		reg_instr_clob(target, "syscall", syscall_mask, NULL);
		reg_instr_clob(target, "iretq", cc_flag_mask, NULL);
		reg_instr_clob(target, "uiret", cc_flag_mask, NULL);
		reg_instr(target, "xchgq", "rw:r64/mem, rw:r64/mem");
	}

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
	static const char *far_sizes[] = { "", "w", "l", "q" };
	for (int i = 0; i < (is_x64 ? 4 : 3); i++)
	{
		reg_instr(target, str_printf("ljmp%s", far_sizes[i]), "label/mem");
		reg_instr_clob(target, str_printf("lcall%s", far_sizes[i]), clobbers_make_from(call_mask, X86_RSP, -1), "label/mem");
	}
	static const char *jumps[] = {
		"ja", "jae", "jb", "jbe", "jc", "je", "jg", "jge", "jl", "jle", "jna", "jnae", "jnb", "jnbe", "jnc", "jne", "jng",
		"jnge", "jnl", "jnle", "jno", "jnp", "jns", "jnz", "jo", "jp", "jpe", "jpo", "js", "jz", "jecxz"
	};
	for (int i = 0; i < (int)ELEMENTLEN(jumps); i++) reg_instr(target, jumps[i], "label");
	if (is_x64) reg_instr(target, "jrcxz", "label");
	reg_instr_clob(target, "loop", rcx_mask, "label");
	reg_instr_clob(target, "loope", rcx_mask, "label");
	reg_instr_clob(target, "loopne", rcx_mask, "label");
	reg_instr_clob(target, "loopz", rcx_mask, "label");
	reg_instr_clob(target, "loopnz", rcx_mask, "label");

	reg_instr(target, "movq", is_x64 ? "w:r64/v128/mem/ctrl, r64/v128/mem/ctrl/imm64" : "w:v128/mem, v128/mem"); // Seg
	reg_instr(target, "movl", is_x64 ? "w:r32/mem, r32/mem/imm32" : "w:r32/mem/ctrl, r32/mem/ctrl/imm32");
	//reg_instr("mov", "wAARG_SEG | AARG_W, AARG_R16 | AARG_R64, 0); // Seg
	/*
	reg_instr("movabsb", AARG_R8 | AARG_IMM64, AARG_R8 | AARG_IMM64, 0); // Missing segment
	reg_instr("movawsw", AARG_R16 | AARG_IMM64, AARG_R16 | AARG_IMM64, 0); // Missing segment
	reg_instr("movalsl", AARG_R32 | AARG_IMM64, AARG_R32 | AARG_IMM64, 0); // Missing segment
	reg_instr("movaqsq", AARG_R64 | AARG_IMM64, AARG_R64 | AARG_IMM64, 0); // Missing segment*/
	reg_instr(target, "in", "w:$al/$ax/$eax, $dx/immu8");
	reg_instr_clob(target, "int", int_mask, "immu8");
	reg_instr_clob(target, "int3", cc_flag_mask, NULL);
	reg_instr_clob(target, "int1", cc_flag_mask, NULL);
	reg_instr(target, "invlpga", is_x64 ? "$ecx, $rax" : "$ecx, $eax");
	reg_instr_clob(target, "iret", cc_flag_mask, NULL);
	reg_instr_clob(target, "iretl", cc_flag_mask, NULL);
	reg_instr_clob(target, "iretw", cc_flag_mask, NULL);
	reg_instr(target, "ret", NULL);
	reg_instr(target, "vmload", NULL);
	reg_instr_clob(target, "push", stack_mask, "imm8");
	reg_instr_clob(target, "pushw", stack_mask, "r16/mem/imm16");

	reg_instr(target, "xchgb", "rw:r8/mem, rw:r8/mem");
	reg_instr(target, "xchgw", "rw:r16/mem, rw:r16/mem");
	reg_instr(target, "xchgl", "rw:r32/mem, rw:r32/mem");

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

	// SSE4.2
	// Wish I could split crc32[l,q] here since it's got weird encodings, but AT&T does it's suffixes off of
	// the source here, which I thought was worse. Ideally this has no suffixes anyway.
	reg_instr_clob(target, "crc32", cc_flag_mask, "rw:r32/r64, r8/r16/r32/r64");
	reg_instr_clob(target, "popcnt", cc_flag_mask, "w:r16/r32/r64, r16/r32/r64/mem");

	// VZERO*
	reg_instr_clob(target, "vzeroupper", lo16_vec_mask, NULL);
	reg_instr_clob(target, "vzeroall", lo16_vec_mask, NULL);

	// RDRAND
	reg_instr_clob(target, "rdrand", cc_flag_mask, "w:r16/r32/r64");

	// RDSEED
	reg_instr_clob(target, "rdseed", cc_flag_mask, "w:r16/r32/r64");

	// LGDT, LIDT
	reg_instr(target, "lgdt", "mem");
	reg_instr(target, "lidt", "mem");

	init_asm_x86_generated(target);
}
