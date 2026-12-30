// Copyright (c) 2022-2023 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.
#include "compiler/asm/asm_internal.h"
#include "compiler/asm/riscv.h"
#include "compiler/asm/riscv_instructions.h"

void init_asm_riscv(PlatformTarget *target)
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
	Clobbers v_mask = clobbers_make(RISCV_V0, -1);
	for (int i = RISCV_V0; i <= RISCV_V31; i++)
	{
		clobbers_add(&call_mask, i);
		clobbers_add(&ecall_mask, i);
		clobbers_add(&v_mask, i);
	}

	// On RV32 r64 is a 32 bit register
	// load
	reg_instr(target, "li", is_rv64 ? "w:r64, imm64" : "w:r64, imm32");
	reg_instr(target, "la", "w:r64, label");
	// Misc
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
	int float_bits = ARG_BITS_16 | ARG_BITS_32 | ARG_BITS_64 | ARG_BITS_128;
	reg_register_list(target, riscv_float_regs, 32, ASM_REG_FLOAT, float_bits, RISCV_F0);
	reg_register_list(target, riscv_abi_float_regs, 32, ASM_REG_FLOAT, float_bits, RISCV_F0);
	reg_register_list(target, riscv_vector_regs, 32, ASM_REG_IVEC, ARG_BITS_128, RISCV_V0);
	init_asm_riscv_generated(target, v_mask);
}
