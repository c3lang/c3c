// Copyright (c) 2022-2023 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.
#include "compiler/asm/asm_internal.h"
#include "compiler/asm/aarch64.h"
#include "compiler/asm/aarch64_instructions.h"

void init_asm_aarch64(PlatformTarget *target)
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

	reg_instr(target, "adr", "w:r64, label/imm32");
	reg_instr(target, "adrp", "w:r64, imm64");
	reg_instr(target, "b", "label/imm64");
	reg_instr(target, "b.al", "label/imm64");
	static const char *conditions[] = { "eq", "ne", "cs", "hs", "cc", "lo", "mi", "pl", "vs", "vc", "hi", "ls", "ge", "lt", "gt", "le" };
	for (int i = 0; i < (int)ELEMENTLEN(conditions); i++)
	{
		reg_instr(target, str_printf("b.%s", conditions[i]), "label/imm64");
		reg_instr(target, str_printf("b%s", conditions[i]), "label/imm64");
	}
	reg_instr(target, "bfi", "rw:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "bfxil", "rw:r32/r64, r32/r64, immu6, immu8");
	reg_instr_clob(target, "bl", call_mask, "label/imm64");
	reg_instr_clob(target, "blr", call_mask, "r64");
	reg_instr(target, "br", "r64");
	reg_instr(target, "cbnz", "r32/r64, label/imm64");
	reg_instr(target, "cbz", "r32/r64, label/imm64");
	reg_instr_clob(target, "cmn", cc_flag_mask, "r32/r64, r32/r64/immu12");
	reg_instr_clob(target, "cmp", cc_flag_mask, "r32/r64, r32/r64/immu12");
	reg_instr(target, "lslv", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "lsrv", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "mneg", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "mov", "w:r32/r64/v64/v128, r32/r64/v64/v128/imm64");
	reg_instr(target, "movk", "rw:r32/r64, immu16");
	reg_instr(target, "movn", "w:r32/r64, immu16");
	reg_instr(target, "movz", "w:r32/r64, immu16");
	reg_instr(target, "mvn", "w:r32/r64/v64/v128, r32/r64/v64/v128");
	reg_instr_clob(target, "negs", cc_flag_mask, "w:r32/r64, r32/r64");
	reg_instr(target, "ngc", "w:r32/r64, r32/r64");
	reg_instr_clob(target, "ngcs", cc_flag_mask, "w:r32/r64, r32/r64");
	reg_instr(target, "ret", NULL);
	reg_instr(target, "rorv", "w:r32/r64, r32/r64, r32/r64");
	reg_instr(target, "sbfiz", "w:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "sbfx", "w:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "smnegl", "w:r64, r32, r32");
	reg_instr_clob(target, "svc", clobbers_make_from(cc_flag_mask, AARCH64_R0, AARCH64_R1, -1), "immu16");
	reg_instr(target, "sxtb", "w:r32/r64, r32");
	reg_instr(target, "sxth", "w:r32/r64, r32");
	reg_instr(target, "sxtw", "w:r64, r32");
	reg_instr(target, "tbnz", "r32/r64, immu6, label/imm64");
	reg_instr(target, "tbz", "r32/r64, immu6, label/imm64");
	reg_instr_clob(target, "tst", cc_flag_mask, "r32/r64, r32/r64/imm64");
	reg_instr(target, "ubfiz", "w:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "ubfx", "w:r32/r64, r32/r64, immu6, immu8");
	reg_instr(target, "umnegl", "w:r64, r32, r32");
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
	init_asm_aarch64_generated(target);
}
