// Copyright (c) 2022-2023 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.
#pragma once

#include "compiler/compiler_internal.h"

void init_asm_aarch64(PlatformTarget *target);
void init_asm_riscv(PlatformTarget *target);
void init_asm_x86(PlatformTarget *target);

void reg_instr(PlatformTarget *target, const char *name, const char *args);
void reg_instr_clob(PlatformTarget *target, const char *name, Clobbers mask, const char *args);
void reg_instr_list(PlatformTarget *target, Clobbers mask, const char *args, const char **names);
void reg_register(PlatformTarget *target, const char *name, AsmRegisterType reg_type, AsmArgBits bits, unsigned clobber_id);
void reg_register_list(PlatformTarget *target, const char **names, int count, AsmRegisterType param, int bitsize, int first_clobber);
