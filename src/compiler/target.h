#pragma once
// Copyright (c) 2020-2024 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.

#define MAX_ASM_INSTRUCTION_PARAMS 6
#define CLOBBER_FLAG_ELEMENTS 4
#define MAX_CLOBBER_FLAGS (64 * CLOBBER_FLAG_ELEMENTS)
#define ASM_INSTRUCTION_MAX 0x1000
#define ASM_INSTRUCTION_MASK (ASM_INSTRUCTION_MAX - 1)
#define ASM_REGISTER_MAX 4096
#define ASM_REGISTER_MASK (ASM_REGISTER_MAX - 1)
#define MAX_ASM_FIXED_REGS 3

typedef struct
{
	int align;
	int pref_align;
} AlignData;

typedef struct
{
	const char *name;
	AsmRegisterType type;
	AsmArgBits bits;
	int clobber_index;
} AsmRegister;

typedef struct
{
	bool is_write : 1;
	bool is_readwrite : 1;
	bool is_early_clobber : 1;
	bool is_address : 1;
	bool is_label : 1;
	bool is_ctrl : 1;
	AsmArgBits imm_arg_ubits : 16;
	AsmArgBits imm_arg_ibits : 16;
	AsmArgBits ireg_bits : 16;
	AsmArgBits float_bits : 16;
	AsmArgBits vec_bits : 16;
	AsmRegister *fixed_regs[MAX_ASM_FIXED_REGS]; // Specific registers accepted
} AsmArgType;

#define CPU_FEATURE_WORDS 3

typedef struct CpuFeatures
{
	unsigned long long bits[CPU_FEATURE_WORDS];
} CpuFeatures;

typedef struct
{
	uint64_t mask[CLOBBER_FLAG_ELEMENTS];
	bool memory;
} Clobbers;

typedef struct
{
	char string[4096];
	int constraint_len;
} ClobberList;

typedef struct
{
	const char *name;
	AsmArgType param[MAX_ASM_INSTRUCTION_PARAMS]; // Types of arguments available in each slot
	int param_count;
	Clobbers mask;                                // Which will it clobber
} AsmInstruction;

typedef struct
{
	const char *target_triple;
#if LLVM_AVAILABLE
    int llvm_opt_level;
#endif
	const char *cpu;
	const char *features;
	CpuFeatures cpu_features;
	const char **cpu_feature_names;
	int cpu_feature_count;
	const char *dylib_suffix;
	Warnings warning;
	ArchType arch;
	OsType os;
	VendorType vendor;
	EnvironmentType environment_type;
	ObjectFormatType object_format;
	int alloca_address_space;
	ABI abi;
	AlignData integers[BITSIZES_LEN];
	AlignData floats[BITSIZES_LEN];
	AlignData floats_pref[BITSIZES_LEN];
	RelocModel reloc_model;
	bool use_dso_local;
	bool pic_required : 1;
	bool signed_c_char : 1;
	FloatABI float_abi : 3;
	int default_number_regs_x86 : 8;
	bool use_comdat : 1;
	bool noredzone : 1;
	union
	{
		struct
		{
			bool return_small_struct_in_reg_abi : 1;
			bool use_soft_float : 1;
			bool is_mcu_api : 1;
		} x86;
		struct
		{
			int align_simd_default : 16;
			bool win64_simd_as_array : 1;
			bool soft_float : 1;
			bool is_win64 : 1;
			bool is_mingw64 : 1;
			bool pass_int128_vector_in_mem : 1;
			int native_vector_size_avx;
		} x64;
		struct
		{
			bool is_32_bit : 1;
		} mips;
		struct
		{
			bool is_aapcs : 1;
			bool is_darwin_pcs : 1;
		} aarch64;
		struct
		{
			bool is_win32 : 1;
			ARMVariant variant : 3;
			ARMABIVariant abi_variant : 3;
		} arm;
		struct
		{
			bool is_softfp : 1;
		} ppc;
		struct
		{
			bool is_softfp : 1;
			bool is_elfv2 : 1;
			bool has_qpx : 1;
		} ppc64;
		struct
		{
			int xlen;
			int flen;
		} riscv;
		struct
		{
			bool has_vector : 1;
		} systemz;
	};
	bool big_endian;
	bool emulated_tls;
	bool tls_supported;
	bool asm_supported;
	bool float16;
	bool vec128i;
	bool vec64i;
	bool vec128f;
	bool vec64f;
	bool int128;
	AlignData align_pointer;
	int align_max_vector;
	int align_max_tls;
	int align_large_array;
	int width_pointer;
	int width_register;
	int width_vector;
	int width_c_short;
	int width_c_int;
	int width_c_long;
	int width_c_long_long;
	int width_c_long_double;
	int width_c_wchar;
	int width_c_wint;
	int width_large_array_min;
	int reg_param_max;
	int sse_reg_param_max;
	int builtin_ms_valist;
	int aarch64sve_types;
	char *platform_name;
	// MinGlobalAlign is used by Clang for SystemZ and Lanai targets.

	bool asm_initialized;
	const char **clobber_name_list;
	const char *extra_clobbers;
	AsmRegister registers[ASM_REGISTER_MAX];
	AsmInstruction instructions[ASM_INSTRUCTION_MAX];
	int register_count;

} PlatformTarget;

ArchType target_host_arch(void);

static inline bool is_pie_pic(RelocModel reloc)
{
	switch (reloc)
	{
		case RELOC_DEFAULT:
		case RELOC_NONE:
			return false;
		case RELOC_SMALL_PIC:
		case RELOC_BIG_PIC:
		case RELOC_SMALL_PIE:
		case RELOC_BIG_PIE:
			return true;
	}
	UNREACHABLE
}


