// Copyright (c) 2019-2023 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by the GNU LGPLv3.0 license
// a copy of which can be found in the LICENSE file.

#include <iso646.h>

#include "compiler_internal.h"

typedef struct SymtabEntry_
{
	struct SymtabEntry_* next;
	const char* symbol;
	uint32_t index;
	uint32_t key_len;
	TokenType type;
} SymtabEntry;

typedef struct
{
	SymtabEntry **bucket;
	size_t bucket_max;
	size_t bucket_mask;
} SymTab;


typedef struct _Entry
{
	const char *key;
	uint32_t key_len;
	uint32_t hash;
	void *value;
} Entry;


static SymTab symtab;

const char *attribute_list[NUMBER_OF_ATTRIBUTES];
const char *builtin_list[NUMBER_OF_BUILTINS];
const char *builtin_defines[NUMBER_OF_BUILTIN_DEFINES];
const char *type_property_list[NUMBER_OF_TYPE_PROPERTIES];
const char *builtin_feats[NUMBER_OF_BUILTIN_FEATURES];
const char *kw_at_align;
const char *kw_at_clobber;
const char *kw_at_deprecated;
const char *kw_at_ensure;
const char *kw_at_enum_lookup;
const char *kw_at_jump;
const char *kw_at_param;
const char *kw_at_pure;
const char *kw_at_require;
const char *kw_at_return;
const char *kw_at_simd;
const char *kw_alignment;
const char *kw_bitoffset;
const char *kw_bitsize;
const char *kw_cname;
const char *kw_description;
const char *kw_drop;
const char *kw_emit;
const char *kw_excuse;
const char *kw_generic_args;
const char *kw_generic_qname;
const char *kw_get;
const char *kw_get_tag;
const char *kw_has_tag;
const char *kw_in;
const char *kw_init;
const char *kw_inout;
const char *kw_is_anonymous;
const char *kw_is_const;
const char *kw_is_nested;
const char *kw_is_ordered;
const char *kw_has_equals;
const char *kw_kind;
const char *kw_len;
const char *kw_libc;
const char *kw_main;
const char *kw_members;
const char *kw_memcmp;
const char *kw_mainstub;
const char *kw_name;
const char *kw_qname;
const char *kw_offset;
const char *kw_ordinal;
const char *kw_default_value;
const char *kw_out;
const char *kw_own;
const char *kw_param_struct;
const char *kw_params;
const char *kw_ptr;
const char *kw_return;
const char *kw_returns;
const char *kw_self;
const char *kw_set;
const char *kw_simd;
const char *kw_size;
const char *kw_std;
const char *kw_compiler_rt;
const char *kw_std__core;
const char *kw_std__core__types;
const char *kw_std__core__runtime;
const char *kw_std__io;
const char *kw_tags;
const char *kw_type;
const char *kw_typekind;
const char *kw_winmain;
const char *kw_wmain;
const char *kw_FILE_NOT_FOUND;
const char *kw_IoError;

void symtab_destroy(void)
{
	free(symtab.bucket);
}



void symtab_init(uint32_t capacity)
{
	if (capacity < 0x100) error_exit("Too small symtab size.");
	capacity = next_highest_power_of_2(capacity);
	symtab.bucket_max = capacity;
	symtab.bucket_mask = capacity - 1;

	size_t size = capacity * sizeof(SymtabEntry*);
	symtab.bucket = cmalloc(size);
	// Touch all pages to improve perf(!)
	memset(symtab.bucket, 0, size);

	// Add keywords.
	for (TokenType i = TOKEN_FIRST_KEYWORD; i <= TOKEN_LAST_KEYWORD; i++)
	{
		TokenType type = i;
		const char* name = token_type_to_string(type);
		uint32_t len = (uint32_t)strlen(name);
		const char* interned = symtab_add(name, (uint32_t)strlen(name), fnv1a(name, len), &type);
		switch (type)
		{
			case TOKEN_RETURN:
				kw_return = interned;
				break;
			default:
				break;
		}
		ASSERT(type == i);
		ASSERT(symtab_add(name, (uint32_t)strlen(name), fnv1a(name, len), &type) == interned);
	}

	// Init some constant idents
#define KW_DEF(x) symtab_add(x, sizeof(x) - 1, fnv1a(x, sizeof(x) - 1), &type)
	TokenType type = TOKEN_CONST_IDENT;
	builtin_defines[BUILTIN_DEF_DATE] = KW_DEF("DATE");
	builtin_defines[BUILTIN_DEF_FILE] = KW_DEF("FILE");
	builtin_defines[BUILTIN_DEF_FILEPATH] = KW_DEF("FILEPATH");
	builtin_defines[BUILTIN_DEF_FUNCTION] = KW_DEF("FUNCTION");
	builtin_defines[BUILTIN_DEF_FUNC] = KW_DEF("FUNC");
	builtin_defines[BUILTIN_DEF_LINE] = KW_DEF("LINE");
	builtin_defines[BUILTIN_DEF_LINE_RAW] = KW_DEF("LINE_RAW");
	builtin_defines[BUILTIN_DEF_MODULE] = KW_DEF("MODULE");
	builtin_defines[BUILTIN_DEF_PANIC_FN] = KW_DEF("PANIC_FN");
	builtin_defines[BUILTIN_DEF_TIME] = KW_DEF("TIME");
	builtin_defines[BUILTIN_DEF_BENCHMARK_NAMES] = KW_DEF("BENCHMARK_NAMES");
	builtin_defines[BUILTIN_DEF_BENCHMARK_FNS] = KW_DEF("BENCHMARK_FNS");
	builtin_defines[BUILTIN_DEF_TEST_NAMES] = KW_DEF("TEST_NAMES");
	builtin_defines[BUILTIN_DEF_TEST_FNS] = KW_DEF("TEST_FNS");

	builtin_feats[BF_AARCH64] = KW_DEF("AARCH64");
	builtin_feats[BF_ANDROID] = KW_DEF("ANDROID");
	builtin_feats[BF_ARCH_128_BIT] = KW_DEF("ARCH_128_BIT");
	builtin_feats[BF_ARCH_16_BIT] = KW_DEF("ARCH_16_BIT");
	builtin_feats[BF_ARCH_32_BIT] = KW_DEF("ARCH_32_BIT");
	builtin_feats[BF_ARCH_64_BIT] = KW_DEF("ARCH_64_BIT");
	builtin_feats[BF_ARCH_8_BIT] = KW_DEF("ARCH_8_BIT");
	builtin_feats[BF_ARM] = KW_DEF("ARM");
	builtin_feats[BF_ARMB] = KW_DEF("ARMB");
	builtin_feats[BF_ASAN] = KW_DEF("ASAN");
	builtin_feats[BF_BACKTRACE] = KW_DEF("BACKTRACE");
	builtin_feats[BF_BENCHMARKING] = KW_DEF("BENCHMARKING");
	builtin_feats[BF_BIG_ENDIAN] = KW_DEF("BIG_ENDIAN");
	builtin_feats[BF_BSD] = KW_DEF("BSD");
	builtin_feats[BF_CUSTOM_LIBC] = KW_DEF("CUSTOM_LIBC");
	builtin_feats[BF_DARWIN] = KW_DEF("DARWIN");
	builtin_feats[BF_DEBUG_SYMBOLS] = KW_DEF("DEBUG_SYMBOLS");
	builtin_feats[BF_EMSCRIPTEN] = KW_DEF("EMSCRIPTEN");
	builtin_feats[BF_FREEBSD] = KW_DEF("FREEBSD");
	builtin_feats[BF_FREESTANDING] = KW_DEF("FREESTANDING");
	builtin_feats[BF_FREESTANDING_ELF] = KW_DEF("FREESTANDING_ELF");
	builtin_feats[BF_FREESTANDING_MACHO] = KW_DEF("FREESTANDING_MACHO");
	builtin_feats[BF_FREESTANDING_PE32] = KW_DEF("FREESTANDING_PE32");
	builtin_feats[BF_FREESTANDING_WASM] = KW_DEF("FREESTANDING_WASM");
	builtin_feats[BF_IOS] = KW_DEF("IOS");
	builtin_feats[BF_LIBC] = KW_DEF("LIBC");
	builtin_feats[BF_LINUX] = KW_DEF("LINUX");
	builtin_feats[BF_LITTLE_ENDIAN] = KW_DEF("LITTLE_ENDIAN");
	builtin_feats[BF_MACOS] = KW_DEF("MACOS");
	builtin_feats[BF_MSAN] = KW_DEF("MSAN");
	builtin_feats[BF_NATIVE_F16] = KW_DEF("NATIVE_F16");
	builtin_feats[BF_NATIVE_I128] = KW_DEF("NATIVE_I128");
	builtin_feats[BF_NETBSD] = KW_DEF("NETBSD");
	builtin_feats[BF_NO_LIBC] = KW_DEF("NO_LIBC");
	builtin_feats[BF_OPENBSD] = KW_DEF("OPENBSD");
	builtin_feats[BF_POSIX] = KW_DEF("POSIX");
	builtin_feats[BF_PRINT_PANIC] = KW_DEF("PRINT_PANIC");
	builtin_feats[BF_RISCV32] = KW_DEF("RISCV32");
	builtin_feats[BF_RISCV64] = KW_DEF("RISCV64");
	builtin_feats[BF_SAFE_MODE] = KW_DEF("SAFE_MODE");
	builtin_feats[BF_TESTING] = KW_DEF("TESTING");
	builtin_feats[BF_TSAN] = KW_DEF("TSAN");
	builtin_feats[BF_TVOS] = KW_DEF("TVOS");
	builtin_feats[BF_WASI] = KW_DEF("WASI");
	builtin_feats[BF_WASM] = KW_DEF("WASM");
	builtin_feats[BF_WASM32] = KW_DEF("WASM32");
	builtin_feats[BF_WASM64] = KW_DEF("WASM64");
	builtin_feats[BF_WATCHOS] = KW_DEF("WATCHOS");
	builtin_feats[BF_WIN32] = KW_DEF("WIN32");
	builtin_feats[BF_X86] = KW_DEF("X86");
	builtin_feats[BF_X86_64] = KW_DEF("X86_64");
	builtin_feats[BF_XTENSA] = KW_DEF("XTENSA");

	kw_FILE_NOT_FOUND = KW_DEF("FILE_NOT_FOUND");

	type = TOKEN_TYPE_IDENT;
	kw_typekind = KW_DEF("TypeKind");

	type = TOKEN_IDENT;
	kw_alignment = KW_DEF("alignment");
	kw_bitoffset = KW_DEF("bitoffset");
	kw_bitsize = KW_DEF("bitsize");
	kw_cname = KW_DEF("cname");
	kw_default_value = KW_DEF("default_value");
	kw_description = KW_DEF("description");
	kw_drop = KW_DEF("drop");
	kw_emit = KW_DEF("emit");
	kw_excuse = KW_DEF("excuse");
	kw_generic_args = KW_DEF("generic_args");
	kw_generic_qname = KW_DEF("generic_qname");
	kw_get = KW_DEF("get");
	kw_get_tag = KW_DEF("get_tag");
	kw_has_equals = KW_DEF("has_equals");
	kw_has_tag = KW_DEF("has_tag");
	kw_in = KW_DEF("in");
	kw_init = KW_DEF("init");
	kw_inout = KW_DEF("inout");
	kw_is_anonymous = KW_DEF("is_anonymous");
	kw_is_const = KW_DEF("is_const");
	kw_is_nested = KW_DEF("is_nested");
	kw_is_ordered = KW_DEF("is_ordered");
	kw_kind = KW_DEF("kind");
	kw_libc = KW_DEF("libc");
	kw_mainstub = KW_DEF("_$main");
	kw_main = KW_DEF("main");
	kw_members = KW_DEF("members");
	kw_memcmp = KW_DEF("memcmp");
	kw_name = KW_DEF("name");
	kw_offset = KW_DEF("offset");
	kw_ordinal = KW_DEF("ordinal");
	kw_out = KW_DEF("out");
	kw_own = KW_DEF("own");
	kw_param_struct = KW_DEF("param_struct");
	kw_ptr = KW_DEF("ptr");
	kw_qname = KW_DEF("qname");
	kw_self = KW_DEF("self");
	kw_set = KW_DEF("set");
	kw_simd = KW_DEF("simd");
	kw_size = KW_DEF("size");
	kw_std = KW_DEF("std");
	kw_tags = KW_DEF("tags");
	kw_compiler_rt = KW_DEF("compiler_rt");
	kw_std__core = KW_DEF("std::core");
	kw_std__core__types = KW_DEF("std::core::types");
	kw_std__core__runtime = KW_DEF("std::core::runtime");
	kw_std__io = KW_DEF("std::io");
	kw_type = KW_DEF("type");
	kw_winmain = KW_DEF("wWinMain");
	kw_wmain = KW_DEF("wmain");

	type_property_list[TYPE_PROPERTY_MAX] = builtin_list[BUILTIN_MAX] = KW_DEF("max");
	type_property_list[TYPE_PROPERTY_MIN] = builtin_list[BUILTIN_MIN] = KW_DEF("min");
	type_property_list[TYPE_PROPERTY_LEN] = kw_len = KW_DEF("len");
	type_property_list[TYPE_PROPERTY_ALIGNMENT] = kw_alignment;
	type_property_list[TYPE_PROPERTY_CNAME] = kw_cname;
	type_property_list[TYPE_PROPERTY_FROM_ORDINAL] = KW_DEF("from_ordinal");
	type_property_list[TYPE_PROPERTY_GENERIC_ARGS] = kw_generic_args;
	type_property_list[TYPE_PROPERTY_GENERIC_QNAME] = kw_generic_qname;
	type_property_list[TYPE_PROPERTY_INF] = KW_DEF("inf");
	type_property_list[TYPE_PROPERTY_INNER] = KW_DEF("inner");
	type_property_list[TYPE_PROPERTY_HAS_EQUALS] = kw_has_equals;
	type_property_list[TYPE_PROPERTY_IS_ANONYMOUS] = kw_is_anonymous;
	type_property_list[TYPE_PROPERTY_IS_NESTED] = kw_is_nested;
	type_property_list[TYPE_PROPERTY_IS_ORDERED] = kw_is_ordered;
	type_property_list[TYPE_PROPERTY_IS_SUBSTRUCT] = KW_DEF("is_substruct");
	type_property_list[TYPE_PROPERTY_IS_GENERIC] = KW_DEF("is_generic");
	type_property_list[TYPE_PROPERTY_LOOKUP_FIELD] = KW_DEF("lookup_field");
	type_property_list[TYPE_PROPERTY_KIND] = kw_kind;
	type_property_list[TYPE_PROPERTY_MEMBERS] = kw_members;
	type_property_list[TYPE_PROPERTY_METHODS] = KW_DEF("methods");
	type_property_list[TYPE_PROPERTY_NAME] = kw_name;
	type_property_list[TYPE_PROPERTY_NAMES] = KW_DEF("names");
	type_property_list[TYPE_PROPERTY_NAN] = KW_DEF("nan");
	type_property_list[TYPE_PROPERTY_PARAM_STRUCT] = kw_param_struct;
	type_property_list[TYPE_PROPERTY_PARAMS] = kw_params = KW_DEF("params");
	type_property_list[TYPE_PROPERTY_PARENT] = KW_DEF("parent");
	type_property_list[TYPE_PROPERTY_QNAME] = kw_qname;
	type_property_list[TYPE_PROPERTY_RETURNS] = kw_returns = KW_DEF("returns");
	type_property_list[TYPE_PROPERTY_SIZE] = kw_size;
	type_property_list[TYPE_PROPERTY_TAGS] = kw_tags;
	type_property_list[TYPE_PROPERTY_GET_TAG] = kw_get_tag;
	type_property_list[TYPE_PROPERTY_HAS_TAG] = kw_has_tag;
	type_property_list[TYPE_PROPERTY_VALUES] = KW_DEF("values");

	builtin_list[BUILTIN_ABS] = KW_DEF("abs");
	builtin_list[BUILTIN_ACOS] = KW_DEF("acos");
	builtin_list[BUILTIN_ASIN] = KW_DEF("asin");
	builtin_list[BUILTIN_ATAN] = KW_DEF("atan");
	builtin_list[BUILTIN_ANY_MAKE] = KW_DEF("any_make");
	builtin_list[BUILTIN_ATOMIC_LOAD] = KW_DEF("atomic_load");
	builtin_list[BUILTIN_ATOMIC_STORE] = KW_DEF("atomic_store");
	builtin_list[BUILTIN_ATOMIC_FETCH_ADD] = KW_DEF("atomic_fetch_add");
	builtin_list[BUILTIN_ATOMIC_FETCH_EXCHANGE] = KW_DEF("atomic_fetch_exchange");
	builtin_list[BUILTIN_ATOMIC_FETCH_SUB] = KW_DEF("atomic_fetch_sub");
	builtin_list[BUILTIN_ATOMIC_FETCH_MAX] = KW_DEF("atomic_fetch_max");
	builtin_list[BUILTIN_ATOMIC_FETCH_MIN] = KW_DEF("atomic_fetch_min");
	builtin_list[BUILTIN_ATOMIC_FETCH_AND] = KW_DEF("atomic_fetch_and");
	builtin_list[BUILTIN_ATOMIC_FETCH_NAND] = KW_DEF("atomic_fetch_nand");
	builtin_list[BUILTIN_ATOMIC_FETCH_OR] = KW_DEF("atomic_fetch_or");
	builtin_list[BUILTIN_ATOMIC_FETCH_XOR] = KW_DEF("atomic_fetch_xor");
	builtin_list[BUILTIN_ATOMIC_FETCH_INC_WRAP] = KW_DEF("atomic_fetch_inc_wrap");
	builtin_list[BUILTIN_ATOMIC_FETCH_DEC_WRAP] = KW_DEF("atomic_fetch_dec_wrap");
	builtin_list[BUILTIN_BITREVERSE] = KW_DEF("bitreverse");
	builtin_list[BUILTIN_BREAKPOINT] = KW_DEF("breakpoint");
	builtin_list[BUILTIN_BSWAP] = KW_DEF("bswap");
	builtin_list[BUILTIN_CEIL] = KW_DEF("ceil");
	builtin_list[BUILTIN_COMPARE_EXCHANGE] = KW_DEF(("compare_exchange"));
	builtin_list[BUILTIN_COPYSIGN] = KW_DEF("copysign");
	builtin_list[BUILTIN_COS] = KW_DEF("cos");
	builtin_list[BUILTIN_COSH] = KW_DEF("cosh");
	builtin_list[BUILTIN_CTLZ] = KW_DEF("clz");
	builtin_list[BUILTIN_CTTZ] = KW_DEF("ctz");
	builtin_list[BUILTIN_EXACT_ADD] = KW_DEF("add");
	builtin_list[BUILTIN_EXACT_DIV] = KW_DEF("div");
	builtin_list[BUILTIN_EXACT_MOD] = KW_DEF("mod");
	builtin_list[BUILTIN_EXACT_MUL] = KW_DEF("mul");
	builtin_list[BUILTIN_EXACT_NEG] = KW_DEF("neg");
	builtin_list[BUILTIN_EXACT_SUB] = KW_DEF("sub");
	builtin_list[BUILTIN_EXP] = KW_DEF("exp");
	builtin_list[BUILTIN_EXP2] = KW_DEF("exp2");
	builtin_list[BUILTIN_EXP10] = KW_DEF("exp10");
	builtin_list[BUILTIN_EXPECT] = KW_DEF("expect");
	builtin_list[BUILTIN_EXPECT_WITH_PROBABILITY] = KW_DEF("expect_with_probability");
	builtin_list[BUILTIN_FENCE] = KW_DEF("fence");
	builtin_list[BUILTIN_FLOOR] = KW_DEF("floor");
	builtin_list[BUILTIN_FMA] = KW_DEF("fma");
	builtin_list[BUILTIN_FMULADD] = KW_DEF("fmuladd");
	builtin_list[BUILTIN_FRAMEADDRESS] = KW_DEF("frameaddress");
	builtin_list[BUILTIN_FSHL] = KW_DEF("fshl");
	builtin_list[BUILTIN_FSHR] = KW_DEF("fshr");
	builtin_list[BUILTIN_GATHER] = KW_DEF("gather");
	builtin_list[BUILTIN_GET_ROUNDING_MODE] = KW_DEF("get_rounding_mode");
	builtin_list[BUILTIN_INT_TO_MASK] = KW_DEF("int_to_mask");
	builtin_list[BUILTIN_LOG] = KW_DEF("log");
	builtin_list[BUILTIN_LOG2] = KW_DEF("log2");
	builtin_list[BUILTIN_LOG10] = KW_DEF("log10");
	builtin_list[BUILTIN_MASK_TO_INT] = KW_DEF("mask_to_int");
	builtin_list[BUILTIN_MASKED_LOAD] = KW_DEF("masked_load");
	builtin_list[BUILTIN_MASKED_STORE] = KW_DEF("masked_store");
	builtin_list[BUILTIN_MATRIX_MUL] = KW_DEF("matrix_mul");
	builtin_list[BUILTIN_MATRIX_TRANSPOSE] = KW_DEF("matrix_transpose");
	builtin_list[BUILTIN_MEMCOPY] = KW_DEF("memcpy");
	builtin_list[BUILTIN_MEMCOPY_INLINE] = KW_DEF("memcpy_inline");
	builtin_list[BUILTIN_MEMMOVE] = KW_DEF("memmove");
	builtin_list[BUILTIN_MEMSET] = KW_DEF("memset");
	builtin_list[BUILTIN_MEMSET_INLINE] = KW_DEF("memset_inline");
	builtin_list[BUILTIN_NEARBYINT] = KW_DEF("nearbyint");
	builtin_list[BUILTIN_OVERFLOW_ADD] = KW_DEF("overflow_add");
	builtin_list[BUILTIN_OVERFLOW_SUB] = KW_DEF("overflow_sub");
	builtin_list[BUILTIN_OVERFLOW_MUL] = KW_DEF("overflow_mul");
	builtin_list[BUILTIN_POPCOUNT] = KW_DEF("popcount");
	builtin_list[BUILTIN_POW] = KW_DEF("pow");
	builtin_list[BUILTIN_POW_INT] = KW_DEF("pow_int");
	builtin_list[BUILTIN_PREFETCH] = KW_DEF("prefetch");
	builtin_list[BUILTIN_REDUCE_ADD] = KW_DEF("reduce_add");
	builtin_list[BUILTIN_REDUCE_AND] = KW_DEF("reduce_and");
	builtin_list[BUILTIN_REDUCE_FADD] = KW_DEF("reduce_fadd");
	builtin_list[BUILTIN_REDUCE_FMUL] = KW_DEF("reduce_fmul");
	builtin_list[BUILTIN_REDUCE_MAX] = KW_DEF("reduce_max");
	builtin_list[BUILTIN_REDUCE_MIN] = KW_DEF("reduce_min");
	builtin_list[BUILTIN_REDUCE_MUL] = KW_DEF("reduce_mul");
	builtin_list[BUILTIN_REDUCE_OR] = KW_DEF("reduce_or");
	builtin_list[BUILTIN_REDUCE_XOR] = KW_DEF("reduce_xor");
	builtin_list[BUILTIN_REVERSE] = KW_DEF("reverse");
	builtin_list[BUILTIN_RETURNADDRESS] = KW_DEF("returnaddress");
	builtin_list[BUILTIN_RINT] = KW_DEF("rint");
	builtin_list[BUILTIN_RND] = KW_DEF("rnd");
	builtin_list[BUILTIN_ROUND] = KW_DEF("round");
	builtin_list[BUILTIN_ROUNDEVEN] = KW_DEF("roundeven");
	builtin_list[BUILTIN_SAT_ADD] = KW_DEF("sat_add");
	builtin_list[BUILTIN_SAT_MUL] = KW_DEF("sat_mul");
	builtin_list[BUILTIN_SAT_SHL] = KW_DEF("sat_shl");
	builtin_list[BUILTIN_SAT_SUB] = KW_DEF("sat_sub");
	builtin_list[BUILTIN_SCATTER] = KW_DEF("scatter");
	builtin_list[BUILTIN_SELECT] = KW_DEF("select");
	builtin_list[BUILTIN_SET_ROUNDING_MODE] = KW_DEF("set_rounding_mode");
	builtin_list[BUILTIN_SIN] = KW_DEF("sin");
	builtin_list[BUILTIN_SINH] = KW_DEF("sinh");
	builtin_list[BUILTIN_STR_HASH] = KW_DEF("str_hash");
	builtin_list[BUILTIN_STR_UPPER] = KW_DEF("str_upper");
	builtin_list[BUILTIN_STR_LOWER] = KW_DEF("str_lower");
	builtin_list[BUILTIN_STR_FIND] = KW_DEF("str_find");
	builtin_list[BUILTIN_STR_PASCALCASE] = KW_DEF("str_pascalcase");
	builtin_list[BUILTIN_STR_SNAKECASE] = KW_DEF("str_snakecase");
	builtin_list[BUILTIN_STR_REPLACE] = KW_DEF("str_replace");
	builtin_list[BUILTIN_SWIZZLE] = KW_DEF("swizzle");
	builtin_list[BUILTIN_SWIZZLE2] = KW_DEF("swizzle2");
	builtin_list[BUILTIN_SPRINTF] = KW_DEF("sprintf");
	builtin_list[BUILTIN_SQRT] = KW_DEF("sqrt");
	builtin_list[BUILTIN_SYSCALL] = KW_DEF("syscall");
	builtin_list[BUILTIN_SYSCLOCK] = KW_DEF("sysclock");
	builtin_list[BUILTIN_TAN] = KW_DEF("tan");
	builtin_list[BUILTIN_TANH] = KW_DEF("tanh");
	builtin_list[BUILTIN_TRAP] = KW_DEF("trap");
	builtin_list[BUILTIN_TRUNC] = KW_DEF("trunc");
	builtin_list[BUILTIN_VECCOMPLT] = KW_DEF("veccomplt");
	builtin_list[BUILTIN_VECCOMPLE] = KW_DEF("veccomple");
	builtin_list[BUILTIN_VECCOMPGT] = KW_DEF("veccompgt");
	builtin_list[BUILTIN_VECCOMPGE] = KW_DEF("veccompge");
	builtin_list[BUILTIN_VECCOMPEQ] = KW_DEF("veccompeq");
	builtin_list[BUILTIN_VECCOMPNE] = KW_DEF("veccompne");
	builtin_list[BUILTIN_UNREACHABLE] = KW_DEF("unreachable");
	builtin_list[BUILTIN_UNALIGNED_LOAD] = KW_DEF("unaligned_load");
	builtin_list[BUILTIN_UNALIGNED_STORE] = KW_DEF("unaligned_store");
	builtin_list[BUILTIN_VOLATILE_LOAD] = KW_DEF("volatile_load");
	builtin_list[BUILTIN_VOLATILE_STORE] = KW_DEF("volatile_store");
	builtin_list[BUILTIN_WASM_MEMORY_GROW] = KW_DEF("wasm_memory_grow");
	builtin_list[BUILTIN_WASM_MEMORY_SIZE] = KW_DEF("wasm_memory_size");
	builtin_list[BUILTIN_WIDESTRING_16] = KW_DEF("wstr16");
	builtin_list[BUILTIN_WIDESTRING_32] = KW_DEF("wstr32");

	for (int i = 0; i < NUMBER_OF_BUILTINS; i++)
	{
		ASSERT(builtin_list[i] && "Missing builtin");
	}

	for (int i = 0; i < NUMBER_OF_TYPE_PROPERTIES; i++)
	{
		ASSERT(type_property_list[i] && "Missing type property");
	}

	for (int i = 0; i < NUMBER_OF_BUILTIN_DEFINES; i++)
	{
		ASSERT(builtin_defines[i] && "Missing builtin define");
	}

	type = TOKEN_AT_IDENT;

	kw_at_deprecated = KW_DEF("@deprecated");
	kw_at_ensure = KW_DEF("@ensure");
	kw_at_enum_lookup = KW_DEF("@enum_lookup");
	kw_at_jump = KW_DEF("@jump");
	kw_at_align = KW_DEF("@align");
	kw_at_clobber = KW_DEF("@clobber");
	kw_at_simd = KW_DEF("@simd");
	kw_at_param = KW_DEF("@param");
	kw_at_pure = KW_DEF("@pure");
	kw_at_require = KW_DEF("@require");
	kw_at_return = KW_DEF("@return");
	attribute_list[ATTRIBUTE_ALIGN] = kw_at_align;
	attribute_list[ATTRIBUTE_ALLOW_DEPRECATED] = KW_DEF("@allow_deprecated");
	attribute_list[ATTRIBUTE_ASMNAME] = KW_DEF("@asmname");
	attribute_list[ATTRIBUTE_BENCHMARK] = KW_DEF("@benchmark");
	attribute_list[ATTRIBUTE_BIGENDIAN] = KW_DEF("@bigendian");
	attribute_list[ATTRIBUTE_BUILTIN] = KW_DEF("@builtin");
	attribute_list[ATTRIBUTE_CALLCONV] = KW_DEF("@callconv");
	attribute_list[ATTRIBUTE_STACKPROBE] = KW_DEF("@stackprobe");
	attribute_list[ATTRIBUTE_NOSTACKPROBE] = KW_DEF("@nostackprobe");
	attribute_list[ATTRIBUTE_STACKPROTECTOR] = KW_DEF("@stackprotector");
	attribute_list[ATTRIBUTE_NOSTACKPROTECTOR] = KW_DEF("@nostackprotector");
	attribute_list[ATTRIBUTE_CNAME] = KW_DEF("@cname");
	attribute_list[ATTRIBUTE_COMPACT] = KW_DEF("@compact");
	attribute_list[ATTRIBUTE_CONST] = KW_DEF("@const");
	attribute_list[ATTRIBUTE_CONSTINIT] = KW_DEF("@constinit");
	attribute_list[ATTRIBUTE_CPUFEAT] = KW_DEF("@cpufeat");
	attribute_list[ATTRIBUTE_CPUTARGET] = KW_DEF("@cputarget");
	attribute_list[ATTRIBUTE_DEPRECATED] = KW_DEF("@deprecated");
	attribute_list[ATTRIBUTE_DYNAMIC] = KW_DEF("@dynamic");
	attribute_list[ATTRIBUTE_EXPORT] = KW_DEF("@export");
	attribute_list[ATTRIBUTE_FEAT] = KW_DEF("@feat");
	attribute_list[ATTRIBUTE_FINALIZER] = KW_DEF("@finalizer");
	attribute_list[ATTRIBUTE_FORMAT] = KW_DEF("@format");
	attribute_list[ATTRIBUTE_IF] = KW_DEF("@if");
	attribute_list[ATTRIBUTE_INIT] = KW_DEF("@init");
	attribute_list[ATTRIBUTE_INLINE] = KW_DEF("@inline");
	attribute_list[ATTRIBUTE_INTERRUPT] = KW_DEF("@interrupt");
	attribute_list[ATTRIBUTE_JUMP] = kw_at_jump;
	attribute_list[ATTRIBUTE_LINK] = KW_DEF("@link");
	attribute_list[ATTRIBUTE_LITTLEENDIAN] = KW_DEF("@littleendian");
	attribute_list[ATTRIBUTE_LOCAL] = KW_DEF("@local");
	attribute_list[ATTRIBUTE_MAYDISCARD] = KW_DEF("@maydiscard");
	attribute_list[ATTRIBUTE_MUSTINIT] = KW_DEF("@mustinit");
	attribute_list[ATTRIBUTE_NAKED] = KW_DEF("@naked");
	attribute_list[ATTRIBUTE_NOALIAS] = KW_DEF("@noalias");
	attribute_list[ATTRIBUTE_NOANALYSIS] = KW_DEF("@noanalysis");
	attribute_list[ATTRIBUTE_NODISCARD] = KW_DEF("@nodiscard");
	attribute_list[ATTRIBUTE_NOINIT] = KW_DEF("@noinit");
	attribute_list[ATTRIBUTE_NOINLINE] = KW_DEF("@noinline");
	attribute_list[ATTRIBUTE_NOPADDING] = KW_DEF("@nopadding");
	attribute_list[ATTRIBUTE_NORECURSE] = KW_DEF("@norecurse");
	attribute_list[ATTRIBUTE_NORETURN] = KW_DEF("@noreturn");
	attribute_list[ATTRIBUTE_NOREDZONE] = KW_DEF("@noredzone");
	attribute_list[ATTRIBUTE_NOSANITIZE] = KW_DEF("@nosanitize");
	attribute_list[ATTRIBUTE_NOSTRIP] = KW_DEF("@nostrip");
	attribute_list[ATTRIBUTE_OBFUSCATE] = KW_DEF("@obfuscate");
	attribute_list[ATTRIBUTE_OPERATOR] = KW_DEF("@operator");
	attribute_list[ATTRIBUTE_OPERATOR_R] = KW_DEF("@operator_r");
	attribute_list[ATTRIBUTE_OPERATOR_S] = KW_DEF("@operator_s");
	attribute_list[ATTRIBUTE_OPTIONAL] = KW_DEF("@optional");
	attribute_list[ATTRIBUTE_OVERLAP] = KW_DEF("@overlap");
	attribute_list[ATTRIBUTE_PACKED] = KW_DEF("@packed");
	attribute_list[ATTRIBUTE_PRIVATE] = KW_DEF("@private");
	attribute_list[ATTRIBUTE_PURE] = kw_at_pure;
	attribute_list[ATTRIBUTE_PUBLIC] = KW_DEF("@public");
	attribute_list[ATTRIBUTE_REFLECT] = KW_DEF("@reflect");
	attribute_list[ATTRIBUTE_SAFEINFER] = KW_DEF("@safeinfer");
	attribute_list[ATTRIBUTE_SAFEMACRO] = KW_DEF("@safemacro");
	attribute_list[ATTRIBUTE_SECTION] = KW_DEF("@section");
	attribute_list[ATTRIBUTE_SIMD] = kw_at_simd;
	attribute_list[ATTRIBUTE_TEST] = KW_DEF("@test");
	attribute_list[ATTRIBUTE_TAG] = KW_DEF("@tag");
	attribute_list[ATTRIBUTE_UNUSED] = KW_DEF("@unused");
	attribute_list[ATTRIBUTE_USED] = KW_DEF("@used");
	attribute_list[ATTRIBUTE_WASM] = KW_DEF("@wasm");
	attribute_list[ATTRIBUTE_WEAK] = KW_DEF("@weak");
	attribute_list[ATTRIBUTE_WEAKLINK] = KW_DEF("@weaklink");
	attribute_list[ATTRIBUTE_WINMAIN] = KW_DEF("@winmain");

	for (int i = 0; i < NUMBER_OF_ATTRIBUTES; i++)
	{
		ASSERT(attribute_list[i] && "Missing attributes");
	}

}


const char *symtab_find(const char *symbol, uint32_t len, uint32_t fnv1hash, TokenType *type)
{
	size_t pos = fnv1hash & symtab.bucket_mask;
	SymtabEntry *bucket = symtab.bucket[pos];
	while (bucket)
	{
		if (bucket->index == fnv1hash && len == bucket->key_len && memcmp(symbol, bucket->symbol, len) == 0)
		{
			*type = bucket->type;
			return bucket->symbol;
		}
		bucket = bucket->next;
	}
	return NULL;
}

const char *symtab_preset(const char *data, TokenType type)
{
	uint32_t len = (uint32_t)strlen(data);
	TokenType result = type;
	const char *res = symtab_add(data, len, fnv1a(data, len), &result);
	ASSERT(result == type);
	return res;
}

const char *symtab_add(const char *data, uint32_t len, uint32_t fnv1hash, TokenType *type)
{
	size_t pos = fnv1hash & symtab.bucket_mask;
	SymtabEntry *first_bucket = symtab.bucket[pos];
	if (!first_bucket)
	{
		SymtabEntry *node = malloc_arena(sizeof(SymtabEntry));
		symtab.bucket[pos] = node;
		node->key_len = len;
		node->next = NULL;
		node->index = fnv1hash;
		node->type = *type;
		return node->symbol = str_copy(data, len);
	}
	SymtabEntry *bucket = first_bucket;
	do
	{
		if (bucket->index == fnv1hash && len == bucket->key_len && memcmp(data, bucket->symbol, len) == 0)
		{
			*type = bucket->type;
			return bucket->symbol;
		}
		bucket = bucket->next;
	} while (bucket);
	SymtabEntry *node = malloc_arena(sizeof(SymtabEntry));
	node->next = first_bucket;
	symtab.bucket[pos] = node;
	node->key_len = len;
	node->index = fnv1hash;
	node->type = *type;
	return node->symbol = str_copy(data, len);
}


void stable_init(STable *table, uint32_t initial_size)
{
	ASSERT(initial_size && "Size must be larger than 0");
	assert (is_power_of_two(initial_size) && "Must be a power of two");

	SEntry *entries = CALLOC(initial_size * sizeof(SEntry));
	table->count = 0;
	table->capacity = initial_size;
	table->max_load = initial_size * TABLE_MAX_LOAD;
	table->entries = entries;
}

void stable_clear(STable *table)
{
	memset(table->entries, 0, table->capacity * sizeof(SEntry));
	table->count = 0;
}

static inline SEntry *sentry_find(SEntry *entries, uint32_t capacity, const char *key)
{
	uintptr_t hash_key = (uintptr_t)key;
	uint32_t mask = capacity - 1;
	hash_key ^= hash_key >> 16;
	uint32_t index = (uint32_t)hash_key & mask;
	while (1)
	{
		SEntry *entry = &entries[index];
		if (entry->key == key || !entry->key) return entry;
		index = (index + 1) & mask;
	}
}

static inline void stable_resize(STable *table)
{
	ASSERT(table->capacity < MAX_HASH_SIZE && "Table size too large, exceeded max hash size");

	uint32_t new_capacity = table->capacity ? (table->capacity << 2u) : 16u;
	SEntry *new_data = CALLOC(new_capacity * sizeof(SEntry));
	table->count = 0;
	uint32_t len = table->capacity;
	for (uint32_t i = 0; i < len; i++)
	{
		SEntry *entry = &table->entries[i];
		const char *key = entry->key;
		if (!key) continue;
		table->count++;
		SEntry *dest = sentry_find(new_data, new_capacity, key);
		dest->key = key;
		dest->value = entry->value;
	}
	table->entries = new_data;
	table->max_load = new_capacity * TABLE_MAX_LOAD;
	table->capacity = new_capacity;
}

void *stable_set(STable *table, const char *key, void *value)
{
	ASSERT(value && "Cannot insert NULL");
	SEntry *entry = sentry_find(table->entries, table->capacity, key);
	void *old = entry->value;
	if (old == value) return old;
	entry->key = key;
	entry->value = value;
	if (!old)
	{
		table->count++;
		if (table->count >= table->max_load) goto RESIZE;
	}
	return old;
RESIZE:
	stable_resize(table);
	return old;
}


void *stable_get(STable *table, const char *key)
{
	if (!table->entries) return NULL;
	SEntry *entry = sentry_find(table->entries, table->capacity, key);
	return entry->key == NULL ? NULL : entry->value;
}



void htable_init(HTable *table, uint32_t initial_size)
{
	ASSERT(initial_size && "Size must be larger than 0");
	size_t size = next_highest_power_of_2(initial_size);

	size_t mem_size = size * sizeof(HTEntry *);
	table->entries = calloc_arena(mem_size);

	table->mask = size - 1;
}

void *htable_set(HTable *table, void *key, void *value)
{
	ASSERT(value && "Cannot insert NULL");
	uint32_t idx = (((uintptr_t)key) ^ ((uintptr_t)key) >> 8) & table->mask;
	HTEntry **entry_ref = &table->entries[idx];
	HTEntry *entry = *entry_ref;
	if (!entry)
	{
		entry = CALLOCS(HTEntry);
		entry->key = key;
		entry->value = value;
		*entry_ref = entry;
		return NULL;
	}
	HTEntry *first_entry = entry;
	do
	{
		if (entry->key == key)
		{
			void* val = entry->value;
			entry->value = value;
			return val;
		}
		entry = entry->next;
	} while (entry);

	entry = CALLOCS(HTEntry);
	entry->key = key;
	entry->value = value;
	entry->next = first_entry;
	*entry_ref = entry;
	return NULL;
}


void *htable_get(HTable *table, void *key)
{
	uint32_t idx = (((uintptr_t)key) ^ ((uintptr_t)key) >> 8) & table->mask;
	HTEntry *entry = table->entries[idx];
	if (!entry) return NULL;
	do
	{
		if (entry->key == key) return entry->value;
		entry = entry->next;
	} while (entry);
	return NULL;
}

void pathtable_init(PathTable *table, uint32_t initial_size)
{
	ASSERT(initial_size && "Size must be larger than 0");
	size_t size = next_highest_power_of_2(initial_size);

	size_t mem_size = size * sizeof(PathTableEntry *);
	table->entries = calloc_arena(mem_size);

	table->mask = size - 1;
}

void pathtable_set(PathTable *table, Decl *value)
{
	ASSERT(value && "Cannot insert NULL");
	ASSERT_SPAN(value, value->name);
	const char *short_path = value->unit->module->short_path;
	const char *name = value->name;
	uint32_t idx = ((((uintptr_t)short_path) ^ ((uintptr_t)short_path) >> 8) ^(((uintptr_t)name) ^ ((uintptr_t)name) >> 8)) & table->mask;
	PathTableEntry **entry_ref = &table->entries[idx];
	PathTableEntry *entry = *entry_ref;
	if (!entry)
	{
		entry = CALLOCS(PathTableEntry);
		entry->short_path = short_path;
		entry->name = name;
		entry->value = value;
		*entry_ref = entry;
		return;
	}
	PathTableEntry *first_entry = entry;
	do
	{
		if (entry->short_path == short_path && entry->name == name)
		{
			entry->value = poisoned_decl;
			return;
		}
		entry = entry->next;
	} while (entry);

	entry = CALLOCS(PathTableEntry);
	entry->short_path = short_path;
	entry->name = name;
	entry->value = value;
	entry->next = first_entry;
	*entry_ref = entry;
}

void pathtable_replace(PathTable *table, Decl *original, Decl *value)
{
	ASSERT(value && "Cannot insert NULL");
	ASSERT_SPAN(value, value->name);
	const char *short_path = value->unit->module->short_path;
	const char *name = value->name;
	uint32_t idx = ((((uintptr_t)short_path) ^ ((uintptr_t)short_path) >> 8) ^(((uintptr_t)name) ^ ((uintptr_t)name) >> 8)) & table->mask;
	PathTableEntry **entry_ref = &table->entries[idx];
	PathTableEntry *entry = *entry_ref;
	do
	{
		if (entry->value == original)
		{
			entry->value = value;
			return;
		}
		entry = entry->next;
	} while (entry);
}


Decl *pathtable_get(PathTable *table, const char *short_path, const char *name)
{
	uint32_t idx = ((((uintptr_t)short_path) ^ ((uintptr_t)short_path) >> 8) ^(((uintptr_t)name) ^ ((uintptr_t)name) >> 8)) & table->mask;
	PathTableEntry *entry = table->entries[idx];
	if (!entry) return NULL;
	do
	{
		if (entry->short_path == short_path && entry->name == name) return entry->value;
		entry = entry->next;
	} while (entry);
	return NULL;
}

