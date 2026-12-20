#pragma once
// Copyright (c) 2019-2023 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by the GNU LGPLv3.0 license
// a copy of which can be found in the LICENSE file.

#include "../utils/lib.h"
#include "../version.h"
#include "../compiler/enums.h"
#include <stdint.h>

#define MAX_SYMTAB_SIZE (1024 * 1024)
#define MAX_BUILD_LIB_DIRS 1024
#define MAX_COMMAND_LINE_FILES 4096
#define MAX_COMMAND_LINE_RUN_ARGS 2048
#define MAX_THREADS 0xFFFF
#define DEFAULT_SYMTAB_SIZE (256 * 1024)
#define DEFAULT_SWITCHRANGE_MAX_SIZE (256)
#define DEFAULT_SWITCH_JUMP_MAX_SIZE (0x3FFF)
#define DEFAULT_PATH "."
#define DEFAULT_FETCH_URL "https://raw.githubusercontent.com/c3lang/vendor/refs/heads/registry"
#define DEFAULT_STACK_PROBE_SIZE (0x1000)

typedef enum
{
	COMMAND_MISSING = 0,
	COMMAND_COMPILE,
	COMMAND_COMPILE_ONLY,
	COMMAND_COMPILE_BENCHMARK,
	COMMAND_COMPILE_TEST,
	COMMAND_INIT,
	COMMAND_INIT_LIB,
	COMMAND_BUILD,
	COMMAND_COMPILE_RUN,
	COMMAND_STATIC_LIB,
	COMMAND_DYNAMIC_LIB,
	COMMAND_SOURCE_LIB,
	COMMAND_RUN,
	COMMAND_VENDOR_FETCH,
	COMMAND_FETCH,
	COMMAND_FETCH_LIST,
	COMMAND_FETCH_INFO,
	COMMAND_BENCHMARK,
	COMMAND_TEST,
	COMMAND_UNIT_TEST,
	COMMAND_PRINT_SYNTAX,
	COMMAND_PROJECT,
	COMMAND_FETCH_SDK,
	COMMAND_DOCGEN,
} CompilerCommand;

typedef enum
{
	SUBCOMMAND_MISSING = 0,
	SUBCOMMAND_VIEW,
	SUBCOMMAND_ADD,
	SUBCOMMAND_FETCH
} ProjectSubcommand;

typedef enum
{
	DIAG_NONE = 0,     // Don't use!
	DIAG_WARNING_TYPE, // Don't use!
	DIAG_UNUSED,
	DIAG_UNUSED_PARAMETER,
	DIAG_UNUSED_FUNCTION,
	DIAG_UNUSED_VARIABLE,
	DIAG_UNUSED_IMPORT,
	DIAG_UNUSED_MODULE,
	DIAG_UNUSED_LABEL,
	DIAG_UNUSED_PUBLIC,
	DIAG_UNUSED_TYPE,
	DIAG_CONVERSION,
	DIAG_COVERED_SWITCH_DEFAULT,
	DIAG_ERROR_TYPE, // Don't use this!
	DIAG_DUPLICATE_ATTRIBUTE,
	DIAG_NOT_IN_ENUM,
	DIAG_MISSING_CASE,
	DIAG_INT_TO_POINTER_CAST,
	DIAG_END_SENTINEL
} DiagnosticsType;



#define ANY_WINDOWS_ARCH_OS WINDOWS_AARCH64: case WINDOWS_X64: case MINGW_X64

typedef enum
{
	TARGET_TYPE_EXECUTABLE,
	TARGET_TYPE_STATIC_LIB,
	TARGET_TYPE_DYNAMIC_LIB,
	TARGET_TYPE_OBJECT_FILES,
	TARGET_TYPE_BENCHMARK,
	TARGET_TYPE_TEST,
	TARGET_TYPE_PREPARE,
	TARGET_TYPE_SOURCE_LIB,
} TargetType;

typedef struct
{
	WarningLevel sa_bugs;
	WarningLevel builtin;
	WarningLevel dead_code;
	WarningLevel deprecation;
	WarningLevel method_visibility;
	WarningLevel methods_not_resolved;
	WarningLevel recursive_contracts;
	WarningLevel unknown_feature;
	WarningLevel unused_local;
	WarningLevel unused_parameter;
} Warnings;

typedef enum
{
	PROJECT_VIEW_TYPE_AUTHOR,
	PROJECT_VIEW_TYPE_VERSION,
	PROJECT_VIEW_TYPE_LANGUAGE_REVISION,
	PROJECT_VIEW_TYPE_WARNINGS_USED,
	PROJECT_VIEW_TYPE_C3L_LIB_SEARCH_PATHS,
	PROJECT_VIEW_TYPE_C3L_LIB_DEPENDENCIES,
	PROJECT_VIEW_TYPE_SOURCE_PATHS,
	PROJECT_VIEW_TYPE_OUTPUT_LOCATION,
	PROJECT_VIEW_TYPE_DEFAULT_OPTIMIZATION,
	PROJECT_VIEW_TYPE_TARGETS,
	PROJECT_VIEW_TYPE_MAX = PROJECT_VIEW_TYPE_TARGETS
} ProjectViewType;

static const char *project_view_flags[PROJECT_VIEW_TYPE_MAX + 1] = {
	[PROJECT_VIEW_TYPE_AUTHOR] = "authors",
	[PROJECT_VIEW_TYPE_VERSION] = "version",
	[PROJECT_VIEW_TYPE_LANGUAGE_REVISION] = "language-revision",
	[PROJECT_VIEW_TYPE_WARNINGS_USED] = "warnings-used",
	[PROJECT_VIEW_TYPE_C3L_LIB_SEARCH_PATHS] = "c3l-lib-search-paths",
	[PROJECT_VIEW_TYPE_C3L_LIB_DEPENDENCIES] = "c3l-lib-dependencies",
	[PROJECT_VIEW_TYPE_SOURCE_PATHS] = "source-paths",
	[PROJECT_VIEW_TYPE_OUTPUT_LOCATION] = "output-location",
	[PROJECT_VIEW_TYPE_DEFAULT_OPTIMIZATION] = "default-optimization",
	[PROJECT_VIEW_TYPE_TARGETS] = "targets",
};

static const char *target_types[8] = {
	[TARGET_TYPE_EXECUTABLE] = "executable",
	[TARGET_TYPE_STATIC_LIB] = "static-lib",
	[TARGET_TYPE_DYNAMIC_LIB] = "dynamic-lib",
	[TARGET_TYPE_BENCHMARK] = "benchmark",
	[TARGET_TYPE_TEST] = "test",
	[TARGET_TYPE_OBJECT_FILES] = "object-files",
	[TARGET_TYPE_PREPARE] = "prepare",
	[TARGET_TYPE_SOURCE_LIB] = "source-lib",
};
static const char *target_desc[8] = {
	[TARGET_TYPE_EXECUTABLE] = "Executable",
	[TARGET_TYPE_STATIC_LIB] = "Static library",
	[TARGET_TYPE_DYNAMIC_LIB] = "Dynamic library",
	[TARGET_TYPE_BENCHMARK] = "benchmark suite",
	[TARGET_TYPE_TEST] = "test suite",
	[TARGET_TYPE_OBJECT_FILES] = "object files",
	[TARGET_TYPE_PREPARE] = "prepare",
	[TARGET_TYPE_SOURCE_LIB] = "Source library",
};


#define LIBRARY_PATH_FORMAT "[<url>:]<namespace>/<name>[@<version>][:<checksum>]"

typedef struct
{
	bool use_remote_fetch;
	const char *url;
	const char *id;
	const char *name;
	const char *version;
	const char *checksum;
	const char *error;
} LibraryPathInfo;

typedef struct LibraryInfo
{
	struct JSONObject_ *versions;
	const char *latest;
	const char *library;
	const char *updated;
	const char *description;
	struct JSONObject_ **tags;
} LibraryInfo;

typedef struct
{
	const char *author;
	const char *email;
} AuthorEntry;

typedef struct BuildOptions_
{
	const char *lib_dir[MAX_BUILD_LIB_DIRS];
	int lib_dir_count;
	const char *libs[MAX_BUILD_LIB_DIRS];
	int lib_count;
	const char* linker_args[MAX_BUILD_LIB_DIRS];
	int linker_arg_count;
	const char* linker_lib_dir[MAX_BUILD_LIB_DIRS];
	int linker_lib_dir_count;
	const char* linker_libs[MAX_BUILD_LIB_DIRS];
	int linker_lib_count;
	const char *std_lib_dir;
	const char *run_dir;
	struct
	{
		const char *sdk;
		const char *def;
		const char *vs_dirs;
		WinSubsystem subsystem;
		WinCrtLinking crt_linking;
	} win;
	struct
	{
		const char *sysroot;
		const char *min_version;
		const char *sdk_version;
	} macos;
	struct
	{
		const char *sysroot;
		const char *min_version;
		const char *sdk_version;
		bool simulator;
	} ios;
	struct
	{
		const char *crt;
		const char *crtbegin;
	} linuxpaths;
	struct
	{
		const char *ndk_path;
		int api_version;
	} android;
	const char *bsd_sysroot;
	int build_threads;
	const char *echo_prefix;
	const char *search_name;
	const char *search_tag;
	const char *fetch_url;
	const char **vendor_libraries_to_fetch;
	const char **libraries_to_fetch;
	const char **files;
	const char *test_filter;
	const char **args;
	const char **dependency_args;
	const char **feature_names;
	const char **removed_feature_names;
	const char *output_name;
	const char *runner_output_name;
	const char *project_name;
	const char *target_select;
	const char *path;
	const char *vendor_download_path;
	const char *template;
	const char **unchecked_directories;
	LinkerType linker_type;
	ValidationLevel validation_level;
	TestLogLevel test_log_level;
	Ansi ansi;
	bool test_breakpoint;
	bool test_quiet;
	bool test_nosort;
	bool test_noleak;
	bool test_show_output;
	bool benchmark_csv_report;
	const char *custom_linker_path;
	uint32_t symtab_size;
	unsigned version;
	Warnings warnings;
	CompilerBackend backend;
	CompilerCommand command;
	struct
	{
		ProjectSubcommand command;
		const char *target_name;
		TargetType target_type;
		const char **sources;

		/* Support for flags for 'view' */
		struct
		{
			uint16_t flags_bitvector;
			bool verbose;
		} view_modifier;
	} project_options;
	CompileOption compile_option;
	TrustLevel trust_level;
	DiagnosticsSeverity severity[DIAG_END_SENTINEL];
	OptimizationSetting optsetting;
	DebugInfo debug_info_override;
	ShowBacktrace show_backtrace;
	ArchOsTarget arch_os_target_override;
	SafetyLevel safety_level;
	PanicLevel panic_level;
	SingleModule single_module;
	SplitModules split_modules;
	UnrollLoops unroll_loops;
	MergeFunctions merge_functions;
	InfiniteLoopDetect infinite_loop_detect;
	SectionsSetting function_sections;
	SectionsSetting data_sections;
	AutoVectorization loop_vectorization;
	AutoVectorization slp_vectorization;
	bool emit_llvm;
	bool emit_asm;
	bool test_mode;
	int lsp_mode;
	bool no_entry;
	bool no_obj;
	bool keep_object_files;
	bool no_headers;
	bool no_compress;
	bool read_stdin;
	bool print_output;
	bool print_input;
	bool run_once;
	bool suppress_run;
	bool no_deps;
	bool docgen_json_out;
	bool docgen_append;
	bool fetch_accept_license;
	bool fetch_compressed;
	bool msvc_show_versions;
	bool msvc_fetch_headers;
	ImplicitFloat implicit_float;
	SoftFloat soft_float;
	StructReturn x86_struct_return;
	const char *msvc_version_override;
	const char *msvc_sdk_version_override;
	const char *fetch_sdk_target;
	const char *macos_sdk_version_override;
	const char *project_version_override;
	const char *extension;
	AuthorEntry *authors_add;
	bool macos_list_sdks, macos_fetch_sdk_list;
	const char **fetch_sdk_archs;
	int verbosity_level;
	StatsMode stats_mode;
	const char *stats_file;
	const char *panicfn;
	const char *benchfn;
	const char *testfn;
	const char *compiler_rt_module;
	const char *cc;
	const char *cflags;
	const char *build_dir;
	const char *output_dir;
	const char *llvm_out;
	const char *asm_out;
	const char *header_out;
	const char *obj_out;
	const char *exec_dir;
	const char *script_dir;
	const char **emit_only;
	const char *dep_file;
	RelocModel reloc_model;
	X86VectorCapability x86_vector_capability;
	X86CpuSet x86_cpu_set;
	AppleCpuSet apple_cpu_set;
	RiscvCpuSet riscv_cpu_set;
	Win64Simd win_64_simd;
	WinDebug win_debug;
	FpOpt fp_math;
	EmitStdlib emit_stdlib;
	UseOldGenerics use_old_generics;
	UseStdlib use_stdlib;
	StaticAnalysis static_analysis;
	CustomLibc custom_libc;
	LinkLibc link_libc;
	StripUnused strip_unused;
	OptimizationLevel optlevel;
	SizeOptimizationLevel optsize;
	RiscvAbi riscv_abi;
	LinuxLibc linux_libc;
	MemoryEnvironment memory_environment;
	SanitizeMode sanitize_mode;
	StackProbe stack_probe;
	StackProtector stack_protector;
	uint32_t stack_probe_size;
	uint32_t max_vector_size;
	uint32_t max_stack_object_size;
	const char *cpu_flags;
	uint32_t max_macro_iterations;
	uint32_t max_generic_instances;
	bool is_project;
	bool print_keywords;
	bool print_attributes;
	bool print_builtins;
	bool print_operators;
	bool print_type_properties;
	bool print_project_properties;
	bool print_manifest_properties;
	bool print_precedence;
	bool print_x86cpu_options;
	X86CpuSet print_x86cpu_features;
	bool print_linking;
	bool print_env;
	bool print_asm;
	bool build_benchmark;
	bool build_test;
} BuildOptions;

typedef struct
{
	struct Library__ *parent;
	ArchOsTarget arch_os;
	const char *cc;
	const char *cflags;
	WinCrtLinking win_crt;
	const char **source_dirs;
	const char **csource_dirs;
	const char **csources;
	const char **cinclude_dirs;
	const char **execs;
	const char **link_flags;
	const char **linked_libs;
	const char **dependencies;
} LibraryTarget;

typedef struct Library__
{
	const char *dir;
	const char *provides;
	const char *linklib_dir;
	const char **dependencies;
	const char **execs;
	const char *cc;
	const char *cflags;
	const char **source_dirs;
	const char **csource_dirs;
	const char **cinclude_dirs;
	WinCrtLinking win_crt;
	LibraryTarget *target_used;
	LibraryTarget **targets;
} Library;

typedef struct
{
	TargetType type;
	Library **library_list;
	LibraryTarget **ccompiling_libraries;
	const char *name;
	const char *runner_output_name;
	const char *output_name;
	const char *extension;
	const char *version;
	bool version_override;
	const char *langrev;
	const char **source_dirs;
	const char **test_source_dirs;
	const char **sources;
	const char **object_files;
	const char **llvm_ir_files;
	const char **libdirs;
	const char **libs;
	const char **linker_libdirs;
	const char **linker_libs;
	const char *cpu;
	const char *echo_prefix;
	const char **link_args;
	const char *build_dir;
	const char *project_dir;
	const char *object_file_dir;
	const char *output_dir;
	const char *ir_file_dir;
	const char *asm_file_dir;
	const char *header_file_dir;
	const char *script_dir;
	const char *exec_dir;
	const char *run_dir;
	const char **emit_only;
	const char *dep_file;
	bool is_non_project;
	bool run_after_compile;
	bool delete_after_run;
	bool generate_benchmark_runner;
	bool generate_test_runner;
	bool test_output;
	int lsp_output;
	bool docgen;
	bool docgen_json_out;
	bool docgen_append;
	const char *docgen_out;
	bool output_headers;
	bool no_compress;
	bool output_ast;
	bool lex_only;
	bool parse_only;
	bool check_only;
	bool emit_llvm;
	bool emit_asm;
	bool emit_object_files;
	bool keep_object_files;
	bool build_benchmark;
	bool build_test;
	bool silent;
	bool quiet;
	bool read_stdin;
	bool print_output;
	bool print_input;
	const char **input_files;
	bool print_linking;
	bool no_entry;
	bool kernel_build;
	StatsMode stats;
	const char *stats_file;
	bool collect_stats;
	bool collect_stats_lists;
	bool single_threaded;
	int build_threads;
	TrustLevel trust_level;
	OptimizationSetting optsetting;
	OptimizationLevel optlevel;
	MemoryEnvironment memory_environment;
	SizeOptimizationLevel optsize;
	SingleModule single_module;
	SplitModules split_modules;
	ValidationLevel validation_level;
	UseStdlib use_stdlib;
	StaticAnalysis static_analysis;
	EmitStdlib emit_stdlib;
	UseOldGenerics use_old_generics;
	LinkLibc link_libc;
	CustomLibc custom_libc;
	ShowBacktrace show_backtrace;
	StripUnused strip_unused;
	DebugInfo debug_info;
	SectionsSetting function_sections;
	SectionsSetting data_sections;
	MergeFunctions merge_functions;
	InfiniteLoopDetect infinite_loop_detect;
	UnrollLoops unroll_loops;
	AutoVectorization loop_vectorization;
	AutoVectorization slp_vectorization;
	RelocModel reloc_model;
	ArchOsTarget arch_os_target;
	CompilerBackend backend;
	LinkerType linker_type;
	StackProbe stack_probe;
	StackProtector stack_protector;
	uint32_t stack_probe_size;
	const char *cpu_flags;
	int32_t symtab_size;
	int32_t max_vector_size;
	int32_t max_stack_object_size;
	int32_t max_macro_iterations;
	int32_t max_generic_instances;
	int32_t switchrange_max_size;
	int32_t switchjump_max_size;
	const char **args;
	const char *panicfn;
	const char *benchfn;
	const char *testfn;
	const char *compiler_rt_module;
	const char *cc;
	const char *cflags;
	const char **csource_dirs;
	const char **csources;
	const char **cinclude_dirs;
	const char **exec;
	const char **env;
	const char *env_expand_error;
	const char **depends_on;
	AuthorEntry *authors;
	const char **feature_list;
	const char **removed_feature_list;
	const char *custom_linker_path;
	Warnings warnings;
	struct
	{
		WinDebug win_debug;
		SoftFloat soft_float : 3;
		StructReturn x86_struct_return : 3;
		X86VectorCapability x86_vector_capability : 4;
		RiscvAbi riscv_abi : 4;
		RiscvCpuSet riscv_cpu_set : 4;
		Win64Simd pass_win64_simd_as_arrays : 3;
		bool trap_on_wrap : 1;
		bool sanitize_address : 1;
		bool sanitize_memory : 1;
		bool sanitize_thread : 1;
		ImplicitFloat implicit_float : 3;
		FpOpt fp_math;
		SafetyLevel safe_mode;
		PanicLevel panic_level;
		X86CpuSet x86_cpu_set;
		AppleCpuSet apple_cpu_set;
	} feature;
	struct
	{
		const char *sysroot;
		const char *min_version;
		const char *sdk_version;
		DarwinSDK *sdk;
	} macos;
	struct
	{
		const char *sysroot;
		const char *min_version;
		const char *sdk_version;
		DarwinSDK *sdk;
		bool simulator;
	} ios;
	struct
	{
		const char *sdk;
		const char *def;
		const char *vs_dirs;
		WinSubsystem subsystem;
		WinCrtLinking crt_linking;
	} win;
	struct
	{
		LinuxLibc libc;
		const char *crt;
		const char *crtbegin;
	} linuxpaths;
	struct
	{
		const char *ndk_path;
		int api_version;
	} android;
	const char *bsd_sysroot;
} BuildTarget;

static const char *x86_cpu_set[8] = {
	[X86CPU_BASELINE] = "baseline", // NOLINT
	[X86CPU_SSSE3] = "ssse3",
	[X86CPU_SSE4] = "sse4",
	[X86CPU_AVX1] = "avx1",
	[X86CPU_AVX2_V1] = "avx2-v1",
	[X86CPU_AVX2_V2] = "avx2-v2",
	[X86CPU_AVX512] = "avx512",
	[X86CPU_NATIVE] = "native"
};

static const char *apple_cpu_set[APPLE_CPU_NATIVE + 1] = {
	[APPLE_CPU_A7] = "A7",
	[APPLE_CPU_A12] = "A12",
	[APPLE_CPU_A13] = "A13",
	[APPLE_CPU_A14] = "A14",
	[APPLE_CPU_A15] = "A15",
	[APPLE_CPU_A16] = "A16",
	[APPLE_CPU_A18] = "A18",
	[APPLE_CPU_M1] = "M1",
	[APPLE_CPU_M2] = "M2",
	[APPLE_CPU_M3] = "M3",
	[APPLE_CPU_M4] = "M4",
	[APPLE_CPU_NATIVE] = "native"
};

static const char *riscv_cpu_set[5] = {
	[RISCV_CPU_RVI] = "rvi", // NOLINT
	[RISCV_CPU_RVIMAC] = "rvimac",
	[RISCV_CPU_RVIMAFC] = "rvimafc",
	[RISCV_CPU_RVGC] = "rvgc",
	[RISCV_CPU_RVGCV] = "rvgcv",
};

static BuildTarget default_build_target = {
		.is_non_project = true,
		.optlevel = OPTIMIZATION_NOT_SET,
		.optsetting = OPT_SETTING_NOT_SET,
		.memory_environment = MEMORY_ENV_NORMAL,
		.optsize = SIZE_OPTIMIZATION_NOT_SET,
		.arch_os_target = ARCH_OS_TARGET_DEFAULT,
		.debug_info = DEBUG_INFO_NOT_SET,
		.show_backtrace = SHOW_BACKTRACE_NOT_SET,
		.use_stdlib = USE_STDLIB_NOT_SET,
		.static_analysis = STATIC_ANALYSIS_NOT_SET,
		.link_libc = LINK_LIBC_NOT_SET,
		.emit_stdlib = EMIT_STDLIB_NOT_SET,
		.use_old_generics = USE_OLD_GENERICS_NOT_SET,
		.custom_libc = CUSTOM_LIBC_NOT_SET,
		.linker_type = LINKER_TYPE_NOT_SET,
		.backend = BACKEND_NOT_SET,
		.validation_level = VALIDATION_NOT_SET,
		.single_module = SINGLE_MODULE_NOT_SET,
		.split_modules = SPLIT_MODULES_NOT_SET,
		.unroll_loops = UNROLL_LOOPS_NOT_SET,
		.merge_functions = MERGE_FUNCTIONS_NOT_SET,
		.infinite_loop_detect = INFINITE_LOOP_DETECT_NOT_SET,
		.slp_vectorization = VECTORIZATION_NOT_SET,
		.loop_vectorization = VECTORIZATION_NOT_SET,
		.function_sections = SECTIONS_SETTING_NOT_SET,
		.data_sections = SECTIONS_SETTING_NOT_SET,
		.strip_unused = STRIP_UNUSED_NOT_SET,
		.symtab_size = DEFAULT_SYMTAB_SIZE,
		.reloc_model = RELOC_DEFAULT,
		.cc = NULL,
		.extension = NULL,
		.version = "1.0.0",
		.langrev = "1",
		.cpu = "generic",
		.type = TARGET_TYPE_EXECUTABLE,
		.feature.x86_struct_return = STRUCT_RETURN_DEFAULT,
		.feature.soft_float = SOFT_FLOAT_DEFAULT,
		.feature.fp_math = FP_DEFAULT,
		.feature.implicit_float = IMPLICIT_FLOAT_NOT_SET,
		.feature.trap_on_wrap = false,
		.feature.riscv_abi = RISCV_ABI_DEFAULT,
		.feature.x86_vector_capability = X86VECTOR_DEFAULT,
		.feature.x86_cpu_set = X86CPU_DEFAULT,
		.feature.apple_cpu_set = APPLE_CPU_DEFAULT,
		.feature.riscv_cpu_set = RISCV_CPU_DEFAULT,
		.feature.win_debug = WIN_DEBUG_DEFAULT,
		.feature.safe_mode = SAFETY_NOT_SET,
		.feature.panic_level = PANIC_NOT_SET,
		.win.crt_linking = WIN_CRT_DEFAULT,
		.win.def = NULL,
		.win.subsystem = WIN_SUBSYSTEM_DEFAULT,
		.linuxpaths.libc = LINUX_LIBC_NOT_SET,
		.switchrange_max_size = DEFAULT_SWITCHRANGE_MAX_SIZE,
		.switchjump_max_size = DEFAULT_SWITCH_JUMP_MAX_SIZE,
		.quiet = false,
		.stack_probe = STACK_PROBE_NOT_SET,
		.stack_protector = STACK_PROTECTOR_NOT_SET,
		.stack_probe_size = DEFAULT_STACK_PROBE_SIZE,
};


extern const char *project_default_keys[][2];
extern const int project_default_keys_count;
extern const char *project_target_keys[][2];
extern const int project_target_keys_count;
extern const char *manifest_default_keys[][2];
extern const int manifest_default_keys_count;
extern const char *manifest_target_keys[][2];
extern const int manifest_target_keys_count;
extern const char *arch_os_target[ARCH_OS_TARGET_LAST + 1];
extern LinuxLibc default_libc;

void fetch_winsdk(BuildOptions *options);
void fetch_macsdk(BuildOptions *options);
void fetch_sdk(BuildOptions *options);
// Bionic implements ELF TLS from this API level (Android 10); below it, use emutls.
#define ANDROID_API_ELF_TLS 29
char *fetch_android_ndk(BuildOptions *options);
bool android_uses_ndk(void);
const char *android_ndk_prebuilt_dir(void);
const char *android_ndk_clang(void);
BuildOptions parse_arguments(int argc, const char *argv[]);
ArchOsTarget arch_os_target_from_string(const char *target);
bool command_accepts_files(CompilerCommand command);
bool command_passes_args(CompilerCommand command);
void update_build_target_with_opt_level(BuildTarget *target, OptimizationSetting level);
const char *check_dir(const char *path);
void create_project(BuildOptions *build_options);
void create_library(BuildOptions *build_options);
void resolve_libraries(BuildTarget *build_target);
const char** get_project_dependency_directories(void);
void add_libraries_to_project_file(const char** libs);
const char *registry_url(BuildOptions *options);
void fetch_lib(BuildOptions *options, bool is_vendor, const char **libraries_to_fetch);
LibraryPathInfo parse_library_path(const char *path);
const char *load_fetch_info(const char *base, const char *name, LibraryInfo *info);
const char *registry_fetch_single(BuildOptions *options, LibraryPathInfo *dependency, const char *path, bool progress);
const char *library_path_info_to_string(LibraryPathInfo *dependency);
void convert_library_paths_to_plain_library_names(const char **libs);
void build_source_library(BuildTarget *target);
const char *check_output_extension(const char *extension);
const char *parse_author(const char *author, AuthorEntry *entry);
void author_list_add(AuthorEntry **list_ref, AuthorEntry entry);
void view_project(BuildOptions *build_options);
bool project_has_target(const char *name);
void docgen_select_target(BuildOptions *options);
void add_target_project(BuildOptions *build_options);
void fetch_project(BuildOptions* options);
void print_build_env(void);
