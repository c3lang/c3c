// Copyright (c) 2019-2026 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by the GNU LGPLv3.0 license
// a copy of which can be found in the LICENSE file.

#include "compiler_internal.h"
#include "../build/project.h"
#include "../utils/json.h"
#include <compiler_tests/benchmark.h>
#include "../utils/whereami.h"

#if LLVM_AVAILABLE
#include "c3_llvm.h"
#endif
#include "git_hash.h"
#include <errno.h>

#define MAX_OUTPUT_FILES 1000000
#define MAX_MODULES 100000

static Decl dummy_feature_builtin_decl__;
static Decl *feature_builtin_decl = &dummy_feature_builtin_decl__;

typedef struct LibraryOverview
{
	const char *name;
	const char *description;
	const char *latest;
	const char *updated;
	JSONObject **tags;
	JSONObject **versions;
} LibraryOverview;


CompilerState compiler;

Vmem ast_arena;
Vmem expr_arena;
Vmem decl_arena;
Vmem type_info_arena;
Vmem sourceloc_arena;

const char* c3_suffix_list[3] = { ".c3", ".c3t", ".c3i" };

const PanicFunctionDescriptor panic_fn_desc[PANIC_FN_COUNT] = {
	[PANIC_FN_MESSAGE] =              { .name = "message", .text_count = 1 },
	[PANIC_FN_ASSERT] =               { .name = "assert", .format = "Assert \"%s\" failed.", .summary = "Assert failed", .text_count = 1 },
	[PANIC_FN_ASSERT_VIOLATION] =     { .name = "assert_violation", .format = "Assert violation" },
	[PANIC_FN_ASSERT_ARGS] =          { .name = "assert_args", .format = NULL, .summary = "Assert violation", .text_count = 1, .value_count = 1 },
	[PANIC_FN_REQUIRE] =              { .name = "require", .format = "@require \"%s\" violated.", .summary = "@require violated", .text_count = 1 },
	[PANIC_FN_REQUIRE_MESSAGE] =      { .name = "require_message", .format = "@require \"%s\" violated: '%s'.", .summary = "@require violated", .text_count = 2 },
	[PANIC_FN_ENSURE] =               { .name = "ensure", .format = "@ensure \"%s\" violated.", .summary = "@ensure violated", .text_count = 1 },
	[PANIC_FN_ENSURE_MESSAGE] =       { .name = "ensure_message", .format = "@ensure \"%s\" violated: '%s'.", .summary = "@ensure violated", .text_count = 2 },
	[PANIC_FN_REF_PARAM] =            { .name = "ref_param", .format = "Reference parameter '%s' was passed a null pointer argument.", .summary = "Reference parameter was passed a null pointer argument.", .text_count = 1 },
	[PANIC_FN_REF_ARG] =              { .name = "ref_arg", .format = "Passed null to a ref ('&') parameter." },
	[PANIC_FN_NULL_METHOD] =          { .name = "null_method", .format = "Called a method on a null value." },
	[PANIC_FN_NULL_POINTER] =         { .name = "null_pointer", .format = "Dereference of null pointer, '%s' was null.", .summary = "Dereference of null pointer", .text_count = 1 },
	[PANIC_FN_DEREF] =                { .name = "deref", .text_count = 1, .value_count = 2 },
	[PANIC_FN_NULL_FUNCTION] =        { .name = "null_function", .format = "Calling null function pointer, '%s' was null.", .summary = "Calling null function pointer", .text_count = 1 },
	[PANIC_FN_NO_METHOD] =            { .name = "no_method", .format = "No method '%s' could be found on target", .summary = "No method could be found on target", .text_count = 1 },
	[PANIC_FN_ADD_OVERFLOW] =         { .name = "add_overflow", .format = "Addition overflow" },
	[PANIC_FN_SUB_OVERFLOW] =         { .name = "sub_overflow", .format = "Subtraction overflow" },
	[PANIC_FN_MUL_OVERFLOW] =         { .name = "mul_overflow", .format = "Integer multiplication overflow" },
	[PANIC_FN_NEG_OVERFLOW] =         { .name = "neg_overflow", .format = "Signed negation overflow" },
	[PANIC_FN_DIV_ZERO] =             { .name = "div_zero", .format = "Division by zero." },
	[PANIC_FN_REM_ZERO] =             { .name = "rem_zero", .format = "% by zero." },
	[PANIC_FN_INFINITE_LOOP] =        { .name = "infinite_loop", .format = "Infinite loop found" },
	[PANIC_FN_ACCESS_INNER] =         { .name = "access_inner", .format = "Attempted to access 'inner' on non composite type" },
	[PANIC_FN_ACCESS_NAMES] =         { .name = "access_names", .format = "Attempted to access 'names' on non enum/fault type." },
	[PANIC_FN_ACCESS_LEN] =           { .name = "access_len", .format = "Attempted to access 'len' on non array type" },
	[PANIC_FN_UNALIGNED] =            { .name = "unaligned", .format = "Unaligned access: ptr %% %s = %s, use mem::load / mem::store for unaligned access.", .summary = "Unaligned pointer access detected", .value_count = 2 },
	[PANIC_FN_UNWRAP] =               { .name = "unwrap", .format = "Unexpected fault '%s' was unwrapped!", .summary = "Force unwrap failed!", .value_count = 1 },
	[PANIC_FN_SHIFT] =                { .name = "shift", .format = "Shift amount out of range (was %s).", .summary = "Invalid shift", .value_count = 1 },
	[PANIC_FN_INDEX] =                { .name = "index", .value_count = 2 },
	[PANIC_FN_INDEX_NEGATIVE] =       { .name = "index_negative", .format = "Negative array indexing (index was %d)", .summary = "Negative array indexing", .value_count = 1 },
	[PANIC_FN_INDEX_BOUNDS] =         { .name = "index_bounds", .format = "Array index out of bounds (array had size %d, index was %d)", .summary = "Array index out of bounds", .value_count = 2 },
	[PANIC_FN_SLICE] =                { .name = "slice", .value_count = 4 },
	[PANIC_FN_SLICE_START] =          { .name = "slice_start", .format = "Index exceeds array length (array had size %d, index was %d).", .summary = "Index exceeds array len", .value_count = 2 },
	[PANIC_FN_SLICE_START_NEGATIVE] = { .name = "slice_start_negative", .format = "Negative indexing (%d)", .summary = "Negative value", .value_count = 1 },
	[PANIC_FN_SLICE_LEN_NEGATIVE] =   { .name = "slice_len_negative", .format = "Negative value (%d) given for slice length.", .summary = "Negative slice length", .value_count = 1 },
	[PANIC_FN_SLICE_END] =            { .name = "slice_end", .format = "End index out of bounds (end index of %d exceeds size of %d)", .summary = "End index out of bounds", .value_count = 2 },
	[PANIC_FN_SLICE_RANGE_NEGATIVE] = { .name = "slice_range_negative", .format = "Negative size (slice was: [%d..%d])", .summary = "Negative size", .value_count = 2 },
	[PANIC_FN_SLICE_COPY] =           { .name = "slice_copy", .format = "Slice copy length mismatch (%d != %d).", .summary = "Length mismatch", .value_count = 2 },
	[PANIC_FN_ENUM_NEGATIVE] =        { .name = "enum_negative", .format = "Attempt to convert a negative value (%d) to enum '%s' failed.", .summary = "Attempt to convert negative value to enum failed.", .text_count = 1, .value_count = 1 },
	[PANIC_FN_ENUM_RANGE] =           { .name = "enum_range", .format = "Attempting to convert %d to enum '%s' failed as the value exceeds the max ordinal (%d).", .summary = "Failed integer to enum conversion", .text_count = 1, .value_count = 2 },
};

static void clean_obj_files(void);
static void compiler_compile(void);
static void delete_object_files(const char **files, size_t count);
static bool feature_def_resolve(Decl *decl);
static bool resolve_feature_defs(void);

static const char *out_name(void)
{
	if (compiler.build.output_name) return compiler.build.output_name;
	if (compiler.build.name) return compiler.build.name;
	return NULL;
}

#define START_VMEM_SIZE (sizeof(size_t) == 4 ? 1024 : 4096)

void compiler_init(BuildOptions *build_options)
{
	// Process --path
	if (build_options->path && !dir_change(build_options->path))
	{
		error_exit("Failed to change path to '%s'.", build_options->path);
	}
	char buffer[1024];
	const char *project_path = getcwd(buffer, 1024);
	compiler.base_dir = project_path ? str_dup(project_path) : ".";
	// Whether docgen uses the project depends on the directory given by --path.
	if (build_options->command == COMMAND_DOCGEN) docgen_select_target(build_options);
	if (!build_options->is_project)
	{
		FOREACH(const char *, dir, build_options->unchecked_directories)
		{
			(void)check_dir(dir);
		}
	}

	compiler.stats.init_time = -1;
	compiler.stats.parsing_time = -1;
	compiler.stats.sema_time = -1;
	compiler.stats.ir_gen_time = -1;
	compiler.stats.codegen_time = -1;
	compiler.stats.link_time = -1;

	INFO_LOG("Version: %s", COMPILER_VERSION);

	GlobalContext new_context = { .in_panic_mode = false };
	compiler.context = new_context;
	// Skip library detection.
	//compiler.lib_dir = find_lib_dir();
	//DEBUG_LOG("Found std library: %s", compiler.lib_dir);
	htable_init(&compiler.context.modules, 16 * 1024);
	pathtable_init(&compiler.context.path_symbols, INITIAL_SYMBOL_MAP);
	decltable_init(&compiler.context.symbols, INITIAL_SYMBOL_MAP);

	htable_init(&compiler.context.features, 1024);
	htable_init(&compiler.context.feature_def_table, 64);
	htable_init(&compiler.context.compiler_defines, 16 * 1024);
	methodtable_init(&compiler.context.method_extensions, 16 * 1024);
	compiler.context.module_list = NULL;
	compiler.context.method_extension_list = NULL;

	vmem_init(&ast_arena, START_VMEM_SIZE);
	ast_calloc();
	vmem_init(&expr_arena, START_VMEM_SIZE);
	expr_calloc();
	vmem_init(&decl_arena, START_VMEM_SIZE);
	decl_calloc();
	vmem_init(&type_info_arena, START_VMEM_SIZE);
	type_info_calloc();
	vmem_init(&sourceloc_arena, START_VMEM_SIZE);
	sourceloc_calloc();
	// Create zero index value.
	if (build_options->std_lib_dir)
	{
		compiler.context.lib_dir = build_options->std_lib_dir;
	}
	else
	{
		compiler.context.lib_dir = find_lib_dir();
	}

	compiler.context.ansi = build_options->ansi;
	if (build_options->print_env)
	{
		compiler.context.should_print_environment = true;
	}
	if (build_options->print_asm)
	{
		compiler.context.should_print_asm = true;
	}
}

static void compiler_lex(void)
{
	FOREACH(const char *, source, compiler.context.sources)
	{
		bool loaded = false;
		const char *error;
		File *file = source_file_load(source, &loaded, &error);
		if (!file) error_exit("%s", error);
		if (loaded) continue;
		Lexer lexer = { .file = file };
		lexer_init(&lexer);
		OUTF("# %s\n", file->full_path);
		while (lexer_next_token(&lexer))
		{
			TokenType token_type = lexer.token_type;
			OUTF("%s ", token_type_to_string(token_type));
			if (token_type == TOKEN_EOF) break;
		}
		OUTN("");
	}
	exit_compiler(COMPILER_SUCCESS_EXIT);
}



typedef struct CompileData_
{
	void *context;
	const char *object_name;
	Task task;
	const char *c_file;
	const char *cc;
	const char *cflags;
	const char **cinclude_dirs;
	const char *output_subdir;
	char *c_file_out;
	bool (*compile)(void *compile_data);
	double time;
} CompileData;

#if LLVM_AVAILABLE
static bool thread_compile_task_llvm(void *compile_data)
{
	CompileData *data = compile_data;
	return llvm_codegen(data->context, &data->object_name);
}

static bool thread_compile_task_llvm_ir(void *compile_data)
{
	CompileData *data = compile_data;
	return llvm_codegen_ir_file(data->context, &data->object_name);
}
#else
static bool thread_compile_task_llvm(void *compile_data)
{
	eprintf("LLVM backend not available.\n");
	return false;
}
#endif

static bool thread_compile_c_source(void *compile_data)
{
	CompileData *data = compile_data;
	data->object_name = cc_compiler(data->cc, data->c_file, NULL, data->cflags, data->cinclude_dirs, data->output_subdir, data->c_file_out);
	return data->object_name != NULL;
}

static bool thread_compile_task_c(void *compile_data)
{
	CompileData *data = compile_data;
	return c_codegen(data->context, &data->object_name);
}

static bool thread_compile_task_timed(void *compile_data)
{
	CompileData *data = compile_data;
	BenchTime start = benchstart();
	bool success = data->compile(data);
	data->time = benchmark(start);
	return success;
}

static const char *c_source_cflags(const char *cc, const char *cflags)
{
	if (compiler.platform.os != OS_TYPE_WIN32 || !cc_is_msvc(cc)) return cflags;
	const char *crt_flag = windows_crts[windows_crt_linking()].cl_flag;
	// The last /MD or /MT wins, so cflags can override the default.
	return cflags ? str_printf("%s %s", crt_flag, cflags) : crt_flag;
}

static Task *compile_data_task(CompileData *data, bool (*compile)(void *compile_data))
{
	data->compile = compile;
	data->task = (Task){ .task = compiler.build.collect_stats ? &thread_compile_task_timed : compile, .arg = data };
	return &data->task;
}

const char *build_base_name(void)
{
	const char *name = out_name();
	if (name) return name;
	Module **modules = compiler.context.module_list;
	Module *main_module = (modules[0] == compiler.context.core_module && vec_size(modules) > 1) ? modules[1] : modules[0];
	return main_module->short_path;
}

static const char *exe_name(void)
{
	ASSERT(compiler.build.output_name || compiler.build.name || compiler.context.main || compiler.build.no_entry);
	const char *name = out_name();
	if (!name && compiler.build.no_entry)
	{
		name = "out";
	}
	if (!name)
	{
		name = compiler.context.main->unit->module->short_path;
	}

	// Use custom extension if specified
	if (compiler.build.extension)
	{
		return str_cat(name, compiler.build.extension);
	}

	switch (compiler.build.arch_os_target)
	{
		case WINDOWS_AARCH64:
		case WINDOWS_X64:
		case MINGW_X64:
			return str_cat(name, ".exe");
		case EMSCRIPTEN_WASM32:
			if (str_has_suffix(name, ".js") || str_has_suffix(name, ".html") || str_has_suffix(name, ".wasm")) return name;
			return str_cat(name, ".js"); // .js produces JS glue + .wasm bundle (matches emcc default)
		case WASM32:
		case WASM64:
			if (str_has_suffix(name, ".wasm")) return name;
			return str_cat(name, ".wasm");
		default:
			return name;
	}
}

static const char *dynamic_lib_name(void)
{
	const char *name = build_base_name();

	// Use custom extension if specified
	if (compiler.build.extension)
	{
		return str_cat(name, compiler.build.extension);
	}

	return str_cat(name, compiler.platform.dylib_suffix);
}

const char *static_lib_name(void)
{
	const char *name = build_base_name();

	// Use custom extension if specified
	if (compiler.build.extension)
	{
		return str_cat(name, compiler.build.extension);
	}

	switch (compiler.build.arch_os_target)
	{
		case WINDOWS_AARCH64:
		case WINDOWS_X64:
		case MINGW_X64:
			return str_cat(name, ".lib");
		default:
			return str_cat(name, ".a");
	}
}

static void free_arenas(void)
{
	if (compiler.build.collect_stats)
	{
		compiler.stats.ast_memory = (int64_t)ast_arena.allocated;
		compiler.stats.decl_memory = (int64_t)decl_arena.allocated;
		compiler.stats.expr_memory = (int64_t)expr_arena.allocated;
		compiler.stats.type_info_memory = (int64_t)type_info_arena.allocated;
		compiler.stats.sourceloc_memory = (int64_t)sourceloc_arena.allocated;
	}

	ast_arena_free();
	decl_arena_free();
	expr_arena_free();
	type_info_arena_free();
	sourceloc_arena_free();
}

static void delete_object_files(const char **files, size_t count)
{
	if (compiler.build.keep_object_files) return;
	for (size_t i = 0; i < count; i++)
	{
		assert(files);
		file_delete_file(files[i]);
	}
}

void compiler_parse(void)
{
	// Cleanup any errors (could there really be one here?!)
	global_context_clear_errors();
	const char *rt = compiler.build.compiler_rt_module ? compiler.build.compiler_rt_module : "compiler_rt";
	compiler.context.compiler_rt_path = (Path) { .module = rt, .len = (uint32_t)strlen(rt) };

	// Add the standard library
	if (compiler.context.lib_dir && !no_stdlib())
	{
		file_add_wildcard_files(&compiler.context.sources, compiler.context.lib_dir, true, c3_suffix_list, 3);
	}

	// Load and parse all files.
	bool has_error = false;
	if (compiler.build.print_input)
	{
		puts("# input-files-begin");
	}
	FOREACH(const char *, source, compiler.context.sources)
	{
		bool loaded = false;
		const char *error;
		File *file = source_file_load(source, &loaded, &error);
		if (!file) error_exit("%s", error);
		if (loaded) continue;
		if (!parse_file(file)) has_error = true;
		if (compiler.build.print_input) puts(file->full_path);
	}
	if (compiler.build.print_input)
	{
		puts("# input-files-end");
	}
	if (compiler.build.read_stdin)
	{
		if (!parse_stdin()) has_error = true;
	}

	if (!has_error && !resolve_feature_defs()) has_error = true;

	if (has_error)
	{
		if (compiler.build.lsp_output)
		{
			eprintf("> ENDLSP-ERROR\n");
			exit_compiler(COMPILER_SUCCESS_EXIT);
		}
		exit_compiler(EXIT_FAILURE);
	}
	compiler.stats.parsing_time = bench_mark();
}

bool compiler_should_output_file(const char *file)
{
	if (!vec_size(compiler.build.emit_only)) return true;
	FOREACH(const char *, f, compiler.build.emit_only)
	{
		if (str_eq(file, f)) return true;
	}
	return false;
}

static void create_output_dir(const char *dir)
{
	if (!dir) return;
	if (strlen(dir) == 0) return;
	if (file_exists(dir))
	{
		if (!file_is_dir(dir)) error_exit("Output directory is not a directory %s.", dir);
		return;
	}
	scratch_buffer_clear();
	scratch_buffer_append(dir);
	dir_make_recursive(scratch_buffer_to_string());
	if (!file_exists(dir))
	{
		error_exit("Failed to create directory '%s'.", dir);
	}
}

static void compiler_run_after_compile(const char *output_exe)
{
	DEBUG_LOG("Run %s", output_exe);
	const char *name = output_exe;
	while (name[0] == '.' && name[1] == '/') name += 2;
	scratch_buffer_clear();
#if PLATFORM_WINDOWS
	int len = (int)strlen(name);
	for (int i = 0; i < len; i++)
	{
		if (name[i] == '/')
		{
			if (name[i + 1] == '.' && name[i + 2] == '/')
			{
				i++;
				continue;
			}
			scratch_buffer_append_char('\\');
			continue;
		}
		scratch_buffer_append_char(name[i]);
	}
#else
	if (name[0] != '/') scratch_buffer_append("./");
	scratch_buffer_append(name);
#endif
	name = scratch_buffer_to_string();
	const char *full_path = realpath(scratch_buffer_to_string(), NULL);
	if (!full_path)
	{
		error_exit("The binary '%s' was unexpectedly not found.", scratch_buffer_to_string());
	}
	if (compiler.platform.os == OS_TYPE_EMSCRIPTEN)
	{
		if (str_has_suffix(name, ".js"))
		{
			OUTF("Emscripten target detected. To run, use 'node %s'.\n", name);
		}
		else if (str_has_suffix(name, ".html"))
		{
			OUTF("Emscripten target detected. To run, use 'emrun %s'.\n", name);
		}
		else
		{
			OUTF("Emscripten target detected. Not auto-running.\n");
		}
		return;
	}
	if (arch_is_wasm(compiler.platform.arch))
	{
		OUTF("WASM target detected. Not auto-running (use wasmtime, wasmer, or similar).\n");
		return;
	}
	OUTF("Launching %s", name);
	FOREACH(const char *, arg, compiler.build.args)
	{
		OUTF(" %s", arg);
	}
	if (compiler.build.run_dir)
	{
		OUTF(" from directory %s", compiler.build.run_dir);
		dir_change(compiler.build.run_dir);
	}
	OUTN("");
	int ret = run_subprocess(full_path, compiler.build.args);
	if (compiler.build.delete_after_run)
	{
		file_delete_file(full_path);
	}
	if (ret < 0) exit_compiler(EXIT_FAILURE);
	OUTF("Program completed with exit code %d.\n", ret);
	if (ret != 0) exit_compiler(ret);
}

static const char *expand_and_create_build_output_path(const char *output_file)
{
	if (file_path_is_relative(output_file))
	{
		output_file = file_append_path(compiler.build.output_dir, output_file);
	}
	file_create_folders(output_file);
	return output_file;
}
static bool compiler_link_exe(const char *output_exe, const char **obj_files, int output_file_count)
{
	bool system_linker_available = link_libc() && compiler.platform.os != OS_TYPE_WIN32;
	bool is_emscripten = compiler.platform.os == OS_TYPE_EMSCRIPTEN;
#if __APPLE__
	bool is_ios_with_sdk = compiler.platform.os == OS_TYPE_IOS && compiler.build.ios.sysroot;
#else
	bool is_ios_with_sdk = false;
#endif
	// The C backend's C compiler builds for the target, so it links for it too.
	bool links_with_cc = compiler.build.arch_os_target == default_target || is_emscripten || is_ios_with_sdk
	                     || compiler.build.backend == BACKEND_C;
	const char *cc = NULL;
	const char *no_system_linker = !link_libc()
		? "the C compiler is only used as linker when linking libc (--link-libc=yes)"
		: "the C compiler isn't used as linker for Windows targets";
	// Otherwise the built-in linker is used and there may be no C compiler for the target.
	if (system_linker_available && (links_with_cc || compiler.build.linker_type == LINKER_TYPE_CC))
	{
		cc = find_c_compiler();
		if (!file_executable_in_path(cc))
		{
			system_linker_available = false;
			no_system_linker = str_printf("C compiler '%s' not found", cc);
		}
		if (is_emscripten && compiler.build.linker_type != LINKER_TYPE_BUILTIN && (!file_executable_in_path(cc) || !str_contains(cc, "emcc")))
		{
			error_exit("\"emscripten\" target requires Emscripten to be installed on your system; \"%s\" was not found.", cc);
		}
	}
	bool use_system_linker = system_linker_available && links_with_cc;
	switch (compiler.build.linker_type)
	{
		case LINKER_TYPE_CC:
			if (!system_linker_available)
			{
#if LLVM_AVAILABLE
				OUTF("Not linking with the C compiler: %s. Using the built-in linker instead.\n", no_system_linker);
				compiler.build.linker_type = LINKER_TYPE_BUILTIN;
				use_system_linker = false;
#else
				error_exit("Can't link with the C compiler: %s. The built-in linker is not available without LLVM.", no_system_linker);
#endif
				break;
			}
			use_system_linker = true;
			break;
		case LINKER_TYPE_BUILTIN:
#if !LLVM_AVAILABLE
			error_exit("Built-in linker is not available in C3C compiled without LLVM.");
#endif
			use_system_linker = false;
			break;
		case LINKER_TYPE_CUSTOM:
			// platform_linker runs it with the target's link arguments, cross or not.
			use_system_linker = true;
			break;
		default:
#if !LLVM_AVAILABLE
#if PLATFORM_WINDOWS
			use_system_linker = false;
#else
			compiler.build.linker_type = LINKER_TYPE_CC;
			use_system_linker = true;
#endif
#else
			if (!use_system_linker && compiler.build.linker_type == LINKER_TYPE_NOT_SET)
			{
				compiler.build.linker_type = LINKER_TYPE_BUILTIN;
			}
#endif
			break;
		}
	if (use_system_linker || compiler.build.linker_type == LINKER_TYPE_CC)
	{
		compiler.stats.linker = compiler.build.linker_type == LINKER_TYPE_CUSTOM
			? str_printf("custom, using %s", compiler.build.custom_linker_path)
			: str_printf("system, using %s", cc ? cc : find_c_compiler());
		platform_linker(output_exe, obj_files, output_file_count);
		compiler.stats.link_time = bench_mark();
		return true;
	}
	compiler.stats.linker = "built-in (LLD)";
	if (!obj_format_linking_supported(compiler.platform.object_format) || !linker(output_exe, obj_files, output_file_count))
	{
		eprintf("No linking is performed due to missing linker support.\n");
		compiler.build.run_after_compile = false;
		return false;
	}
	compiler.stats.link_time = bench_mark();
	return true;
}

static char *compiler_add_unique_c_file(const char ***table_ref, const char *c_src)
{
	char *filename;
	bool split_worked = file_namesplit(c_src, &filename, NULL);
	if (!split_worked) return str_dup(c_src);
	char *end = strchr(filename, '.');
	int index = 1;
	const char **table = *table_ref;
	const char *test = filename;
	if (end) end[0] = 0;
	while (true)
	{
		FOREACH (const char *, file, table)
		{
			if (STRCASECMP(file, test) == 0) goto NEXT;
		}
		vec_add(*table_ref, str_dup(test));
		if (test == filename)
		{
			scratch_buffer_clear();
			scratch_buffer_append(test);
		}
		if (end) scratch_buffer_printf(".%s", end + 1);
		return scratch_buffer_copy();
NEXT:;
		scratch_buffer_clear();
		scratch_buffer_append(filename);
		scratch_buffer_printf("_%d", index++);
		test = scratch_buffer_to_string();
	}
}

static void compiler_compile(void)
{
	if (compiler.build.lsp_output)
	{
		eprintf("> BEGINLSP\n");
	}
	sema_analysis_run();
	if (compiler.build.docgen)
	{
		compiler_docgen(&compiler.build);
		exit_compiler(COMPILER_SUCCESS_EXIT);
	}
	if (compiler.build.lsp_output)
	{
		eprintf("> ENDLSP-OK\n");
		exit_compiler(COMPILER_SUCCESS_EXIT);
	}
	compiler.stats.sema_time = bench_mark();
	if (compiler.build.collect_stats) stats_collect_after_sema();
	Module **modules = compiler.context.module_list;
	int module_count = vec_size(modules);
	if (module_count > MAX_MODULES)
	{
		error_exit("Too many modules.");
	}
	if (module_count < 1 && !compiler.build.object_files && !compiler.build.llvm_ir_files)
	{
		error_exit("No module to compile.");
	}
	if (compiler.build.output_headers)
	{
		if (compiler.build.header_file_dir)
		{
			create_output_dir(compiler.build.header_file_dir);
		}
		header_gen(modules, module_count);
	}

	if (compiler.build.check_only)
	{
		free_arenas();
		compiler_print_stats();
		return;
	}

	void **gen_contexts;
	bool (*task)(void *);

	if ((compiler.build.emit_llvm || compiler.build.test_output || compiler.build.lsp_output))
	{
		create_output_dir(compiler.build.ir_file_dir);
	}
	if (compiler.build.emit_asm)
	{
		create_output_dir(compiler.build.asm_file_dir);
	}
	if (compiler.build.emit_object_files)
	{
		create_output_dir(compiler.build.object_file_dir);
	}
	if (compiler.build.type == TARGET_TYPE_EXECUTABLE && !compiler.context.main && !compiler.build.no_entry)
	{
		error_exit("The 'main' function for the executable could not be found, did you forget to add it?\n\n"
				   "- If you're using an alternative entry point you can suppress this message using '--no-entry'.\n"
				   "- If you want to build a library, use 'static-lib' or 'dynamic-lib'.\n"
				   "- If you just want to output object files for later linking, use 'compile-only'.");
	}

	if (compiler.build.type == TARGET_TYPE_STATIC_LIB)
	{
		compiler.build.single_module = SINGLE_MODULE_ON;
	}
	if (compiler.build.emit_asm)
	{
		scratch_buffer_clear();
		scratch_buffer_append(compiler.build.asm_file_dir);
		dir_make_recursive(scratch_buffer_to_string());
	}
	if (compiler.build.emit_object_files)
	{
		scratch_buffer_clear();
		scratch_buffer_append(compiler.build.object_file_dir);
		dir_make_recursive(scratch_buffer_to_string());
	}
	switch (compiler.build.backend)
	{
		case BACKEND_C:
			gen_contexts = c_gen(modules, module_count);
			task = &thread_compile_task_c;
			break;
		case BACKEND_LLVM:
#if LLVM_AVAILABLE
			llvm_setup();
			gen_contexts = llvm_gen(modules, module_count);
			task = &thread_compile_task_llvm;
#else
			error_exit("C3C compiled without LLVM!");
#endif
			break;
		default:
			UNREACHABLE_VOID
	}
	compiler.stats.ir_gen_time = bench_mark();
	const char *output_exe = NULL;
	const char *output_static = NULL;
	const char *output_dynamic = NULL;
	if (!compiler.build.test_output)
	{
		switch (compiler.build.type)
		{
			case TARGET_TYPE_BENCHMARK:
				compiler.build.name = "benchmarkrun";
				compiler.build.output_name = compiler.build.runner_output_name ? compiler.build.runner_output_name : compiler.build.name;
				output_exe = exe_name();
				break;
			case TARGET_TYPE_TEST:
				compiler.build.name = "testrun";
				compiler.build.output_name = compiler.build.runner_output_name ? compiler.build.runner_output_name : compiler.build.name;
				output_exe = exe_name();
				break;
			case TARGET_TYPE_EXECUTABLE:
				ASSERT(compiler.context.main || compiler.build.no_entry);
				output_exe = exe_name();
				break;
			case TARGET_TYPE_STATIC_LIB:
				output_static = static_lib_name();
				break;
			case TARGET_TYPE_DYNAMIC_LIB:
				output_dynamic = dynamic_lib_name();
				break;
			case TARGET_TYPE_OBJECT_FILES:
				if (compiler.obj_output)
				{
					OUTF("Object file '%s' created.\n", compiler.obj_output);
					break;
				}
				if (compiler.build.emit_object_files)
				{
					OUTF("Object files written to '%s'.\n", compiler.build.object_file_dir);
				}
				break;
			case TARGET_TYPE_PREPARE:
				break;
			default:
				UNREACHABLE_VOID
		}
	}
	if (compiler.build.emit_llvm)
	{
		OUTF("LLVM files written to '%s'.\n", compiler.build.ir_file_dir);
	}
	if (compiler.build.emit_asm)
	{
		OUTF("Asm files written to '%s'.\n", compiler.build.asm_file_dir);
	}
	if (compiler.build.backend == BACKEND_C && !compiler.build.emit_object_files)
	{
		const char *c_out_dir = compiler.build.object_file_dir ? compiler.build.object_file_dir : ".";
		OUTF("C files written to '%s'.\n", c_out_dir);
	}
	free_arenas();

	int output_file_count = vec_size(gen_contexts);
	int external_objfile_count = vec_size(compiler.build.object_files);
	int cfiles = vec_size(compiler.build.csources);
	int irfiles = compiler.build.emit_object_files ? vec_size(compiler.build.llvm_ir_files) : 0;
	int cfiles_library = 0;
	FOREACH(LibraryTarget *, lib, compiler.build.ccompiling_libraries)
	{
		cfiles_library += vec_size(lib->csources);
	}
	int total_output = output_file_count + cfiles + irfiles + cfiles_library + external_objfile_count;

	if (total_output > MAX_OUTPUT_FILES)
	{
		error_exit("Too many output files.");
	}
	if (!total_output)
	{
		if (output_exe)
		{
			error_exit("No output files were generated. This may happen if the program is not "
					   "linked with anything and all the code is optimized away.");
		}
		error_exit("No output files were generated. This may happen if there were no exported functions "
				   "and all the other code was optimized away.");
	}

	int task_total = output_file_count + cfiles + irfiles + cfiles_library;
	CompileData *compile_data = ccalloc(sizeof(CompileData), task_total);
	const char **obj_files = cmalloc(sizeof(char*) * total_output);

	Task **tasks = NULL;
	int data_idx = 0;

	const char *default_cc = (cfiles || cfiles_library) ? find_c_compiler() : NULL;
	if (default_cc && !file_executable_in_path(default_cc))
	{
		error_exit("C compiler '%s' was not found.", default_cc);
	}

	for (int i = 0; i < output_file_count; i++)
	{
		compile_data[data_idx] = (CompileData){ .context = gen_contexts[i] };
		Task *t = compile_data_task(&compile_data[data_idx], task);
		if (compiler.build.backend == BACKEND_C) t->cost = c_codegen_cost(gen_contexts[i]);
		vec_add(tasks, t);
		data_idx++;
	}

	const char **filenames = NULL;
	FOREACH(LibraryTarget *, lib, compiler.build.ccompiling_libraries)
	{
		const char *lib_cc = lib->cc ? lib->cc : default_cc;
		if (lib->cc && !file_executable_in_path(lib->cc))
		{
			error_exit("Library '%s' specifies C compiler '%s' which was not found.", lib->parent->provides, lib->cc);
		}
		FOREACH(const char *, lib_src, lib->csources)
		{
			compile_data[data_idx] = (CompileData){
				.c_file        = lib_src,
				.cc            = lib_cc,
				.cflags        = c_source_cflags(lib_cc, lib->cflags),
				.cinclude_dirs = lib->cinclude_dirs,
				.output_subdir = lib->parent->provides,
				.c_file_out    = compiler_add_unique_c_file(&filenames, lib_src),
			};
			vec_add(tasks, compile_data_task(&compile_data[data_idx], &thread_compile_c_source));
			data_idx++;
		}
	}

	FOREACH(const char *, c_src, compiler.build.csources)
	{
		compile_data[data_idx] = (CompileData){
			.c_file        = c_src,
			.cc            = default_cc,
			.cflags        = c_source_cflags(default_cc, compiler.build.cflags),
			.cinclude_dirs = compiler.build.cinclude_dirs,
			.output_subdir = "tmp_c_compile",
			.c_file_out    = compiler_add_unique_c_file(&filenames, c_src),
		};
		vec_add(tasks, compile_data_task(&compile_data[data_idx], &thread_compile_c_source));
		data_idx++;
	}

#if LLVM_AVAILABLE
	if (irfiles)
	{
		const char *ir_dir = file_append_path(compiler.build.object_file_dir, "tmp_ir_compile");
		create_output_dir(ir_dir);
		FOREACH_IDX(i, const char *, ir_src, compiler.build.llvm_ir_files)
		{
			char *filename = NULL;
			if (!file_namesplit(ir_src, &filename, NULL)) error_exit("Cannot compile '%s'", ir_src);
			// The index keeps the objects of files with the same name apart.
			const char *object_name = file_append_path(ir_dir, str_printf("%d_%s%s", i, filename, get_object_extension()));
			compile_data[data_idx] = (CompileData){ .context = llvm_load_ir_file(ir_src, object_name) };
			vec_add(tasks, compile_data_task(&compile_data[data_idx], &thread_compile_task_llvm_ir));
			data_idx++;
		}
	}
#endif

	output_file_count = task_total;

#if USE_PTHREAD
	INFO_LOG("Will use %d thread(s).\n", compiler.build.build_threads);
#endif
	int task_count = vec_size(tasks);
	if (task_count > 0)
	{
		int threads = (int)(compiler.build.build_threads > task_count ? task_count : compiler.build.build_threads);
		if (!taskqueue_run(threads, tasks))
		{
			exit_compiler(EXIT_FAILURE);
		}
		compiler.stats.codegen_threads = threads;
		compiler.stats.codegen_tasks = task_count;
		for (int i = 0; i < task_count; i++) compiler.stats.codegen_thread_time += compile_data[i].time;
	}
	if (compiler.build.print_output)
	{
		puts("# output-files-begin");
	}
	int index = 0;
	for (int i = output_file_count; i > 0; i--)
	{
		const char *name = compile_data[i - 1].object_name;
		if (!name) continue;
		obj_files[index++] = name;
		if (compiler.build.print_output)
		{
			puts(name);
		}
	}
	if (compiler.build.print_output)
	{
		puts("# output-files-end");
	}

	for (int i = 0; i < external_objfile_count; i++)
	{
		obj_files[index++] = compiler.build.object_files[i];
	}
	output_file_count = index;
	int objfile_delete_count = index - external_objfile_count;
	free(compile_data);
	compiler.stats.codegen_time = bench_mark();
	if (compiler.build.collect_stats)
	{
		stats_collect_object_size(obj_files, objfile_delete_count);
#if LLVM_AVAILABLE
		if (compiler.build.backend == BACKEND_LLVM) llvm_collect_module_times();
#endif
	}

	if ((output_static || output_dynamic || output_exe) && !output_file_count)
	{
		if (!compiler.build.object_files)
		{
			error_exit("Compilation could not complete due to --no-obj, please try removing it.");
		}
		error_exit("Compilation produced no object files, maybe there was no code?");
	}

	bool should_delete_object_files = true;

	// No output if we have some "emitted only"
	if (vec_size(compiler.build.emit_only)) output_exe = output_static = output_dynamic = NULL;

	if (output_exe) output_exe = expand_and_create_build_output_path(output_exe);
	if (output_static) output_static = expand_and_create_build_output_path(output_static);
	if (output_dynamic) output_dynamic = expand_and_create_build_output_path(output_dynamic);

	if (compiler.context.dep_context)
	{
		const char *linked = output_exe ? output_exe : (output_static ? output_static : output_dynamic);
		dep_file_write(compiler.context.dep_context, linked, obj_files, objfile_delete_count);
	}

	if (output_exe)
	{
		should_delete_object_files = false;
		if (compiler_link_exe(output_exe, obj_files, output_file_count))
		{
			compiler_print_stats();
			delete_object_files(obj_files, objfile_delete_count);
			if (compiler.build.run_after_compile)
			{
				DEBUG_LOG("Will run");
				compiler_run_after_compile(output_exe);
			}
		}
		else
		{
			compiler_print_stats();
		}
		// Note that cleanup doesn't happen on failure to link.
	}
	else if (output_static)
	{
		if (!static_lib_linker(output_static, obj_files, output_file_count))
		{
			delete_object_files(obj_files, objfile_delete_count);
			error_exit("Failed to produce static library '%s'.", output_static);
		}
		compiler.stats.link_time = bench_mark();
		compiler_print_stats();
		OUTF("Static library '%s' created.\n", output_static);
	}
	else if (output_dynamic)
	{
		if (!dynamic_lib_linker(output_dynamic, obj_files, output_file_count))
		{
			delete_object_files(obj_files, objfile_delete_count);
			error_exit("Failed to produce dynamic library '%s'.", output_dynamic);
		}
		OUTF("Dynamic library '%s' created.\n", output_dynamic);
		compiler.stats.link_time = bench_mark();
		compiler_print_stats();
	}
	else
	{
		should_delete_object_files = false;
		compiler_print_stats();
	}
	if (should_delete_object_files) delete_object_files(obj_files, objfile_delete_count);
	free(obj_files);
}
INLINE void expand_csources(const char *base_dir, const char **source_dirs, const char ***sources_ref)
{
	if (source_dirs)
	{
		static const char* c_suffix_list[3] = { ".c", ".m" };
		*sources_ref = target_expand_source_names(base_dir, source_dirs, c_suffix_list, NULL, NULL, 2, false);
	}
}

INLINE void expand_cinclude_dirs(const char *base_dir, const char **include_dirs, const char ***include_dirs_ref)
{
	const char **expanded_include_dirs = NULL;
	FOREACH(const char *, include_dir, include_dirs)
	{
		vec_add(expanded_include_dirs, file_append_path(base_dir, include_dir));
	}
	*include_dirs_ref = expanded_include_dirs;
}

void compile_target(BuildOptions *options)
{
	init_default_build_target(&compiler.build, options);
	compile();
}

static void clean_obj_files(void)
{
	file_delete_all_files_in_dir_with_suffix(compiler.build.ir_file_dir, ".ll");
	file_delete_all_files_in_dir_with_suffix(compiler.build.asm_file_dir, ".s");
	file_delete_all_files_in_dir_with_suffix(compiler.build.object_file_dir, ".obj");
	file_delete_all_files_in_dir_with_suffix(compiler.build.object_file_dir, ".o");
}

// Build the 'depends-on' targets in order, each by a separate invocation of the compiler.
static void build_dependency_targets(BuildOptions *options)
{
	if (!vec_size(compiler.build.depends_on)) return;
	const char **args = options->dependency_args;
	if (compiler.build.silent) vec_add(args, "-q");
	vec_add(args, "--no-deps");
	vec_add(args, "build");
	FOREACH(const char *, dependency, compiler.build.depends_on)
	{
		OUTF("Building dependency target '%s'.\n", dependency);
		vec_add(args, dependency);
		// The output of the build should come after what has been printed so far.
		fflush(stdout);
		if (run_subprocess(find_executable_file(), args) != 0)
		{
			error_exit("Failed to build the dependency target '%s'.", dependency);
		}
		vec_pop(args);
	}
}

void compile_file_list(BuildOptions *options)
{
	init_build_target(&compiler.build, options);
	build_dependency_targets(options);
	if (compiler.build.type == TARGET_TYPE_PREPARE)
	{
		if (options->command != COMMAND_BUILD)
		{
			error_exit("The target is a 'prepare' target, and only 'build' can be used with it.");
		}
		OUTF("Running prepare target '%s'.\n", options->target_select);
		execute_scripts();
		OUTN("Completed.");
		return;
	}
	compile();
}

static inline void add_builtin_feat(BuiltinFeats feat)
{
	const char *name = builtin_feats[feat];
	ASSERT(name && "Feat was not initialized");
	htable_set(&compiler.context.features, (void *)name, (void *)name);
}

static inline void setup_define(const char *id, Expr *expr)
{
	TokenType token_type = TOKEN_CONST_IDENT;
	id = symtab_add(id, (uint32_t) strlen(id), fnv1a(id, (uint32_t) strlen(id)), &token_type);
	void *previous = htable_set(&compiler.context.compiler_defines, (void*)id, expr);
	if (previous)
	{
		error_exit("Redefined ident %s", id);
	}
}
static void setup_int_define(const char *id, uint64_t i, Type *type)
{
	Type *flat = type_flatten(type);
	ASSERT(type_is_integer(flat));
	Expr *expr = expr_new_const_int(0, flat, i);
	expr->type = type;
	if (expr_const_will_overflow(&expr->const_expr, flat->type_kind))
	{
		error_exit("Integer define %s overflow.", id);
	}
	setup_define(id, expr);
}

static void setup_string_define(const char *id, const char *value)
{
	setup_define(id, expr_new_const_string(0, value));
}

static void setup_bool_define(const char *id, bool value)
{
	setup_define(id, expr_new_const_bool(0, type_bool, value));
}

bool use_ansi(void)
{
	switch (compiler.context.ansi)
	{
		case ANSI_DETECT:
			break;
		case ANSI_OFF:
			return false;
		case ANSI_ON:
			return true;
	}
#if PLATFORM_WINDOWS
	return false;
#else
	return isatty(fileno(stdout));
#endif
}

// The registry: --fetch-url, else "fetch-url" of the project, else the default.
const char *registry_url(BuildOptions *options)
{
	if (options->fetch_url) return options->fetch_url;
	const char *project_url = project_fetch_url();
	return project_url ? project_url : DEFAULT_FETCH_URL;
}

void vendor_fetch(BuildOptions *options)
{
	if (!vec_size(options->vendor_libraries_to_fetch))
	{
		const char *tmp_dir = dir_make_temp_dir();
		if (!tmp_dir) error_exit("Failed to create temp directory");
		const char *tmp_file = file_append_path(tmp_dir, "vendor_list.json");
		const char *error = download_file("https://api.github.com", "/repos/c3lang/vendor/contents/libraries/", tmp_file, false);
		if (error)
		{
			error_exit("Failed to fetch library list: %s", error);
		}

		size_t size;
		char *json_str = file_read_all(tmp_file, &size);
		JsonParser parser;
		json_init_string(&parser, json_str);
		JSONObject *obj = json_parse(&parser);
		if (!obj || obj->type != J_ARRAY)
		{
			error_exit("Failed to parse library list.");
		}

		printf("Available vendor libraries:\n");
		FOREACH(JSONObject *, entry, obj->elements)
		{
			JSONObject *name = json_map_get(entry, "name");
			JSONObject *type = json_map_get(entry, "type");
			if (name && type && str_eq(type->str, "dir"))
			{
				const char *n = name->str;
				if (n[0] == '.') continue;
				if (str_has_suffix(n, ".c3l"))
				{
					printf("  %s\n", str_remove_suffix(n, ".c3l"));
				}
				else
				{
					printf("  %s\n", n);
				}
			}
		}
		return;
	}

	fetch_lib(options, true, options->vendor_libraries_to_fetch);
}



static void scratch_buffer_append_json_array(JSONObject **elements)
{
	FOREACH(JSONObject *, e, elements)
	{
		if (e->type != J_STRING) continue;
		if (scratch_buffer_len()) scratch_buffer_append(", ");
		scratch_buffer_append(e->str);
	}
}

static const char *json_array_as_temp_string(JSONObject **elements)
{
	scratch_buffer_clear();
	scratch_buffer_append_json_array(elements);
	return scratch_buffer_to_string();
}

// Parse a summary entry from /index.json.
static bool parse_library(JSONObject *obj, LibraryOverview *info)
{
	if (!obj || obj->type != J_OBJECT) return false;
	if (!json_get_string_from_key(obj, "library", &info->name)) return false;
	if (!json_get_string_from_key(obj, "description", &info->description)) return false;
	if (!json_get_string_from_key(obj, "latest", &info->latest)) return false;
	if (!json_get_string_from_key(obj, "updated", &info->updated)) return false;
	JSONObject *tags = json_map_get(obj, "tags");
	if (tags && tags->type != J_ARRAY) return false;
	info->tags = tags ? tags->elements : NULL;
	JSONObject *versions = json_map_get(obj, "versions");
	if (versions && versions->type != J_ARRAY) return false;
	info->versions = versions ? versions->elements : NULL;
	return true;
}

static bool library_has_tag(LibraryOverview *info, const char *tag)
{
	if (!info->tags) return false;
	FOREACH(JSONObject *, t, info->tags)
	{
		if (t->type == J_STRING && str_eq(t->str, tag)) return true;
	}
	return false;
}

// Load the "libraries" array of /index.json from the registry at `base`.
static const char *load_registry_index(const char *base, JSONObject **libs_ref)
{
	const char *tmp_dir = dir_make_temp_dir();
	if (!tmp_dir) return "Failed to create temp directory";
	const char *tmp_file = file_append_path(tmp_dir, "index.json");
	const char *error = download_file(base, "/index.json", tmp_file, false);
	if (error) return error;
	size_t size;
	JsonParser parser;
	json_init_string(&parser, file_read_all(tmp_file, &size));
	JSONObject *obj = json_parse(&parser);
	if (!obj || obj->type != J_OBJECT) return "failed to parse the library index";
	JSONObject *libs = json_map_get(obj, "libraries");
	if (!libs || libs->type != J_ARRAY) return "invalid library index (missing 'libraries')";
	*libs_ref = libs;
	return NULL;
}

// Find the "<namespace>/<name>" of the library `name` in the registry at `base`. It must be the only one.
const char *registry_find_library(const char *base, const char *name, const char **id_ref)
{
	JSONObject *libs;
	const char *error = load_registry_index(base, &libs);
	if (error) return str_printf("failed to fetch the library list from '%s': %s", base, error);
	const char **candidates = NULL;
	FOREACH(JSONObject *, entry, libs->elements)
	{
		LibraryOverview info;
		if (!parse_library(entry, &info)) return "malformed library index entry";
		const char *slash = strrchr(info.name, '/');
		if (slash && str_eq(slash + 1, name)) vec_add(candidates, info.name);
	}
	if (!vec_size(candidates)) return str_printf("there is no library '%s' in '%s'", name, base);
	if (vec_size(candidates) > 1)
	{
		scratch_buffer_clear();
		FOREACH_IDX(i, const char *, candidate, candidates)
		{
			if (i) scratch_buffer_append(", ");
			scratch_buffer_append(candidate);
		}
		return str_printf("'%s' is ambiguous in '%s', it could be any of: %s", name, base, scratch_buffer_to_string());
	}
	*id_ref = candidates[0];
	return NULL;
}

void fetch(BuildOptions *options)
{
	fetch_lib(options, false, options->libraries_to_fetch);
}

void fetch_info(BuildOptions *options)
{
	if (!download_available())
	{
		error_exit("The 'fetch-info' command requires libcurl to download libraries.\n"
				   "Please ensure libcurl is installed on your system.");
	}

	const char *name = options->search_name;
	LibraryInfo info;
	const char *error = load_fetch_info(registry_url(options), name, &info);
	if (error) error_exit("Error loading info for '%s' (%s).", name, error);

	printf("Library:     %s\n", info.library);
	printf("Description: %s\n", info.description);
	if (vec_size(info.tags))
	{
		printf("Tags:        %s\n", json_array_as_temp_string(info.tags));
	}
	printf("Latest:      %s\n", info.latest);
	printf("Updated:     %s\n", info.updated);

	if (vec_size(info.versions->members))
	{
		puts("\nVersions:");
		FOREACH_IDX(vi, JSONObject *, v, info.versions->members)
		{
			if (!v || v->type != J_OBJECT) continue;
			printf("  %s\n", info.versions->keys[vi]);
			const char *s;
			if (json_get_string_from_key(v, "description", &s)) printf("    Description: %s\n", s);
			if (json_get_string_from_key(v, "maintainer", &s)) printf("    Maintainer:  %s\n", s);
			if (json_get_string_from_key(v, "repository", &s)) printf("    Repository:  %s\n", s);
			if (json_get_string_from_key(v, "license", &s)) printf("    License:     %s\n", s);
			JSONObject *os_targets = json_map_get(v, "targets");
			if (os_targets && os_targets->type == J_ARRAY && vec_size(os_targets->elements))
			{
				printf("    Targets:     %s\n", json_array_as_temp_string(os_targets->elements));
			}
			JSONObject *sz = json_map_get(v, "size");
			if (sz && sz->type == J_NUMBER) printf("    Size:        %lld bytes\n", (long long)sz->f);
			if (json_get_string_from_key(v, "checksum", &s)) printf("    Checksum:    %s\n", s);
			if (json_get_string_from_key(v, "url", &s)) printf("    URL:         %s\n", s);
			if (json_get_string_from_key(v, "published", &s)) printf("    Published:   %s\n", s);
		}
	}
}

void fetch_list(BuildOptions *options)
{
	if (!download_available())
	{
		error_exit("The 'fetch-list' command requires libcurl to download libraries.\n"
				   "Please ensure libcurl is installed on your system.");
	}
	const char *base = registry_url(options);
	const char *name_filter = options->search_name;
	const char *tag_filter = options->search_tag;
	JSONObject *libs;
	const char *error = load_registry_index(base, &libs);
	if (error) error_exit("Failed to fetch the library list from '%s': %s", base, error);

	// Unfiltered: just the ns/name of every library.
	if (!name_filter && !tag_filter)
	{
		if (!vec_size(libs->elements))
		{
			puts("No libraries available.");
		}
		else
		{
			puts("Available libraries:");
			FOREACH(JSONObject *, entry, libs->elements)
			{
				LibraryOverview info;
				if (!parse_library(entry, &info)) error_exit("Corrupt library index - unreadable entry.");
				printf("  %s\n", info.name);
			}
		}
		return;
	}

	// Filtered: name search shows versions too; tag search is name + description.
	const char *heading = tag_filter
		? str_printf("Libraries tagged '%s':", tag_filter)
		: str_printf("Libraries matching '%s':", name_filter);
	const char *empty = tag_filter
		? str_printf("No libraries tagged '%s'.", tag_filter)
		: str_printf("No libraries matching '%s'.", name_filter);
	int found = 0;
	FOREACH(JSONObject *, entry, libs->elements)
	{
		LibraryOverview info;
		if (!parse_library(entry, &info)) error_exit("Malformed library index entry.");
		if (tag_filter && !library_has_tag(&info, tag_filter)) continue;
		if (name_filter && !str_contains(info.name, name_filter)) continue;
		if (found++ == 0) printf("%s\n\n", heading);
		printf("%s\n", info.name);
		printf("  Description: %s\n", info.description);
		if (name_filter)
		{
			printf("  Latest:      %s\n", info.latest);
			if (info.versions) printf("  Versions:    %s\n", json_array_as_temp_string(info.versions));
			printf("  Updated:     %s\n", info.updated);
		}
		puts("");
	}
	if (!found) puts(empty);
}

void print_syntax(BuildOptions *options)
{
	symtab_init(64 * 1024);

	if (options->print_keywords)
	{
		for (int i = 1; i < TOKEN_LAST; i++)
		{
			const char *name = token_type_to_string((TokenType)i);
			if (name[0] == '$' || (name[0] >= 'a' && name[0] <= 'z'))
			{
				if (name[1] == '$' || name[1] == '\0') continue;
				printf("%s\n", name);
			}
		}
	}
	if (options->print_operators)
	{
		for (int i = 1; i < TOKEN_LAST; i++)
		{
			if (i == TOKEN_DOCS_START || i == TOKEN_DOCS_END) continue;
			const char *name = token_type_to_string((TokenType)i);
			char first_char = name[0];
			if (first_char == '$' || first_char == '@' || first_char == '_' || first_char == '#'
				|| (first_char >= 'a' && first_char <= 'z')
				|| (first_char >= 'A' && first_char <= 'Z'))
			{
				continue;
			}
			printf("%s\n", name);
		}
	}
	if (options->print_attributes)
	{
		for (int i = 0; i < NUMBER_OF_ATTRIBUTES; i++)
		{
			printf("%s\n", attribute_list[i]);
		}
	}
	if (options->print_builtins)
	{
		for (int i = 0; i < NUMBER_OF_BUILTINS; i++)
		{
			printf("$$%s\n", builtin_list[i]);
		}
		for (int i = 0; i < NUMBER_OF_BUILTIN_DEFINES; i++)
		{
			printf("$$%s\n", builtin_defines[i]);
		}
	}
	if (options->print_type_properties)
	{
		for (int i = 0; i < NUMBER_OF_TYPE_PROPERTIES; i++)
		{
			printf("%s\n", type_property_list[i]);
		}
	}
	if (options->print_project_properties)
	{
		puts("Project properties");
		puts("------------------");
		for (int i = 0; i < project_default_keys_count; i++)
		{
			printf("%-*s%s\n", 35, project_default_keys[i][0], project_default_keys[i][1]);
		}
		puts("");
		puts("Target properties");
		puts("-----------------");
		for (int i = 0; i < project_target_keys_count; i++)
		{
			printf("%-*s%s\n", 35, project_target_keys[i][0], project_target_keys[i][1]);
		}
		puts("");
	}
	if (options->print_manifest_properties)
	{
		puts("Manifest properties");
		puts("------------------");
		for (int i = 0; i < manifest_default_keys_count; i++)
		{
			printf("%-*s%s\n", 35, manifest_default_keys[i][0], manifest_default_keys[i][1]);
		}
		puts("");
		puts("Target properties");
		puts("-----------------");
		for (int i = 0; i < manifest_target_keys_count; i++)
		{
			printf("%-*s%s\n", 35, manifest_target_keys[i][0], manifest_target_keys[i][1]);
		}
		puts("");
	}
	if (options->print_precedence)
	{
		puts("precedence     | operators");
		puts("---------------+----------");
		puts(" 1. Call       | . () [] postfix ++/-- postfix ! !! ~");
		puts(" 2. Unary      | ! - + ~ * & prefix !! ++/-- (cast)");
		puts(" 3. Mult       | * / %");
		puts(" 4. Shift      | << >>");
		puts(" 5. Bitwise    | ^ | &");
		puts(" 6. Or-else    | ?: ??");
		puts(" 7. Additive   | + - +++");
		puts(" 8. Relational | < > <= >= == !=");
		puts(" 9. And        | && &&&");
		puts("10. Or         | || |||");
		puts("11. Ternary    | ? ???");
		puts("12. Assign     | = *= /= %= -= += |= &= ^= <<= >>= +++=");
	}
	if (options->print_x86cpu_options) print_x86cpu_options();
	if (options->print_x86cpu_features != X86CPU_DEFAULT) print_x86cpu_option(options->print_x86cpu_features);

}

static int jump_buffer_size(void)
{
	switch (compiler.build.arch_os_target)
	{
		case ARCH_OS_TARGET_DEFAULT:
			return 512;
		case ELF_RISCV32:
		case LINUX_RISCV32:
			// Godbolt test
			return 76;
		case ELF_ARM:
			// Newlib: _JBLEN is 20 long longs, or 25 with pointer authentication.
			return 50;
		case ELF_XTENSA:
			// Godbolt 68 => 17 with 32 bit pointers
			return 17;
		case ELF_AVR:
			// Extracted from avr-libc
			return 12;
		case ELF_RISCV64:
		case LINUX_RISCV64:
			// Godbolt test
			return 43;
		case IOS_X64_SIM:
		case MACOS_X64:
			return 19; // Actually 18.5
		case WINDOWS_X64: // 16 on x32
		case MINGW_X64:
			// Godbolt test
			return 32;
		case ELF_X64:
		case LINUX_X64:
		case ANDROID_X86_64:
			// Godbolt test
			return 25;
		case FREEBSD_X64:
		case NETBSD_AARCH64:
		case NETBSD_X64:
		case OPENBSD_X64:
			REMINDER("Guessing setjmp for platform.");
			return 32;
		case ANDROID_ARM:
			// _JBLEN in Bionic's setjmp.h
			return 64;
		case ANDROID_AARCH64:
		case LINUX_AARCH64:
		case ELF_AARCH64:
			return 39;
		case WINDOWS_AARCH64:
			// Based on Godbolt
			return 24;
		case IOS_AARCH64:
		case IOS_AARCH64_SIM:
		case MACOS_AARCH64:
			// Based on macOS headers
			return 25;
		case LINUX_X86:
		case MCU_X86:
		case NETBSD_X86:
		case OPENBSD_X86:
		case ELF_X86:
		case FREEBSD_X86:
			// Early GCC
			return 39;
		case WASM32:
		case EMSCRIPTEN_WASM32:
			REMINDER("WASM setjmp size depends on the linked libc. Padded to 156+ bytes to safely cover Emscripten and WASI.");
			// 39 * 4 bytes = 156 bytes
			return 39;
		case WASM64:
			REMINDER("WASM setjmp size depends on the linked libc. Padded to 156+ bytes to safely cover Emscripten and WASI.");
			// 20 * 8 bytes = 160 bytes
			return 20;
	}
	UNREACHABLE
}

void setup_exec_paths(const char **old_dir_ref, const char **script_dir_ref, const char **exec_dir_ref)
{
	getcwd(compiler.old_path, PATH_MAX);
	*old_dir_ref = compiler.old_path;
	*exec_dir_ref = *script_dir_ref = compiler.old_path;
	if (compiler.build.script_dir)
	{
		if (!dir_change(compiler.build.script_dir)) error_exit("Failed to open script dir '%s'", compiler.build.script_dir);
		getcwd(compiler.script_path, PATH_MAX);
		*exec_dir_ref = *script_dir_ref = compiler.script_path;
		dir_change(compiler.old_path);
	}
	if (compiler.build.exec_dir)
	{
		if (!dir_change(compiler.build.exec_dir)) error_exit("Failed to open exec dir '%s'", compiler.build.exec_dir);
		getcwd(compiler.exec_path, PATH_MAX);
		*exec_dir_ref = compiler.exec_path;
	}
}

static void set_env_var(const char *name, const char *value)
{
#if PLATFORM_WINDOWS
	// An empty value removes the variable.
	_putenv_s(name, value ? value : "");
#else
	if (!value)
	{
		unsetenv(name);
		return;
	}
	setenv(name, value, 1);
#endif
}

void execute_scripts(void)
{
	if (!vec_size(compiler.build.exec)) return;
	if (compiler.build.trust_level < TRUST_FULL)
	{
		error_exit("This target has 'exec' directives, to run it trust level must be set to '--trust=full'.");
	}
	const char *script_dir;
	const char *exec_dir;
	const char *old_dir;
	setup_exec_paths(&old_dir, &script_dir, &exec_dir);
	bool same_exec_as_script = str_eq(exec_dir, script_dir);

	// Patch our env values
	const char **env_names = NULL;
	const char **env_old_values = NULL;
	FOREACH(const char *, env, compiler.build.env)
	{
		const char *eq = strchr(env, '=');
		const char *name = str_copy(env, eq - env);
		const char *old_value = getenv(name);
		vec_add(env_names, name);
		vec_add(env_old_values, old_value ? str_dup(old_value) : NULL);
		set_env_var(name, eq + 1);
	}

	double start = bench_mark();
	FOREACH(const char *, exec, compiler.build.exec)
	{
		StringSlice execs = slice_from_string(exec);
		StringSlice call = slice_next_token(&execs, ' ');
		File *script;
		if (call.len < 3 || call.ptr[call.len - 3] != '.' || call.ptr[call.len - 2] != 'c' ||
			call.ptr[call.len - 1] != '3')
		{
			dir_change(exec_dir);
			char *res = execute_cmd(exec, false, NULL, 0);
			if (compiler.build.silent) continue;
			script = source_file_text_load(exec, res);
			goto PRINT_SCRIPT;
		}
		scratch_buffer_clear();
		if (!same_exec_as_script)
		{
			scratch_buffer_append(script_dir);
			scratch_buffer_append("/");
		}
		scratch_buffer_append_len(call.ptr, call.len);
		dir_change(exec_dir);
		script = compile_and_invoke(scratch_buffer_copy(), execs.len ? execs.ptr : "", NULL, 2048);
PRINT_SCRIPT:;
		size_t out_len = script->content_len;
		const char *out = script->contents;
		if (!compiler.build.silent && script->content_len > 0)
		{
			printf("%.*s\n", (int)out_len, out);
		}
	}
	dir_change(compiler.old_path);

	// Restore the env values in reverse order
	// in case we have ABC=1, ABC=2 because otherwise
	// setting it back would give ABC=1 as the final value.
	for (int i = vec_size(env_names) - 1; i >= 0; i--)
	{
		set_env_var(env_names[i], env_old_values[i]);
	}

	compiler.script_time += bench_mark() - start;
}

static void check_address_sanitizer_options(BuildTarget *target)
{
	if (target->feature.sanitize_memory || target->feature.sanitize_thread)
	{
		error_exit("Address sanitizer cannot be used together with memory or thread sanitizer.");
	}
	switch (target->arch_os_target)
	{
		case WINDOWS_X64:
		{
			WinCrtLinking crt_linking = target->win.crt_linking;
			if (crt_linking == WIN_CRT_DEFAULT)
			{
				// Default to dynamic, as static ASan is removed in LLVM 21+ for Windows
				target->win.crt_linking = WIN_CRT_DYNAMIC;
				crt_linking = WIN_CRT_DYNAMIC;
			}
			else if (crt_linking == WIN_CRT_STATIC)
			{
				error_exit("Address sanitizer on Windows no longer supports static CRT linking (`--wincrt=static`). Please use `dynamic`.");
			}

			if (crt_linking == WIN_CRT_STATIC_DEBUG || crt_linking == WIN_CRT_DYNAMIC_DEBUG)
			{
				// We currently don't have ASan runtime libraries linked against debug CRT.
				error_exit("Address sanitizer cannot be used when using `static-debug` or `dynamic-debug` for `wincrt`. Please use `static` or `dynamic` instead.");
			}

			WARNING("Using address sanitizer on Windows requires the sanitizer option `detect_odr_violation=0`, either set by returning it from `__asan_default_options`, or via an environment variable `ASAN_OPTIONS=detect_odr_violation=0`");
			break;
		}
		case LINUX_X86:
		case LINUX_X64:
		case MACOS_AARCH64:
		case MACOS_X64:
		case FREEBSD_X86:
		case FREEBSD_X64:
		case NETBSD_X86:
		case NETBSD_X64:
			break;
		default:
			error_exit("Address sanitizer is only supported on Linux, FreeBSD, NetBSD, Darwin and Windows.");
	}
}

static void check_memory_sanitizer_options(BuildTarget *target)
{
	if (target->feature.sanitize_thread)
	{
		error_exit("Memory sanitizer cannot be used together thread sanitizer.");
	}
	switch (target->arch_os_target)
	{
		case LINUX_AARCH64:
		case LINUX_X86:
		case LINUX_X64:
		case FREEBSD_X86:
		case FREEBSD_X64:
		case NETBSD_X86:
		case NETBSD_X64:
			break;
		default:
			error_exit("Memory sanitizer is only supported on Linux, FreeBSD and NetBSD.");
	}
	if (target->reloc_model != RELOC_BIG_PIE)
	{
		error_exit("Memory sanitizer requires `PIE` relocation model.");
	}
}

static void check_thread_sanitizer_options(BuildTarget *target)
{
	switch (target->arch_os_target)
	{
		case LINUX_AARCH64:
		case LINUX_X64:
		case MACOS_AARCH64:
		case MACOS_X64:
		case FREEBSD_X64:
		case NETBSD_X64:
			break;
		default:
			error_exit("Thread sanitizer is only supported on 64-bit Linux, NetBSD, FreeBSD and Darwin.");
	}
}
static void check_sanitizer_options(BuildTarget *target)
{
	if (target->feature.sanitize_address) check_address_sanitizer_options(target);
	if (target->feature.sanitize_memory) check_memory_sanitizer_options(target);
	if (target->feature.sanitize_thread) check_thread_sanitizer_options(target);

	if (target->type == TARGET_TYPE_BENCHMARK)
	{
		if (target->feature.sanitize_address)
		{
			WARNING("Running benchmarks with address sanitizer enabled!");
		}
		else if (target->feature.sanitize_thread)
		{
			WARNING("Running benchmarks with thread sanitizer enabled!");
		}
		else if (target->feature.sanitize_memory)
		{
			WARNING("Running benchmarks with memory sanitizer enabled!");
		}
	}

}

static const char *compiler_date_to_iso(void)
{
	const char *comp_date = __DATE__;
	static char iso[11] = "2000-01-01";
	iso[2] = comp_date[9];
	iso[3] = comp_date[10];
	int month;
	switch (comp_date[0])
	{
		case 'O':
			month = 10;
			break;
		case 'D':
			month = 12;
			break;
		case 'N':
			month = 11;
			break;
		case 'J':
			if (comp_date[1] == 'a')
			{
				month = 1;
				break;
			}
			if (comp_date[2] == 'n')
			{
				month = 6;
				break;
			}
			month = 7;
			break;
		case 'F':
			month = 2;
			break;
		case 'A':
			month = comp_date[2] == 'p' ? 4 : 8;
			break;
		case 'M':
			month = comp_date[2] == 'r' ? 3 : 5;
			break;
		case 'S':
			month = 9;
			break;
		default:
			UNREACHABLE
	}
	iso[5] = (char)(month / 10 + '0');
	iso[6] = (char)(month % 10 + '0');
	iso[8] = (char)(comp_date[4] == ' ' ? '0' : comp_date[4]);
	iso[9] = comp_date[5];
	return iso;
}

static BoolErr feature_def_eval_expr(Expr *expr)
{
	switch (expr->expr_kind)
	{
		case EXPR_CONST:
			if (expr->const_expr.const_kind != CONST_BOOL) break;
			RETURN_PRINT_ERROR_AT(BOOL_ERR, expr, "A derived feature may only refer to other features.");
		case EXPR_UNARY:
			if (expr->unary_expr.operator != UNARYOP_NOT) break;
			return bool_err_negate(feature_def_eval_expr(expr->unary_expr.expr));
		case EXPR_BINARY:
		{
			BinaryOp op = expr->binary_expr.operator;
			if (op != BINARYOP_BIT_AND && op != BINARYOP_BIT_OR) break;
			BoolErr left = feature_def_eval_expr(exprptr(expr->binary_expr.left));
			if (left == BOOL_ERR) return BOOL_ERR;
			BoolErr right = feature_def_eval_expr(exprptr(expr->binary_expr.right));
			if (right == BOOL_ERR) return BOOL_ERR;
			if (op == BINARYOP_BIT_AND) return (BoolErr)(left == BOOL_TRUE && right == BOOL_TRUE);
			return (BoolErr)(left == BOOL_TRUE || right == BOOL_TRUE);
		}
		case EXPR_UNRESOLVED_IDENTIFIER:
		{
			if (!expr->unresolved_ident_expr.is_const || expr->unresolved_ident_expr.path) break;
			const char *name = expr->unresolved_ident_expr.ident;
			Decl *dep = htable_get(&compiler.context.feature_def_table, (void *)name);
			if (!dep)
			{
				RETURN_PRINT_ERROR_AT(BOOL_ERR, expr, "'%s' is not a defined feature.", name);
			}
			if (compiler.context.dep_context) dep_use(compiler.context.dep_context, dep);
			if (dep != feature_builtin_decl && !feature_def_resolve(dep)) return BOOL_ERR;
			return htable_get(&compiler.context.features, (void *)name) ? BOOL_TRUE : BOOL_FALSE;
		}
		default:
			break;
	}
	RETURN_PRINT_ERROR_AT(BOOL_ERR, expr, "Only feature names, '!', '&', '|' and '( )' are allowed in a derived feature.");
}

static bool feature_def_resolve(Decl *decl)
{
	if (!decl_ok(decl)) return false;
	switch (decl->resolve_status)
	{
		case RESOLVE_DONE:
			return true;
		case RESOLVE_RUNNING:
			decl_poison(decl);
			RETURN_PRINT_ERROR_AT(false, decl, "The default of feature '%s' depends on itself.", decl->name);
		default:
			break;
	}
	decl->resolve_status = RESOLVE_RUNNING;
	Expr *expr = decl->var.init_expr;
	DepContext *dep_context = compiler.context.dep_context;
	DependenceNode *previous_user = dep_context ? dep_begin(dep_context, dep_add_decl(dep_context, decl)) : NULL;
	BoolErr value = expr ? feature_def_eval_expr(expr) : BOOL_FALSE;
	if (dep_context) dep_end(dep_context, previous_user);
	if (value == BOOL_ERR) return decl_poison(decl);
	decl->resolve_status = RESOLVE_DONE;
	if (value != BOOL_TRUE) return true;
	FOREACH(const char *, removed, compiler.build.removed_feature_list)
	{
		if (str_eq(removed, decl->name)) return true;
	}
	htable_set(&compiler.context.features, (void *)decl->name, (void *)decl->name);
	return true;
}

static bool resolve_feature_defs(void)
{
	bool success = true;
	FOREACH(Decl *, decl, compiler.context.feature_defs)
	{
		const char *name = decl->name;
		Decl *prev = htable_get(&compiler.context.feature_def_table, (void *)name);
		if (!prev)
		{
			htable_set(&compiler.context.feature_def_table, (void *)name, decl);
			continue;
		}
		if (prev == feature_builtin_decl)
		{
			PRINT_ERROR_AT(decl, "'%s' is a built-in feature and cannot be redeclared.", name);
			goto NEXT_FAIL;
		}
		if (prev->var.init_expr || decl->var.init_expr)
		{
			PRINT_ERROR_AT(decl, "'%s' was already declared, and derived $featdefs may only be declared once.", name);
			sema_note_prev_at(prev->loc, "The previous declaration was here.");
			goto NEXT_FAIL;
		}
		continue;
	NEXT_FAIL:;
		success = false;
	}
	if (!success) return false;
	FOREACH(Decl *, decl, compiler.context.feature_defs)
	{
		if (!feature_def_resolve(decl)) success = false;
	}
	if (!success) return false;
	FOREACH(const char *, removed, compiler.build.removed_feature_list)
	{
		Decl *decl = htable_get(&compiler.context.feature_def_table, (void *)symtab_preset(removed, TOKEN_CONST_IDENT));
		if (decl == feature_builtin_decl)
		{
			error_exit("'%s' is a built-in feature and cannot be removed with '-U'.", removed);
			continue;
		}
		if (!decl || !decl->var.init_expr) continue;
		PRINT_ERROR_AT(decl, "'%s' is a derived feature (declared with '=') and cannot be removed with '-U'.", decl->name);
		success = false;
	}
	FOREACH(const char *, feature_flag, compiler.build.feature_list)
	{
		const char *name = symtab_preset(feature_flag, TOKEN_CONST_IDENT);
		Decl *decl = htable_get(&compiler.context.feature_def_table, (void *)name);
		if (decl)
		{
			if (decl == feature_builtin_decl)
			{
				error_exit("'%s' is a compiler builtin feature and cannot be set with '-D' or added as a project 'feature'", name);
			}
			if (decl->var.init_expr)
			{
				PRINT_ERROR_AT(decl, "'%s' is a derived feature (declared with '=') and cannot be set with '-D' or added as a project 'feature'.", name);
				success = false;
			}
			continue;
		}
		switch (compiler.build.warnings.unknown_feature)
		{
			case WARNING_WARN:
				printf("Warning: an unknown feature '%s' was defined.\n", name);
				break;
			case WARNING_ERROR:
				error_exit("Error: an unknown feature '%s' was defined.\n", name);
			default:
				break;
		}
	}
	return success;
}


INLINE void update_feature_flags(void)
{
	for (int i = 0; i < NUMBER_OF_BUILTIN_FEATURES; i++)
	{
		htable_set(&compiler.context.feature_def_table, (void *)builtin_feats[i], feature_builtin_decl);
	}

	FOREACH(const char *, feature_flag, compiler.build.feature_list)
	{
		feature_flag = symtab_preset(feature_flag, TOKEN_CONST_IDENT);
		htable_set(&compiler.context.features, (void *) feature_flag, (void *) feature_flag);
	}

	if (link_libc()) add_builtin_feat(BF_LIBC);
	if (custom_libc()) add_builtin_feat(BF_CUSTOM_LIBC);
	bool no_libc = !link_libc() && !custom_libc();
	if (no_libc)
	{
		add_builtin_feat(BF_NO_LIBC); add_builtin_feat(BF_FREESTANDING);
		switch (compiler.platform.os)
		{
			case OS_TYPE_WIN32:  add_builtin_feat(BF_FREESTANDING_PE32); break;
			case OS_TYPE_MACOSX: add_builtin_feat(BF_FREESTANDING_MACHO); break;
			default:
				if (compiler.platform.arch == ARCH_TYPE_WASM32 || compiler.platform.arch == ARCH_TYPE_WASM64)
				{
					add_builtin_feat(BF_FREESTANDING_WASM);
				}
				else
				{
					add_builtin_feat(BF_FREESTANDING_ELF);
				}
				break;
		}
	}
	if (compiler.platform.big_endian) add_builtin_feat(BF_BIG_ENDIAN);
	if (!compiler.platform.big_endian) add_builtin_feat(BF_LITTLE_ENDIAN);
	if (safe_mode_enabled()) add_builtin_feat(BF_SAFE_MODE);
	if (compiler.build.debug_info == DEBUG_INFO_FULL) add_builtin_feat(BF_DEBUG_SYMBOLS);
	if (compiler.build.show_backtrace != SHOW_BACKTRACE_OFF) add_builtin_feat(BF_BACKTRACE);
	if (compiler.build.build_benchmark) add_builtin_feat(BF_BENCHMARKING);
	if (compiler.build.build_test) add_builtin_feat(BF_TESTING);
	switch (compiler.platform.width_register)
	{
		case 8: add_builtin_feat(BF_ARCH_8_BIT); break;
		case 16: add_builtin_feat(BF_ARCH_16_BIT); break;
		case 32: add_builtin_feat(BF_ARCH_32_BIT); break;
		case 64: add_builtin_feat(BF_ARCH_64_BIT); break;
		case 128: add_builtin_feat(BF_ARCH_128_BIT); break;
		default: UNREACHABLE_VOID;
	}

	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_ARM:        add_builtin_feat(BF_ARM); break;
		case ARCH_TYPE_ARMB:       add_builtin_feat(BF_ARMB); break;
		case ARCH_TYPE_AARCH64:    add_builtin_feat(BF_AARCH64); break;
		case ARCH_TYPE_RISCV32:    add_builtin_feat(BF_RISCV32); break;
		case ARCH_TYPE_RISCV64:    add_builtin_feat(BF_RISCV64); break;
		case ARCH_TYPE_X86:        add_builtin_feat(BF_X86); break;
		case ARCH_TYPE_X86_64:     add_builtin_feat(BF_X86_64); break;
		case ARCH_TYPE_WASM32:     add_builtin_feat(BF_WASM); add_builtin_feat(BF_WASM32); break;
		case ARCH_TYPE_WASM64:     add_builtin_feat(BF_WASM); add_builtin_feat(BF_WASM64); break;
		case ARCH_TYPE_XTENSA:     add_builtin_feat(BF_XTENSA); break;
		case ARCH_TYPE_AARCH64_BE:
		case ARCH_TYPE_AARCH64_32:
		case ARCH_TYPE_ARC:
		case ARCH_TYPE_AVR:
		case ARCH_TYPE_BPFEL:
		case ARCH_TYPE_BPFEB:
		case ARCH_TYPE_HEXAGON:
		case ARCH_TYPE_MIPS:
		case ARCH_TYPE_MIPSEL:
		case ARCH_TYPE_MIPS64:
		case ARCH_TYPE_MIPS64EL:
		case ARCH_TYPE_MSP430:
		case ARCH_TYPE_PPC:
		case ARCH_TYPE_PPC64:
		case ARCH_TYPE_PPC64LE:
		case ARCH_TYPE_R600:
		case ARCH_TYPE_AMDGCN:
		case ARCH_TYPE_SPARC:
		case ARCH_TYPE_SPARCV9:
		case ARCH_TYPE_SPARCEL:
		case ARCH_TYPE_SYSTEMZ:
		case ARCH_TYPE_TCE:
		case ARCH_TYPE_TCELE:
		case ARCH_TYPE_THUMB:
		case ARCH_TYPE_THUMBEB:
		case ARCH_TYPE_XCORE:
		case ARCH_TYPE_NVPTX:
		case ARCH_TYPE_NVPTX64:
		case ARCH_TYPE_LE32:
		case ARCH_TYPE_LE64:
		case ARCH_TYPE_AMDIL:
		case ARCH_TYPE_AMDIL64:
		case ARCH_TYPE_HSAIL:
		case ARCH_TYPE_HSAIL64:
		case ARCH_TYPE_SPIR:
		case ARCH_TYPE_SPIR64:
		case ARCH_TYPE_KALIMBA:
		case ARCH_TYPE_SHAVE:
		case ARCH_TYPE_LANAI:
		case ARCH_TYPE_RSCRIPT32:
		case ARCH_TYPE_RSCRIPT64:
		case ARCH_TYPE_UNKNOWN:
			break;
	}
	if (link_libc())
	{
		switch (compiler.platform.os)
		{
			case OS_TYPE_UNKNOWN:
			case OS_TYPE_NONE:
			case OS_TYPE_ANANAS:
			case OS_TYPE_CLOUD_ABI:
			case OS_TYPE_DRAGON_FLY:
			case OS_TYPE_FUCHSIA:
			case OS_TYPE_KFREEBSD:
			case OS_TYPE_PS3:
			case OS_TYPE_HAIKU:
			case OS_TYPE_MINIX:
			case OS_TYPE_RTEMS:
			case OS_TYPE_NACL:
			case OS_TYPE_CNK:
			case OS_TYPE_AIX:
			case OS_TYPE_CUDA:
			case OS_TYPE_NVOPENCL:
			case OS_TYPE_AMDHSA:
			case OS_TYPE_PS4:
			case OS_TYPE_ELFIAMCU:
			case OS_TYPE_MESA3D:
			case OS_TYPE_CONTIKI:
			case OS_TYPE_AMDPAL:
			case OS_TYPE_HERMITCORE:
			case OS_TYPE_HURD:
			case OS_TYPE_SOLARIS:
				break;
			case OS_TYPE_FREEBSD:    add_builtin_feat(BF_POSIX); add_builtin_feat(BF_BSD); add_builtin_feat(BF_FREEBSD); break;
			case OS_TYPE_IOS:        add_builtin_feat(BF_POSIX); add_builtin_feat(BF_DARWIN); add_builtin_feat(BF_IOS); break;
			case OS_TYPE_LINUX:      add_builtin_feat(BF_POSIX); add_builtin_feat(BF_LINUX); break;
			case OS_TYPE_MACOSX:	 add_builtin_feat(BF_POSIX); add_builtin_feat(BF_DARWIN); add_builtin_feat(BF_MACOS); break;
			case OS_TYPE_NETBSD:     add_builtin_feat(BF_POSIX); add_builtin_feat(BF_BSD); add_builtin_feat(BF_NETBSD); break;
			case OS_TYPE_OPENBSD:    add_builtin_feat(BF_POSIX); add_builtin_feat(BF_BSD); add_builtin_feat(BF_OPENBSD); break;
			case OS_TYPE_WIN32:      add_builtin_feat(BF_WIN32); break;
			case OS_TYPE_TVOS:       add_builtin_feat(BF_POSIX); add_builtin_feat(BF_DARWIN); add_builtin_feat(BF_TVOS); break;
			case OS_TYPE_WATCHOS:    add_builtin_feat(BF_POSIX); add_builtin_feat(BF_DARWIN); add_builtin_feat(BF_WATCHOS); break;
			case OS_TYPE_WASI:       add_builtin_feat(BF_WASI); break;
			case OS_TYPE_EMSCRIPTEN: add_builtin_feat(BF_POSIX); add_builtin_feat(BF_EMSCRIPTEN); break;
			case OS_TYPE_ANDROID:    add_builtin_feat(BF_POSIX); add_builtin_feat(BF_ANDROID); break;
		}
	}
	if (compiler.platform.int128) add_builtin_feat(BF_NATIVE_I128);
	if (compiler.platform.float16) add_builtin_feat(BF_NATIVE_F16);
	if (compiler.build.feature.sanitize_address) add_builtin_feat(BF_ASAN);
	if (compiler.build.feature.sanitize_memory) add_builtin_feat(BF_MSAN);
	if (compiler.build.feature.sanitize_thread) add_builtin_feat(BF_TSAN);
	if (!no_panic()) add_builtin_feat(BF_PRINT_PANIC);
}

void compile(void)
{
	if (compiler.build.type == TARGET_TYPE_SOURCE_LIB)
	{
		build_source_library(&compiler.build);
		return;
	}
	symtab_init(compiler.build.symtab_size);
	if (compiler.build.dep_file) compiler.context.dep_context = dep_context_new();
	compiler.build.sources = target_expand_source_names(NULL, compiler.build.source_dirs, c3_suffix_list, &compiler.build.object_files, &compiler.build.llvm_ir_files, 3, true);
	if (compiler.build.build_test && compiler.build.test_source_dirs)
	{
		const char **test_sources = target_expand_source_names(NULL, compiler.build.test_source_dirs, c3_suffix_list, &compiler.build.object_files, &compiler.build.llvm_ir_files, 3, true);
		FOREACH(const char *, file, test_sources) vec_add(compiler.build.sources, file);
	}
	expand_csources(NULL, compiler.build.csource_dirs, &compiler.build.csources);
	execute_scripts();
	compiler.context.main = NULL;
	compiler.context.string_type = NULL;
	compiler.platform.asm_initialized = false;
	// Create the core module if needed.
	Path *core_path = MALLOCS(Path);
	core_path->module = kw_std__core;
	core_path->loc = 0;
	core_path->len = strlen(kw_std__core);
	compiler.context.core_module = compiler_find_or_create_module(core_path);
	CompilationUnit *unit = unit_create(source_file_generate("core_internal.c3"));
	unit->module = compiler.context.core_module;

	compiler.context.core_unit = unit;
	target_setup(&compiler.build);
	update_feature_flags();
	if (compiler.context.should_print_environment)
	{
		print_build_env();
		exit_compiler(COMPILER_SUCCESS_EXIT);
	}
	if (compiler.context.should_print_asm)
	{
		print_asm(&compiler.platform);
		exit_compiler(COMPILER_SUCCESS_EXIT);
	}
	check_sanitizer_options(&compiler.build);
	resolve_libraries(&compiler.build);
	compiler.context.sources = compiler.build.sources;
	FOREACH(LibraryTarget *, lib, compiler.build.ccompiling_libraries)
	{
		expand_csources(lib->parent->dir, lib->csource_dirs, &lib->csources);
		expand_cinclude_dirs(lib->parent->dir, lib->cinclude_dirs, &lib->cinclude_dirs);
	}
	setup_int_define("C_SHORT_SIZE", compiler.platform.width_c_short, type_int);
	setup_int_define("C_INT_SIZE", compiler.platform.width_c_int, type_int);
	setup_int_define("C_LONG_SIZE", compiler.platform.width_c_long, type_int);
	setup_int_define("C_LONG_LONG_SIZE", compiler.platform.width_c_long_long, type_int);
	setup_int_define("REGISTER_SIZE", compiler.platform.width_register, type_int);
	setup_int_define("POINTER_SIZE", compiler.platform.width_pointer, type_int);
	setup_int_define("VECTOR_SIZE", compiler.platform.width_vector, type_int);
	setup_int_define("MAX_VECTOR_SIZE", compiler.build.max_vector_size, type_int);
	setup_bool_define("C_CHAR_IS_SIGNED", compiler.platform.signed_c_char);
	setup_int_define("ARCH_TYPE", (uint64_t)compiler.platform.arch, type_int);
	setup_int_define("MEMORY_ENVIRONMENT", (uint64_t)compiler.build.memory_environment, type_int);

	setup_int_define("COMPILER_OPT_LEVEL", (uint64_t)compiler.build.optlevel, type_int);
	setup_int_define("OS_TYPE", (uint64_t)compiler.platform.os, type_int);
	setup_int_define("ANDROID_API", compiler.platform.os == OS_TYPE_ANDROID ? (uint64_t)compiler.build.android.api_version : 0, type_int);
	setup_int_define("COMPILER_SIZE_OPT_LEVEL", (uint64_t)compiler.build.optsize, type_int);
#if LLVM_AVAILABLE
	setup_int_define("LLVM_VERSION", llvm_version_major, type_int);
#else
	setup_int_define("LLVM_VERSION", 0, type_int);
#endif

	setup_string_define("VERSION", COMPILER_VERSION);
	setup_bool_define("PRERELEASE", PRERELEASE);

	setup_int_define("JMP_BUF_SIZE", jump_buffer_size(), type_int);
	setup_int_define("LANGUAGE_DEV_VERSION", 8, type_int);

	setup_string_define("BUILD_HASH", GIT_HASH);
	setup_string_define("BUILD_DATE", compiler_date_to_iso());
	setup_string_define("PROJECT_PATH", compiler.build.project_dir ? compiler.build.project_dir : compiler.base_dir);
	Expr *expr_names = expr_new(EXPR_CONST, 0);
	Expr *expr_emails = expr_new(EXPR_CONST, 0);
	expr_names->const_expr.const_kind = CONST_UNTYPED_LIST;
	expr_emails->const_expr.const_kind = CONST_UNTYPED_LIST;
	expr_names->type = type_untypedlist;
	expr_emails->type = type_untypedlist;
	expr_names->resolve_status = expr_emails->resolve_status = RESOLVE_DONE;
	FOREACH(AuthorEntry, entry, compiler.build.authors)
	{
		Expr *const_name = expr_new_const_string(0, entry.author); // NOLINT
		Expr *const_email = expr_new_const_string(0, entry.email ? entry.email : ""); // NOLINT
		vec_add(expr_names->const_expr.untyped_list, const_name);
		vec_add(expr_emails->const_expr.untyped_list, const_email);
	}
	setup_define("AUTHORS", expr_names);
	setup_define("AUTHOR_EMAILS", expr_emails);
	setup_string_define("PROJECT_VERSION", compiler.build.version);
	type_init_cint();
	compiler.stats.init_time = bench_mark();

	if (!vec_size((compiler.build.object_files)) && !vec_size(compiler.build.llvm_ir_files) && !vec_size(compiler.build.sources) && !compiler.build.read_stdin) error_exit("No files to compile.");
	if (vec_size(compiler.build.llvm_ir_files) && compiler.build.backend != BACKEND_LLVM)
	{
		error_exit("LLVM IR and bitcode files (.ll, .bc) can only be compiled with the LLVM backend, '%s' cannot be used.", compiler.build.llvm_ir_files[0]);
	}

	if (compiler.build.lex_only)
	{
		compiler_lex();
		compiler.stats.parsing_time = bench_mark();
		return;
	}
	if (compiler.build.parse_only)
	{
		compiler_parse();
		compiler.stats.parsing_time = bench_mark();
		emit_json();
		exit_compiler(COMPILER_SUCCESS_EXIT);
	}
	compiler_compile();
}

void global_context_add_decl(Decl *decl)
{
	decltable_set(&compiler.context.symbols, decl);
	pathtable_set(&compiler.context.path_symbols, decl);
}

void global_context_replace_decl(Decl *old, Decl *new_symbol)
{
	decltable_replace(&compiler.context.symbols, old, new_symbol);
	pathtable_replace(&compiler.context.path_symbols, old, new_symbol);
}

void linking_add_link(Linking *linking, const char *link)
{
	FOREACH(const char *, existing_link, linking->links)
	{
		if (str_eq(link, existing_link)) return;
	}
	vec_add(linking->links, link);
}

void global_context_clear_errors(void)
{
	compiler.context.in_panic_mode = false;
	compiler.context.errors_found = 0;
	compiler.context.warnings_found = 0;
}

void global_context_add_type(Type *type)
{
	DEBUG_LOG("Created type %s.", type->name);
	ASSERT(type_ok(type));
	vec_add(compiler.context.type, type);
}

const char *get_object_extension(void)
{
	switch (compiler.build.arch_os_target)
	{
		case ANY_WINDOWS_ARCH_OS:
			return ".obj";
		case WASM32:
		case WASM64:
			return ".wasm";
		default:
			return ".o";
	}
}

Module *global_context_find_module(const char *name)
{
	ASSERT(name);
	return htable_get(&compiler.context.modules, (void *)name);
}

Module *compiler_find_or_create_module(Path *module_name)
{
	Module *module = global_context_find_module(module_name->module);
	if (module) return module;

	DEBUG_LOG("Creating module %s.", module_name->module);
	// Set up the module.
	module = CALLOCS(Module);
	module->name = module_name;
	module->inlined_at = (InliningSpan) { .loc = 0 };
	Path *rt = &compiler.context.compiler_rt_path;
	module->is_compiler_rt = module_name->len >= rt->len && !memcmp(module_name->module, rt->module, rt->len)
	                         && (module_name->len == rt->len || module_name->module[rt->len] == ':');
	size_t first = 0;
	for (size_t i = module_name->len; i > 0; i--)
	{
		if (module_name->module[i - 1] == ':')
		{
			first = i;
			break;
		}
	}
	if (!first)
	{
		module->short_path = module_name->module;
	}
	else
	{
		const char *name = &module_name->module[first];
		size_t len = module_name->len - first;
		TokenType type = TOKEN_IDENT;
		module->short_path = symtab_add(name, len, fnv1a(name, len), &type);
	}
	module->stage = ANALYSIS_NOT_BEGUN;
	htable_init(&module->symbols, 0x1000);
	htable_set(&compiler.context.modules, (void *)module_name->module, module);
	vec_add(compiler.context.module_list, module);
	return module;
}


const char *scratch_buffer_interned(void)
{
	TokenType type = TOKEN_INVALID_TOKEN;
	return scratch_buffer_interned_as(&type);
}

const char *scratch_buffer_interned_as(TokenType* type)
{
	return symtab_add(sb_current->str, sb_current->len,
					  fnv1a(sb_current->str, sb_current->len), type);
}

File *compile_and_invoke(const char *file, const char *args, const char *stdin_data, size_t limit)
{
	char *name;
	if (!file_namesplit(compiler_exe_name, &name, NULL))
	{
		error_exit("Failed to extract file name from '%s'", compiler_exe_name);
	}
	const char *compiler_path = file_append_path(find_executable_path(), name);

	const char *output_dir = dir_make_numbered("__c3exec__");
	const char *output = file_append_path(output_dir, "script");

	scratch_buffer_clear();
	scratch_buffer_append_cmd_argument(compiler_path);
	scratch_buffer_append(" compile -g0 --single-module=yes");
	StringSlice slice = slice_from_string(file);
	while (slice.len > 0)
	{
		StringSlice file_name = slice_next_token(&slice, ';');
		if (!file_name.len) continue;
		const char *path = str_copy(file_name.ptr, file_name.len);
		if (compiler.context.dep_context) dep_use_file(compiler.context.dep_context, realpath(path, NULL));
		scratch_buffer_append(" ");
		scratch_buffer_append_cmd_argument(path);
	}
	scratch_buffer_printf(" -o %s", output);
	char *out;
	if (!execute_cmd_failable(scratch_buffer_to_string(), &out, NULL, limit))
	{
		file_delete_dir(output_dir);
		if (strlen(out))
		{
			eprintf("+-- Script compilation output ---------+\n");
			eprintf("%s\n", out);
			eprintf("+--------------------------------------+\n");
		}
		error_exit("Failed to compile script '%s'.", file);
	}
	DEBUG_LOG("EXEC OUT: %s", out);
	scratch_buffer_clear();
#if (!PLATFORM_WINDOWS)
	scratch_buffer_append("./");
#endif
	scratch_buffer_append(output);
	scratch_buffer_append(" ");
	scratch_buffer_append(args);
	bool success = execute_cmd_failable(scratch_buffer_to_string(), &out, stdin_data, limit);
	file_delete_dir(output_dir);
	if (!success)
	{
		if (strlen(out))
		{
			eprintf("+-- Script output ---------------------+\n");
			eprintf("%s\n", out);
			eprintf("+--------------------------------------+\n");
		}
		error_exit("Error invoking script '%s' with arguments %s.", file, args);
	}
	return source_file_text_load(file, out);
}

const char *find_c_compiler(void)
{
	if (compiler.build.cc)
	{
		if (!file_executable_in_path(compiler.build.cc))
		{
			error_exit("C compiler '%s' (set via --cc) was not found.", compiler.build.cc);
		}
		return compiler.build.cc;
	}
	static const char *cc = NULL;
	if (cc) return cc;
	const char *cc_env = getenv("C3C_CC");
	if (cc_env && strlen(cc_env) > 0)
	{
		INFO_LOG("Setting CC to %s from environment variable 'C3C_CC'.", cc_env);
		if (!file_executable_in_path(cc_env))
		{
			error_exit("C compiler '%s' (set via C3C_CC) was not found.", cc_env);
		}
		cc = strdup(cc_env);
		return cc;
	}
	// Cross-compiling to Android: use the NDK's clang, as `cc` builds for the host. In Termux `cc` is already right.
	if (compiler.platform.os == OS_TYPE_ANDROID && compiler.build.arch_os_target != default_target) return cc = android_ndk_clang();
	if (compiler.platform.os == OS_TYPE_EMSCRIPTEN) return cc = "emcc";
#if PLATFORM_WINDOWS
	WindowsSDK *sdk = windows_get_sdk();

	if (sdk && sdk->cl_path)
	{
		return cc = sdk->cl_path;
	}
	return cc = "cl.exe";
#else
	return cc = "cc";
#endif
}

// Whether the file name of `cc`, without a directory or `.exe`, is `name`.
static bool cc_is_named(const char *cc, const char *name)
{
	const char *base = cc;
	for (const char *p = cc; *p; p++)
	{
		if (*p == '/' || *p == '\\') base = p + 1;
	}
	size_t len = strlen(base);
	if (len > 4 && STRCASECMP(base + len - 4, ".exe") == 0) len -= 4;
	return len == strlen(name) && STRNCASECMP(base, name, len) == 0;
}

// Whether `cc` takes MSVC style arguments: cl or clang-cl (msvc-wine's wrapper is a plain `cl`).
bool cc_is_msvc(const char *cc)
{
	return cc_is_named(cc, "cl") || cc_is_named(cc, "clang-cl");
}

bool cc_is_tcc(const char *cc)
{
	return cc_is_named(cc, "tcc");
}

// Whether `cc` takes clang's --target.
bool cc_is_clang(const char *cc)
{
	return strstr(cc, "clang") != NULL || strstr(cc, "zig") != NULL;
}

void print_build_env(void)
{
	char path[PATH_MAX + 1];
	printf("Version           : %s\n", COMPILER_VERSION);
	printf("Stdlib            : %s\n", compiler.context.lib_dir);
	printf("Exe name          : %s\n", compiler_exe_name);
	printf("Base path         : %s\n", getcwd(path, PATH_MAX));
	if (compiler.build.name && !compiler.build.is_non_project)
	{
		printf("Target name       : %s\n", compiler.build.name);
	}
	printf("Output name       : %s\n", compiler.build.output_name);
	printf("System path       : %s\n", getenv("PATH"));
	printf("Arch/OS target    : %s\n", arch_os_target[compiler.build.arch_os_target]);
	printf("Flags             : ");

	HTEntry **feature_list = compiler.context.features.entries;
	uint32_t size = compiler.context.features.mask + 1;
	bool first = true;
	for (uint32_t i = 0; i < size; i++)
	{
		HTEntry *entry = feature_list[i];
		while (entry)
		{
			if (!first) printf(":");
			first = false;
			printf("%s", (char *)entry->value);
			entry = entry->next;
		}
	}
	printf("\n");
}

bool module_is_stdlib(Module *module)
{
	if (module->name->len < 3) return false;
	if (module->name->len == 3 && strcmp(module->name->module, "std") == 0) return true;
	if (module->name->len > 5 && memcmp(module->name->module, "std::", 5) == 0) return true;
	if (module->name->len == 4 && strcmp(module->name->module, "libc") == 0) return true;
	if (module->name->len > 6 && memcmp(module->name->module, "libc::", 6) == 0) return true;
	return false;
}
