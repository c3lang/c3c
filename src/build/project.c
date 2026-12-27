// Copyright (c) 2020-2023 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.

#include "build_internal.h"
#include "utils/json.h"


const char *project_default_keys[][2] = {
		{"$schema", "Json schema url"},
		{"authors", "Authors, optionally with email."},
		{"android-api", "Set Android API version."},
		{"android-ndk", "Set the NDK directory location."},
		{"apple-cpu", "Set Apple CPU: A7, A12, A13, A14, A15, A16, A18 (iOS device), M1, M2, M3, M4, native (macOS, iOS simulator)."},
		{"backend", "Compiler backend: llvm, c."},
		{"benchfn", "Override the benchmark function."},
		{"build-dir", "Build location, where intermediate files are placed by default, relative to project file."},
		{"c-include-dirs", "Set the include directories for C sources."},
		{"c-sources", "Set the C sources to be compiled."},
		{"cc", "Set C compiler."},
		{"cflags", "C compiler flags."},
		{"compiler-rt-module", "Override the compiler runtime module (default: compiler_rt)."},
		{"compress", "Compress a 'source-lib' target into a single .c3l file, otherwise output an uncompressed directory (default: true)."},
		{"cpu", "CPU name, used for optimizations in the compiler backend."},
		{"cpu-flags", "Set the cpu flags to add or remove with the format '+avx,-sse'."},
		{"data-sections", "Place each global variable in its own section, so the linker can discard unused ones (no effect on Mach-O)."},
		{"debug-info", "Debug level: none, line-tables, full."},
		{"dependencies", "C3 library dependencies for all targets."},
		{"dependency-search-paths", "The C3 library search paths."},
		{"emit-stdlib", "Output files for the standard library."},
		{"env", "Environment variables (NAME=value) set for the 'exec' scripts of all targets."},
		{"exec", "Scripts run for all targets."},
		{"features", "Features enabled for all targets."},
		{"fetch-url", "Registry that 'dependencies' written as <namespace>/<name>[@<version>] are fetched from, --fetch-url overrides it. A dependency can name its own registry with <url>:<namespace>/<name>[@<version>]."},
		{"fp-math", "Set math behaviour: `strict`, `relaxed` or `fast`."},
		{"function-sections", "Place each function in its own section, so the linker can discard unused ones (no effect on Mach-O)."},
		{"implicit-float", "Allow implicit use of floating point instructions. (default: true)"},
		{"ios-min-version", "Set the minimum iOS version to compile for."},
		{"ios-sdk", "Set the directory for the iOS SDK for cross compilation."},
		{"ios-sdk-version", "Set the iOS SDK compiled for." },
		{"langrev", "Version of the C3 language used."},
		{"link-args", "Linker arguments for all targets."},
		{"link-libc", "Link libc (default: true)."},
		{"custom-libc", "Implement your own libc (default: false)."},
		{"linked-libraries", "Libraries linked by the linker for all targets."},
		{"linker", "'builtin' for the builtin linker, 'cc' for the system linker or <path> to a custom compiler."},
		{"linker-search-paths", "Linker search paths."},
		{"linux-crt", "Set the directory to use for finding crt1.o and related files."},
		{"linux-crtbegin", "Set the directory to use for finding crtbegin.o and related files."},
		{"linux-libc", "Set the libc to use for Linux. Valid options are 'host', 'gnu' and 'musl', default is 'host'"},
		{"loop-vectorize", "Force enable/disable loop auto-vectorization."},
		{"macos-min-version", "Set the minimum MacOS version to compile for."},
		{"macos-sdk", "Set the directory for the MacOS SDK for cross compilation."},
		{"infinite-loop-detect", "Panic on empty infinite loops in safe mode."},
		{"macos-sdk-version", "Set the MacOS SDK compiled for." },
		{"max-vector-size", "Set the maximum allowed vector size in bits."},
		{"memory-env", "Set the memory environment: normal, small, tiny, none."},
		{"merge-functions", "Force enable/disable function merging."},
		{"no-entry", "Do not generate (or require) a main function."},
		{"opt", "Optimization setting: O0, O1, O2, O3, O4, O5, Os, Oz."},
		{"optlevel", "Code optimization level: none, less, more, max."},
		{"optsize", "Code size optimization: none, small, tiny."},
		{"output", "Output location, relative to project file."},
		{"panic-msg", "Turn panic message output on or off."},
		{"panicfn", "Override the panic function."},
		{"quiet", "Silence unnecessary output."},
		{"reloc", "Relocation model: none, pic, PIC, pie, PIE."},
		{"riscv-abi", "RiscV ABI: int-only, float, double."},
		{"riscv-cpu", "Set general level of RISC-V cpu: `rvi`, `rvimac`, `rvimafc`, `rvgc` or `rvgcv`."},
		{"run-dir", "Override run directory for 'run'."},
		{"safe", "Set safety (contracts, runtime bounds checking, null pointer checks etc) on or off."},
		{"sanitize", "Enable sanitizer: none, address, memory, thread."},
		{"script-dir", "The directory where 'exec' scripts are found."},
		{"exec-dir", "The directory where 'exec' is run."},
		{"show-backtrace", "Print backtrace on signals."},
		{"single-module", "Compile all modules together, enables more inlining."},
		{"split-modules", "Split large modules into several object files to compile them in parallel."},
		{"slp-vectorize", "Force enable/disable SLP auto-vectorization."},
		{"soft-float", "Output soft-float functions."},
		{"stack-probe", "Set the stack argument probing mode: none, call (default), inline."},
		{"stack-protector", "Set the stack protection level: none, basic (default), strong, all."},
		{"sources", "Paths to project sources for all targets."},
		{"static-analysis", "Run static analysis, such as null pointer tracking (default: true)."},
		{"strip-unused", "Strip unused code and globals from the output. (default: true)"},
		{"symtab", "Sets the preferred symtab size."},
		{"target", "Compile for a particular architecture + OS target."},
		{"targets", "Set of targets for the project."},
		{"test-sources", "Paths to project test sources for all targets."},
		{"testfn", "Override the test function."},
		{"trap-on-wrap", "Make signed and unsigned integer overflow generate a panic rather than wrapping."},
		{"unroll-loops", "Force enable/disable loop unrolling optimization."},
		{"use-old-generics", "Group generics outside of the stdlib by matching parameter names (default: false)."},
		{"use-stdlib", "Include the standard library (default: true)."},
		{"vendor", "Vendor specific extensions, ignored by c3c."},
		{"version", "Version using semantic versioning."},
		{"warnings", "Warnings used for all targets."},
		{"win64-simd-array", "Pass SIMD vectors as arrays on Win64."},
		{"wincrt", "Windows CRT linking: none, static-debug, static, dynamic-debug (default if debug info enabled), dynamic (default)."},
		{"windef", "Windows def file, used as an alternative to dllexport when exporting a DLL."},
		{"win-debug", "Windows debug output: codeview (default) or dwarf."},
		{"win-sdk", "Set the path to Windows system library files, or '<sdk dir>;<vs dir>' for the Windows SDK and Visual Studio library directories."},
		{"win-subsystem", "Windows subsystem: console (default), windows (default if @winmain present), native, posix, boot, efi-app, efi-boot, efi-rom or efi-runtime."},
		{"x86-stack-struct-return", "Return structs on the stack for x86."},
		{"x86cpu", "Set general level of x64 cpu: baseline, ssse3, sse4, avx1, avx2-v1, avx2-v2 (Skylake/Zen1+), avx512 (Icelake/Zen4+), native."},
		{"x86vec", "Set max type of vector use: none, mmx, sse, avx, avx512, native."},
		{"bsd-sysroot", "Set the BSD sysroot directory."},

};

const int project_default_keys_count = ELEMENTLEN(project_default_keys);

const char* project_deprecated_target_keys[] = { "iossdk", "macossdk", "win-vs-dirs", "winsdk" };
const char* project_target_keys[][2] = {
		{"android-api", "Set Android API version."},
		{"android-ndk", "Set the NDK directory location."},
		{"apple-cpu", "Set Apple CPU: A7, A12, A13, A14, A15, A16, A18 (iOS device), M1, M2, M3, M4, native (macOS, iOS simulator)."},
		{"backend", "Compiler backend: llvm, c."},
		{"benchfn", "Override the benchmark function."},
		{"build-dir", "Build location, where intermediate files are placed by default, relative to project file."},
		{"c-include-dirs", "C sources include directories for the target."},
		{"c-include-dirs-override", "Additional C sources include directories for the target, overriding global settings."},
		{"c-sources", "Additional C sources to be compiled for the target."},
		{"c-sources-override", "C sources to be compiled, overriding global settings."},
		{"cc", "Set C compiler."},
		{"cflags", "Additional C compiler flags for the target."},
		{"cflags-override", "C compiler flags for the target, overriding global settings."},
		{"compiler-rt-module", "Override the compiler runtime module (default: compiler_rt)."},
		{"compress", "Compress a 'source-lib' target into a single .c3l file, otherwise output an uncompressed directory (default: true)."},
		{"cpu", "CPU name, used for optimizations in the compiler backend."},
		{"cpu-flags", "Additional cpu flags to add or remove with the format '+avx,-sse'."},
		{"cpu-flags-override", "Additional cpu flags to add or remove with the format '+avx,-sse', overriding global settings."},
		{"data-sections", "Place each global variable in its own section, so the linker can discard unused ones (no effect on Mach-O)."},
		{"debug-info", "Debug level: none, line-tables, full."},
		{"dependencies", "Additional C3 library dependencies for the target."},
		{"dependencies-override", "C3 library dependencies for this target, overriding global settings."},
		{"dependency-search-paths", "Additional C3 library search paths for the target."},
		{"dependency-search-paths-override", "C3 library search paths for this target, overriding global settings."},
		{"depends-on", "Targets that are built before this target, in the order listed."},
		{"emit-stdlib", "Output files for the standard library."},
		{"env", "Additional environment variables (NAME=value) set for the 'exec' scripts of the target."},
		{"env-override", "Environment variables (NAME=value) set for the 'exec' scripts of the target, overriding global settings."},
		{"exec", "Additional scripts to run for the target."},
		{"exec-override", "Scripts to run for this target, overriding global settings."},
		{"extension", "Override the default file extension for the build output."},
		{"features", "Features enabled for all targets."},
		{"fp-math", "Set math behaviour: `strict`, `relaxed` or `fast`."},
		{"function-sections", "Place each function in its own section, so the linker can discard unused ones (no effect on Mach-O)."},
		{"implicit-float", "Allow implicit use of floating point instructions. (default: true)"},
		{"ios-min-version", "Set the minimum iOS version to compile for."},
		{"ios-sdk", "Set the directory for the iOS SDK for cross compilation."},
		{"ios-sdk-version", "Set the iOS SDK compiled for." },
		{"langrev", "Version of the C3 language used."},
		{"link-args", "Additional linker arguments for the target."},
		{"link-args-override", "Linker arguments for this target, overriding global settings."},
		{"link-libc", "Link libc (default: true)."},
		{"custom-libc", "Implement your own libc (default: false)."},
		{"linked-libraries", "Additional libraries linked by the linker for the target."},
		{"linked-libraries-override", "Libraries linked by the linker for this target, overriding global settings."},
		{"linker", "'builtin' for the builtin linker, 'cc' for the system linker or <path> to a custom compiler."},
		{"linker-search-paths", "Additional linker search paths for the target."},
		{"linker-search-paths-override", "Linker search paths for this target, overriding global settings."},
		{"linux-crt", "Set the directory to use for finding crt1.o and related files."},
		{"linux-crtbegin", "Set the directory to use for finding crtbegin.o and related files."},
		{"linux-libc", "Set the libc to use for Linux. Valid options are 'host', 'gnu' and 'musl', default is 'host'"},
		{"loop-vectorize", "Force enable/disable loop auto-vectorization."},
		{"macos-min-version", "Set the minimum MacOS version to compile for."},
		{"macos-sdk", "Set the directory for the MacOS SDK for cross compilation."},
		{"infinite-loop-detect", "Panic on empty infinite loops in safe mode."},
		{"macos-sdk-version", "Set the MacOS SDK compiled for." },
		{"max-vector-size", "Set the maximum allowed vector size in bits."},
		{"memory-env", "Set the memory environment: normal, small, tiny, none."},
		{"merge-functions", "Force enable/disable function merging."},
		{"name", "Set the name to be different from the target name."},
		{"no-entry", "Do not generate (or require) a main function."},
		{"opt", "Optimization setting: O0, O1, O2, O3, O4, O5, Os, Oz."},
		{"optlevel", "Code optimization level: none, less, more, max."},
		{"optsize", "Code size optimization: none, small, tiny."},
		{"output", "Output location, relative to project file."},
		{"panic-msg", "Turn panic message output on or off."},
		{"panicfn", "Override the panic function."},
		{"riscv-cpu", "Set general level of RISC-V cpu: `rvi`, `rvimac`, `rvimafc`, `rvgc` or `rvgcv`."},
		{"template", "Use a template configuration from a library, format 'library/template'."},
		{"quiet", "Silence unnecessary output."},
		{"reloc", "Relocation model: none, pic, PIC, pie, PIE."},
		{"riscv-abi", "RiscV ABI: int-only, float, double."},
		{"run-dir", "Override run directory for 'run'."},
		{"safe", "Set safety (contracts, runtime bounds checking, null pointer checks etc) on or off."},
		{"sanitize", "Enable sanitizer: none, address, memory, thread."},
		{"script-dir", "The directory where scripts are found."},
		{"exec-dir", "The directory where 'exec' is run."},
		{"show-backtrace", "Print backtrace on signals."},
		{"single-module", "Compile all modules together, enables more inlining."},
		{"split-modules", "Split large modules into several object files to compile them in parallel."},
		{"slp-vectorize", "Force enable/disable SLP auto-vectorization."},
		{"soft-float", "Output soft-float functions."},
		{"stack-probe", "Set the stack argument probing mode for this target: none, call (default), inline."},
		{"stack-protector", "Set the stack protection level for this target: none, basic (default), strong, all."},
		{"sources", "Additional paths to project sources for the target."},
		{"sources-override", "Paths to project sources for this target, overriding global settings."},
		{"static-analysis", "Run static analysis, such as null pointer tracking (default: true)."},
		{"strip-unused", "Strip unused code and globals from the output. (default: true)"},
		{"symtab", "Sets the preferred symtab size."},
		{"target", "Compile for a particular architecture + OS target."},
		{"test-sources", "Additional paths to project test sources for the target."},
		{"test-sources-override", "Paths to project test sources for this target, overriding global settings."},
		{"testfn", "Override the test function."},
		{"trap-on-wrap", "Make signed and unsigned integer overflow generate a panic rather than wrapping."},
		{"type", "Type of output, one of 'executable', 'static-lib', 'dynamic-lib', 'benchmark', 'test', 'object-files', 'prepare' and 'source-lib'." },
		{"unroll-loops", "Force enable/disable loop unrolling optimization."},
		{"use-old-generics", "Group generics outside of the stdlib by matching parameter names (default: false)."},
		{"use-stdlib", "Include the standard library (default: true)."},
		{"vendor", "Vendor specific extensions, ignored by c3c."},
		{"version", "Version using semantic versioning."},
		{"warnings", "Warnings used for all targets."},
		{"win64-simd-array", "Pass SIMD vectors as arrays on Win64."},
		{"wincrt", "Windows CRT linking: none, static-debug, static, dynamic-debug (default if debug info enabled), dynamic (default)."},
		{"windef", "Windows def file, used as an alternative to dllexport when exporting a DLL."},
		{"win-debug", "Windows debug output: codeview (default) or dwarf."},
		{"win-sdk", "Set the path to Windows system library files, or '<sdk dir>;<vs dir>' for the Windows SDK and Visual Studio library directories."},
		{"win-subsystem", "Windows subsystem: console (default), windows (default if @winmain present), native, posix, boot, efi-app, efi-boot, efi-rom or efi-runtime."},
		{"x86-stack-struct-return", "Return structs on the stack for x86."},
		{"x86cpu", "Set general level of x64 cpu: baseline, ssse3, sse4, avx1, avx2-v1, avx2-v2 (Skylake/Zen1+), avx512 (Icelake/Zen4+), native."},
		{"x86vec", "Set max type of vector use: none, mmx, sse, avx, avx512, native."},
		{"bsd-sysroot", "Set the BSD sysroot directory."},

};

const int project_target_keys_count = ELEMENTLEN(project_target_keys);
const int project_deprecated_target_keys_count = ELEMENTLEN(project_deprecated_target_keys);

#define GET_SETTING(type__, key__, strings__, comment__) \
  (type__)get_valid_string_setting(context, json, key__, strings__, 0, ELEMENTLEN(strings__), comment__)

const char *check_output_extension(const char *extension)
{
	if (extension[0] != '.') return "it must start with a '.'";
	if (!extension[1]) return "it must have a name after the '.'";
	for (const char *c = extension; *c; c++)
	{
		if (*c == '/' || *c == '\\') return "it may not contain path separators";
		if ((unsigned char)*c < 0x20 || *c == 0x7F) return "it may not contain control characters";
	}
	return NULL;
}

const char *parse_author(const char *author, AuthorEntry *entry)
{
	const char *ptr = author;
	unsigned char c;
	while ((c = (unsigned char)*ptr++) != 0) // NOLINT
	{
		if (c < 0x20 || c == 0x7F) return "it may not contain control characters";
	}
	const char *email_start = strstr(author, "<");
	if (!email_start)
	{
		*entry = (AuthorEntry) { str_trim(str_dup(author)), NULL };
		if (!entry->author[0]) return "the name is empty";
		return NULL;
	}
	const char *end = strstr(email_start + 1, ">");
	if (!end || end[1] != 0) return "expected an e-mail address between '< >'";
	const char *email = str_trim(str_copy(email_start + 1, end - email_start - 1));
	if (!email[0]) return "expected an e-mail address between '< >'";
	if (strchr(email, '<')) return "the e-mail may not contain '<'";
	*entry = (AuthorEntry) { str_trim(str_copy(author, email_start - author)), email };
	return NULL;
}

void author_list_add(AuthorEntry **list_ref, AuthorEntry entry)
{
	FOREACH_IDX(i, AuthorEntry, existing, *list_ref)
	{
		bool same_name = entry.author[0] && str_eq(existing.author, entry.author); // NOLINT
		bool same_email = entry.email && existing.email && str_eq(existing.email, entry.email);
		if (!same_name && !same_email) continue;
		if (entry.author[0]) (*list_ref)[i].author = entry.author;
		if (entry.email) (*list_ref)[i].email = entry.email;
		return;
	}
	vec_add(*list_ref, entry);
}

// Json -> target / default target
static void load_into_build_target(BuildParseContext context, JSONObject *json, BuildTarget *target)
{
	if (context.target || context.is_template)
	{
		check_json_keys(project_target_keys, project_target_keys_count, project_deprecated_target_keys, project_deprecated_target_keys_count,
		                json, context.target ? context.target : "template", "--list-project-properties");
	}
	else
	{
		check_json_keys(project_default_keys, project_default_keys_count, project_deprecated_target_keys, project_deprecated_target_keys_count, json, "default target", "--list-project-properties");
	}

	// The default c compiler name
	target->cc = get_string(context, json, "cc", target->cc);

	// Where to find and execute the scripts
	target->exec_dir = get_string(context, json, "exec-dir", target->exec_dir);
	target->script_dir = get_string(context, json, "script-dir", target->script_dir);

	// Where to `run` from
	target->run_dir = get_string(context, json, "run-dir", target->run_dir);
	// The output directory
	target->output_dir = get_string(context, json, "output", target->output_dir);
	target->build_dir = get_string(context, json, "build-dir", target->build_dir);

	const char *cpu_flags = get_optional_string(context, json, "cpu-flags");
	if (cpu_flags)
	{
		if (target->cpu_flags)
		{
			scratch_buffer_clear();
			scratch_buffer_printf("%s,%s", target->cpu_flags, cpu_flags);
			target->cpu_flags = scratch_buffer_copy();
		}
		else
		{
			target->cpu_flags = cpu_flags;
		}
	}
	if (context.target)
	{
		const char *cpu_flags_override = get_optional_string(context, json, "cpu-flags-override");
		if (cpu_flags_override)
		{
			if (cpu_flags)
			{
				error_exit("Error reading %s: 'cpu-flags' and 'cpu-flags-override' cannot be combined.", context.file);
			}
			target->cpu_flags = cpu_flags_override;
		}
	}

	if (context.target)
	{
		// The output extension
		target->extension = get_string(context, json, "extension", target->extension);

		if (target->extension)
		{
			const char *error = check_output_extension(target->extension);
			if (error) error_exit("Error reading %s: invalid output extension '%s', %s.", context.file, target->extension, error);
		}

		// Targets to build first
		append_strings_to_strings(&target->depends_on, get_optional_string_array(context, json, "depends-on"));
	}
	else
	{
		const char **authors = get_optional_string_array(context, json, "authors");
		AuthorEntry *author_list = NULL;
		FOREACH(const char *, author, authors)
		{
			AuthorEntry entry;
			const char *error = parse_author(author, &entry);
			if (error) error_exit("Error reading %s: invalid author format '%s', %s.", context.file, author, error);
			vec_add(author_list, entry);
		}
		target->authors = author_list;
	}
	// "Before compilation" execution
	APPEND_STRING_LIST(&target->exec, "exec");

	if (context.target)
	{
		const char **env_override = get_optional_string_array(context, json, "env-override");
		if (env_override) target->env = env_override;
	}
	append_strings_to_strings(&target->env, get_optional_string_array(context, json, "env"));
	FOREACH(const char *, env, target->env)
	{
		const char *eq = strchr(env, '=');
		bool valid = eq && eq != env && !char_is_digit(env[0]);
		for (const char *c = env; valid && c < eq; c++) valid = char_is_alphanum_(*c);
		if (!valid)
		{
			scratch_buffer_clear();
			scratch_buffer_append(env);
			char *env_copy = scratch_buffer_to_string();
			str_elide_in_place(env_copy, 32);
			error_exit("Error reading %s: invalid 'env' entry '%s', expected 'NAME=value' where NAME contains only letters, digits and '_'.", context.file, env_copy);
		}
	}

	// CFlags
	target->cflags = get_cflags(context, json, target->cflags);

	// C source dirs.
	APPEND_STRING_LIST(&target->csource_dirs, "c-sources");

	// C include dirs.
	APPEND_STRING_LIST(&target->cinclude_dirs, "c-include-dirs");

	// Sources
	APPEND_STRING_LIST(&target->source_dirs, "sources");

	// Test sources
	APPEND_STRING_LIST(&target->test_source_dirs, "test-sources");

	// Linked-libraries - libraries to add at link time
	APPEND_STRING_LIST(&target->linker_libs, "linked-libraries");

	// linker-search-paths libs dir - libraries to add at link time

	APPEND_STRING_LIST(&target->linker_libdirs, "linker-search-paths");

	// link-args - link args to add at link time
	APPEND_STRING_LIST(&target->link_args, "link-args");

	// dependency-search-paths - path to search for libraries
	APPEND_STRING_LIST(&target->libdirs, "dependency-search-paths");

	// Dependencies
	APPEND_STRING_LIST(&target->libs, "dependencies");
	convert_library_paths_to_plain_library_names(target->libs);

	FOREACH(const char *, name, target->libs)
	{
		if (!str_is_valid_lowercase_name(name))
		{
			char *name_copy = strdup(name);
			str_elide_in_place(name_copy, 32);
			error_exit("Error reading %s: invalid library target name '%s' – it should only contain alphanumerical letters and '_'.", context.file, name_copy);
		}
	}

	// debug-info
	static const char *debug_infos[3] = {
			[DEBUG_INFO_FULL] = "full",
			[DEBUG_INFO_NONE] = "none",
			[DEBUG_INFO_LINE_TABLES] = "line-tables"
	};

	DebugInfo info = GET_SETTING(DebugInfo, "debug-info", debug_infos, "one of 'full' 'line-table' or 'none'.");
	if (info > -1) target->debug_info = info;

	// Optimization Level
	target->optlevel = GET_SETTING(OptimizationLevel, "optlevel", optlevels, "`none`, `less`, `more`, `max`.");

	// Size optimization
	target->optsize = GET_SETTING(SizeOptimizationLevel, "optsize", optsizes, "`none`, `small`, `tiny`.");

	target->loop_vectorization = (AutoVectorization)get_valid_bool(context, json, "loop-vectorize", target->loop_vectorization);
	target->slp_vectorization = (AutoVectorization)get_valid_bool(context, json, "slp-vectorize", target->slp_vectorization);
	target->unroll_loops = (UnrollLoops)get_valid_bool(context, json, "unroll-loops", target->unroll_loops);
	target->merge_functions = (MergeFunctions)get_valid_bool(context, json, "merge-functions", target->merge_functions);
	target->infinite_loop_detect = (InfiniteLoopDetect)get_valid_bool(context, json, "infinite-loop-detect", target->infinite_loop_detect);
	target->data_sections = (SectionsSetting)get_valid_bool(context, json, "data-sections", target->data_sections);
	target->function_sections = (SectionsSetting)get_valid_bool(context, json, "function-sections", target->function_sections);
	target->no_compress = !get_valid_bool(context, json, "compress", !target->no_compress);

	static const char *opt_settings[8] = {
			[OPT_SETTING_O0] = "O0",
			[OPT_SETTING_O1] = "O1",
			[OPT_SETTING_O2] = "O2",
			[OPT_SETTING_O3] = "O3",
			[OPT_SETTING_O4] = "O4",
			[OPT_SETTING_O5] = "O5",
			[OPT_SETTING_OSMALL] = "Os",
			[OPT_SETTING_OTINY] = "Oz"
	};
	OptimizationSetting opt = GET_SETTING(OptimizationSetting, "opt", opt_settings, "'O0', 'O1' etc.");
	if (opt != OPT_SETTING_NOT_SET) target->optsetting = opt;

	// --quiet
	target->quiet = get_valid_bool(context, json, "quiet", target->quiet);

	// Safety level
	target->feature.safe_mode = (SafetyLevel)get_valid_bool(context, json, "safe", target->feature.safe_mode);

	// Backtrace
	target->show_backtrace = (ShowBacktrace) get_valid_bool(context, json, "show-backtrace", target->show_backtrace);

	// Panic level
	target->feature.panic_level = (PanicLevel)get_valid_bool(context, json, "panic-msg",
	                                                         target->feature.panic_level);

	// Overridden name
	const char* name = get_optional_string(context, json, "name");
	if (name) target->output_name = name;

	// Single module
	target->single_module = (SingleModule) get_valid_bool(context, json, "single-module", target->single_module);
	target->split_modules = (SplitModules) get_valid_bool(context, json, "split-modules", target->split_modules);

	// Memory environment for memory constrained environments.
	MemoryEnvironment env = GET_SETTING(MemoryEnvironment, "memory-env", memory_environment, "one of 'normal', 'small', 'tiny' or 'none'.");
	if (env != MEMORY_ENV_NOT_SET) target->memory_environment = env;

	// Symtab
	long symtab_size = get_valid_integer(context, json, "symtab", false);
	if (symtab_size > 0)
	{
		if (symtab_size < 1024)
		{
			error_exit("Error reading %s: symtab was less than 1024.", context.file);
		}
		if (symtab_size > MAX_SYMTAB_SIZE)
		{
			error_exit("Error reading %s: symtab may not exceed %d.", context.file, MAX_SYMTAB_SIZE);
		}
		target->symtab_size = (uint32_t)symtab_size;
	}

	// Vector size
	long vector_size = get_valid_integer(context, json, "max-vector-size", false);
	if (vector_size > 0)
	{
		if (vector_size < 128)
		{
			error_exit("Error reading %s: max vector size was less than 128.", context.file);
		}
		if (vector_size > MAX_VECTOR_WIDTH)
		{
			error_exit("Error reading %s: max vector width may not exceed %d.", context.file, MAX_VECTOR_WIDTH);
		}
		target->max_vector_size = (uint32_t)vector_size;
	}

	// Target
	const char *arch_os_string = get_optional_string(context, json, "target");
	if (arch_os_string)
	{
		ArchOsTarget arch_os = arch_os_target_from_string(arch_os_string);
		if (arch_os == ARCH_OS_TARGET_DEFAULT) error_exit("Error reading %s: %s target was not valid.", context.file, context.target);
		target->arch_os_target = arch_os;
	}

	// Reloc
	RelocModel reloc = GET_SETTING(RelocModel, "reloc", reloc_models, "'none', 'pic', 'PIC', 'pie' or 'PIE'.");
	if (reloc != RELOC_DEFAULT) target->reloc_model = reloc;

	// Sanitize
	SanitizeMode sanitize_mode = GET_SETTING(SanitizeMode, "sanitize", sanitize_modes, "'none', 'address', 'memory' or 'thread'.");
	switch (sanitize_mode)
	{
		case SANITIZE_NOT_SET: break;
		case SANITIZE_NONE:
			target->feature.sanitize_address = false;
			target->feature.sanitize_memory = false;
			target->feature.sanitize_thread = false;
			break;
		case SANITIZE_ADDRESS: target->feature.sanitize_address = true; break;
		case SANITIZE_MEMORY: target->feature.sanitize_memory = true; break;
		case SANITIZE_THREAD: target->feature.sanitize_thread = true; break;
		default: UNREACHABLE_VOID;
	}

	// Cpu
	target->cpu = get_string(context, json, "cpu", target->cpu);

	// WinCRT
	WinCrtLinking wincrt = GET_SETTING(WinCrtLinking, "wincrt", wincrt_linking, "'none', 'static', 'static-debug, 'dynamic-debug' or 'dynamic'.");
	if (wincrt != WIN_CRT_DEFAULT) target->win.crt_linking = wincrt;

	// fp-math
	FpOpt fpmath = GET_SETTING(FpOpt, "fp-math", fp_math, "`strict`, `relaxed` or `fast`.");
	if (fpmath > -1) target->feature.fp_math = fpmath;

	const char **features = get_optional_string_array(context, json, "features");
	if (features)
	{
		FOREACH(const char *, feature, features)
		{
			if (!str_is_valid_constant(feature))
			{
				error_exit("Error reading 'features': '%s' is not a valid feature name.", feature);
			}
			vec_add(target->feature_list, feature);
		}
	}

	// x86vec
	X86VectorCapability x86vec = GET_SETTING(X86VectorCapability, "x86vec", x86_vector_capability, "`none`, `native`, `mmx`, `sse`, `avx` or `avx512`.");
	if (x86vec > -1) target->feature.x86_vector_capability = x86vec;

	// x86cpu
	X86CpuSet x86cpu = GET_SETTING(X86CpuSet, "x86cpu", x86_cpu_set, "`baseline`, `ssse3`, `sse4`, `avx1`, `avx2-v1`, `avx2-v2`, `avx512` or `native`.");
	if (x86cpu > X86CPU_DEFAULT) target->feature.x86_cpu_set = x86cpu;

	// apple-cpu
	AppleCpuSet apple_cpu = GET_SETTING(AppleCpuSet, "apple-cpu", apple_cpu_set, "`A7`, `A12`, `A13`, `A14`, `A15`, `A16`, `A18`, `M1`, `M2`, `M3`, `M4` or `native`.");
	if (apple_cpu > APPLE_CPU_DEFAULT) target->feature.apple_cpu_set = apple_cpu;

	// riscv-cpu
	RiscvCpuSet riscv_cpu = GET_SETTING(RiscvCpuSet, "riscv-cpu", riscv_cpu_set, "`rvi`, `rvimac`, `rvimafc`, `rvgc` or `rvgcv`.");
	if (riscv_cpu > RISCV_CPU_DEFAULT) target->feature.riscv_cpu_set = riscv_cpu;

	// riscv-abi
	RiscvAbi riscv_abi_val = GET_SETTING(RiscvAbi, "riscv-abi", riscv_abi, "`int-only`, `float` or `double`.");
	if (riscv_abi_val != RISCV_ABI_DEFAULT) target->feature.riscv_abi = riscv_abi_val;

	// win-debug
	WinDebug win_debug = GET_SETTING(WinDebug , "win-debug", win_debug_type, "`codeview` or `dwarf`.");
	if (win_debug != WIN_DEBUG_DEFAULT) target->feature.win_debug = win_debug;

	// win-sdk
	target->win.sdk = get_string(context, json, "winsdk", target->win.sdk);
	target->win.sdk = get_string(context, json, "win-vs-dirs", target->win.sdk);
	target->win.sdk = get_string(context, json, "win-sdk", target->win.sdk);

	// windef
	target->win.def = get_string(context, json, "windef", target->win.def);

	// win-subsystem
	WinSubsystem win_subsystem_val = GET_SETTING(WinSubsystem, "win-subsystem", win_subsystem, "`console`, `windows`, `native`, `posix`, `boot`, "
			"`efi-app`, `efi-boot`, `efi-rom`, or `efi-runtime`");
	if (win_subsystem_val != WIN_SUBSYSTEM_DEFAULT) target->win.subsystem = win_subsystem_val;

	// macossdk
	target->macos.sysroot = get_string(context, json, "macos-sdk", target->macos.sysroot);
	if (!target->macos.sysroot) target->macos.sysroot = get_string(context, json, "macossdk", NULL);

	// iossdk
	target->ios.sysroot = get_string(context, json, "ios-sdk", target->ios.sysroot);
	if (!target->ios.sysroot) target->ios.sysroot = get_string(context, json, "iossdk", NULL);

	// macos-min-version
	target->macos.min_version = get_string(context, json, "macos-min-version", target->macos.min_version);

	// ios-min-version
	target->ios.min_version = get_string(context, json, "ios-min-version", target->ios.min_version);

	// macos-sdk-version
	target->macos.sdk_version = get_string(context, json, "macos-sdk-version", target->macos.sdk_version);

	// ios-sdk-version
	target->ios.sdk_version = get_string(context, json, "ios-sdk-version", target->ios.sdk_version);

	// Linux crt
	target->linuxpaths.crt = get_string(context, json, "linux-crt", target->linuxpaths.crt);

	// Linux crtbegin
	target->linuxpaths.crtbegin = get_string(context, json, "linux-crtbegin", target->linuxpaths.crtbegin);

	// android-ndk
	target->android.ndk_path = get_string(context, json, "android-ndk", target->android.ndk_path);

	// android-api
	target->android.api_version = (int)get_valid_integer(context, json, "android-api", false);

	// bsd-sysroot
	target->bsd_sysroot = get_string(context, json, "bsd-sysroot", target->bsd_sysroot);

	// linux-libc
	LinuxLibc linux_libc = GET_SETTING(LinuxLibc, "linux-libc", linuxlibc, "`gnu`, `musl` or `host`.");
	if (linux_libc > -1) target->linuxpaths.libc = linux_libc;

	// stack-probe
	StackProbe stack_probe_val = GET_SETTING(StackProbe, "stack-probe", stack_probe, "`none`, `call` or `inline`");
	if (stack_probe_val != STACK_PROBE_NOT_SET) target->stack_probe = stack_probe_val;

	// stack-protector
	StackProtector stack_protector_val = GET_SETTING(StackProtector, "stack-protector", stack_protector, "`none`, `basic`, `strong` or `all`");
	if (stack_protector_val != STACK_PROTECTOR_NOT_SET) target->stack_protector = stack_protector_val;

	// version
	target->version = get_string(context, json, "version", target->version);

	// langrev
	target->langrev = get_string(context, json, "langrev", target->langrev);

	// panicfn
	target->panicfn = get_string(context, json, "panicfn", target->panicfn);

	// testfn
	target->testfn = get_string(context, json, "testfn", target->testfn);

	// compiler-rt-module
	target->compiler_rt_module = get_string(context, json, "compiler-rt-module", target->compiler_rt_module);

	// benchfn
	target->benchfn = get_string(context, json, "benchfn", target->benchfn);

	// link-libc
	target->link_libc = (LinkLibc) get_valid_bool(context, json, "link-libc", target->link_libc);

	// strip-unused
	target->strip_unused = (StripUnused) get_valid_bool(context, json, "strip-unused", target->strip_unused);

	// backend
	CompilerBackend backend = GET_SETTING(CompilerBackend, "backend", backends, "'llvm' or 'c'.");
	if ((int)backend != -1) target->backend = backend;

	// linker
	const char *linker_selection = get_optional_string(context, json, "linker");
	if (linker_selection)
	{
		if (str_eq("cc", linker_selection))
		{
			target->linker_type = LINKER_TYPE_CC;
			target->custom_linker_path = NULL;
		}
		else if (str_eq("builtin", linker_selection))
		{
			target->linker_type = LINKER_TYPE_BUILTIN;
			target->custom_linker_path = NULL;
		}
		else
		{
			target->linker_type = LINKER_TYPE_CUSTOM;
			target->custom_linker_path = linker_selection;
		}
	}

	// no-entry
	target->no_entry = get_valid_bool(context, json, "no-entry", target->no_entry);

	// use-stdlib
	target->use_stdlib = (UseStdlib) get_valid_bool(context, json, "use-stdlib", target->use_stdlib);

	// static-analysis
	target->static_analysis = (StaticAnalysis) get_valid_bool(context, json, "static-analysis", target->static_analysis);

	// use-old-generics
	target->use_old_generics = (UseOldGenerics) get_valid_bool(context, json, "use-old-generics", target->use_old_generics);

	// emit-stdlib
	target->emit_stdlib = (EmitStdlib) get_valid_bool(context, json, "emit-stdlib", target->emit_stdlib);

	// implement-stdlib
	target->custom_libc = (CustomLibc) get_valid_bool(context, json, "custom-libc", target->custom_libc);

	// single-module
	target->single_module = (SingleModule) get_valid_bool(context, json, "single-module", target->single_module);
	target->split_modules = (SplitModules) get_valid_bool(context, json, "split-modules", target->split_modules);

	// Trap on wrap
	target->feature.trap_on_wrap = get_valid_bool(context, json, "trap-on-wrap", target->feature.trap_on_wrap);

	// Use the fact that they correspond to 0, 1, -1
	target->feature.x86_struct_return = get_valid_bool(context, json, "x86-stack-struct-return",
	                                                   target->feature.x86_struct_return);

	// Implicit float
	target->feature.implicit_float = (ImplicitFloat) get_valid_bool(context, json, "implicit-float", target->feature.implicit_float);

	// Soft float
	target->feature.soft_float = get_valid_bool(context, json, "soft-float", target->feature.soft_float);

	// Win64 simd feature switch
	target->feature.pass_win64_simd_as_arrays = get_valid_bool(context, json, "win64-simd-array",
	                                                           target->feature.pass_win64_simd_as_arrays);
}

static void duplicate_prop(const char ***prop_ref)
{
	if (!*prop_ref) return;
	const char **copy = NULL;
	FOREACH(const char *, str, *prop_ref)
	{
		vec_add(copy, str);
	}
	*prop_ref = copy;
}

static void parse_template_ref(const char *ref, const char **lib_name, const char **template_name)
{
	const char *sep = strchr(ref, '/');
	if (!sep || sep == ref || sep[1] == '\0' || strchr(sep + 1, '/'))
	{
		error_exit("Error reading project: invalid template reference '%s', expected 'library/template'.", ref);
	}
	*lib_name = str_copy(ref, sep - ref);
	*template_name = str_copy(sep + 1, strlen(sep + 1));
	if (!str_is_valid_lowercase_name(*lib_name))
	{
		error_exit("Error reading project: invalid library name '%s' in template reference '%s' - it should only contain alphanumerical letters and '_'.", *lib_name, ref);
	}
	if (!str_is_valid_lowercase_name(*template_name))
	{
		error_exit("Error reading project: invalid template name '%s' in template reference '%s' - it should only contain alphanumerical letters and '_'.", *template_name, ref);
	}
}

static JSONObject* resolve_template(BuildTarget *target, const char *template_ref, const char **manifest_path_ref)
{
	const char *lib_name;
	const char *template_name;
	parse_template_ref(template_ref, &lib_name, &template_name);

	bool found_dep = false;
	FOREACH(const char *, dep, target->libs)
	{
		if (str_eq(dep, lib_name))
		{
			found_dep = true;
			break;
		}
	}
	if (!found_dep)
	{
		error_exit("Error reading project: template '%s' references library '%s' which is not listed in 'dependencies'.", template_ref, lib_name);
	}

	JSONObject *manifest = NULL;
	static const char *c3lib_suffix = ".c3l";
	const char **c3_libs = NULL;
	if (vec_size(target->libdirs))
	{
		FOREACH(const char *, dir, target->libdirs)
		{
			file_add_wildcard_files(&c3_libs, dir, false, &c3lib_suffix, 1);
		}
	}
	else
	{
		file_add_wildcard_files(&c3_libs, ".", false, &c3lib_suffix, 1);
	}

	FOREACH(const char *, lib_path, c3_libs)
	{
		const char *manifest_path = NULL;
		JSONObject *candidate = read_library_manifest_for_path(lib_path, &manifest_path);
		if (!candidate) continue;
		BuildParseContext manifest_context = { .file = manifest_path };
		const char *provides = get_optional_string(manifest_context, candidate, "provides");
		if (provides && str_eq(provides, lib_name))
		{
			manifest = candidate;
			*manifest_path_ref = manifest_path;
			break;
		}
	}

	if (!manifest)
	{
		error_exit("Error reading project: could not find manifest for library '%s' needed by template '%s'.", lib_name, template_ref);
	}

	JSONObject *templates = json_map_get(manifest, "templates");
	if (!templates || templates->type != J_OBJECT)
	{
		error_exit("Error reading %s: library '%s' does not define any templates.", *manifest_path_ref, lib_name);
	}

	JSONObject *template = json_map_get(templates, template_name);
	if (!template)
	{
		error_exit("Error reading %s: template '%s' not found in library '%s'.", *manifest_path_ref, template_name, lib_name);
	}
	if (template->type != J_OBJECT)
	{
		error_exit("Error reading %s: template '%s' in library '%s' is not a JSON object.", *manifest_path_ref, template_name, lib_name);
	}

	return template;
}

// These keys are not expanded
static const char *env_unexpanded_keys[] = { "$schema", "exec", "exec-override", "targets", "type", "vendor" };

// Expand ${NAME}, while `$${` is a literal '${'. Any other '$' is kept as is.
// On failure NULL is returned and the problem is described in `problem_ref`.
static const char *expand_env_string(const char *str, const char **problem_ref)
{
	*problem_ref = NULL;
	if (!strstr(str, "${")) return str;
	scratch_buffer_clear();
	for (const char *p = str; *p; p++)
	{
		// No `$`
		if (p[0] != '$')
		{
			scratch_buffer_append_char(*p);
			continue;
		}

		// "$${" -> copy as "${"
		if (p[1] == '$' && p[2] == '{')
		{
			scratch_buffer_append("${");
			p += 2;
			continue;
		}

		// $X -> $X
		if (p[1] != '{')
		{
			scratch_buffer_append_char('$');
			continue;
		}

		// Actual replacement
		const char *name = p + 2;

		if (!char_is_letter_(*name))
		{
			*problem_ref = "contains '${' without a valid environment variable name";
			return NULL;
		}

		const char *end = name;

		// Move forward to find the end
		while (char_is_alphanum_(*end)) end++;

		if (*end != '}')
		{
			*problem_ref = str_printf("contains '${%.*s' without a closing '}'", (int)(end - name), name);
			return NULL;
		}

		int len = (int)(end - name);
		scratch_buffer_push();
		scratch_buffer_clear();
		scratch_buffer_append_len(name, len);
		const char *value = getenv(scratch_buffer_to_string());
		scratch_buffer_pop();

		if (!value)
		{
			*problem_ref = str_printf("uses the undefined environment variable '%.*s'", len, name);
			return NULL;
		}

		scratch_buffer_append(value);
		p = end;
	}

	return scratch_buffer_copy();
}

// Expand the string in place.
static bool expand_env_json_string(JSONObject *string, const char **problem_ref)
{
	const char *problem = NULL;
	const char *expanded = expand_env_string(string->str, &problem);
	if (expanded) string->str = expanded;
	if (problem) *problem_ref = problem;
	return !problem;
}

/**
 * Expand environment variables in the strings of a project or target object, which is changed in place.
 *
 * @param target the target name, NULL for the project.
 */
static bool expand_env_in_object(const char *file, const char *target, JSONObject *json, const char **problem_ref)
{
	FOREACH_IDX(i, JSONObject *, member, json->members)
	{
		const char *key = json->keys[i];
		if (str_findlist(key, ELEMENTLEN(env_unexpanded_keys), env_unexpanded_keys) >= 0) continue;
		const char *problem = NULL;
		if (member->type == J_STRING)
		{
			expand_env_json_string(member, &problem);
		}
		else if (member->type == J_ARRAY)
		{
			FOREACH(JSONObject *, element, member->elements)
			{
				if (element->type != J_STRING) continue;
				if (!expand_env_json_string(element, &problem)) break;
			}
		}
		if (problem)
		{
			*problem_ref = target
				? str_printf("Error reading %s: '%s' in '%s' %s.", file, key, target, problem)
				: str_printf("Error reading %s: '%s' %s.", file, key, problem);
			return false;
		}
	}
	return true;
}

static void project_add_target(BuildParseContext context, Project *project, BuildTarget *default_target, JSONObject *json,
                               const char *type, TargetType target_type)
{
	ASSERT(json->type == J_OBJECT);
	BuildTarget *target = CALLOCS(BuildTarget);
	*target = *default_target;
	duplicate_prop(&target->args);
	duplicate_prop(&target->csource_dirs);
	duplicate_prop(&target->csources);
	duplicate_prop(&target->cinclude_dirs);
	duplicate_prop(&target->exec);
	duplicate_prop(&target->env);
	duplicate_prop(&target->feature_list);
	duplicate_prop(&target->sources);
	duplicate_prop(&target->source_dirs);
	duplicate_prop(&target->test_source_dirs);
	duplicate_prop(&target->libdirs);
	duplicate_prop(&target->libs);
	duplicate_prop(&target->linker_libdirs);
	duplicate_prop(&target->linker_libs);
	duplicate_prop(&target->link_args);

	BuildParseContext target_context = { context.file, str_printf("%s %s", type, context.target), false };
	// An undefined variable is only an error if the target is used, so loading the target is skipped.
	target->env_expand_error = NULL;
	bool valid_expansion = expand_env_in_object(context.file, context.target, json, &target->env_expand_error);
	if (!valid_expansion) goto ADD;
	const char *template_ref = get_optional_string(target_context, json, "template");
	if (template_ref)
	{
		// Target-local dependencies and dependency-search-paths are needed to find the template.
		// Other target-local settings are intentionally loaded after the template so they override it.
		const char **default_libdirs = target->libdirs;
		const char **default_libs = target->libs;
		APPEND_STRING_LIST(&target->libdirs, "dependency-search-paths");
		APPEND_STRING_LIST(&target->libs, "dependencies");
		convert_library_paths_to_plain_library_names(target->libs);
		const char *manifest_path = NULL;
		JSONObject *template_json = resolve_template(target, template_ref, &manifest_path);
		target->libdirs = default_libdirs;
		target->libs = default_libs;
		BuildParseContext template_context = { manifest_path, str_printf("template '%s'", template_ref), true };
		load_into_build_target(template_context, template_json, target);
	}
ADD:;
	vec_add(project->targets, target);
	target->name = context.target;
	target->type = target_type;
	FOREACH(BuildTarget *, other_target, project->targets)
	{
		if (other_target == target) continue;
		if (strcmp(other_target->name, target->name) == 0)
		{
			error_exit("More %s contained more than one target with the name %s. Please make all target names unique.", context.file, target->name);
		}
	}
	if (valid_expansion) load_into_build_target(target_context, json, target);
}

static BuildTarget *project_find_target(Project *project, const char *name)
{
	FOREACH(BuildTarget *, target, project->targets)
	{
		if (str_eq(target->name, name)) return target;
	}
	return NULL;
}

static void project_add_targets(const char *filename, Project *project, JSONObject *project_data)
{
	ASSERT(project_data->type == J_OBJECT);

	BuildTarget default_target = default_build_target;
	const char *problem = NULL;
	if (!expand_env_in_object(filename, NULL, project_data, &problem)) error_exit("%s", problem);
	load_into_build_target((BuildParseContext) { .file = filename }, project_data, &default_target);
	JSONObject *targets_json = json_map_get(project_data, "targets");
	if (!targets_json) error_exit("No targets found in project.");
	if (targets_json->type != J_OBJECT) error_exit("'targets' did not contain map of targets.");
	FOREACH_IDX(i, JSONObject *, object, targets_json->members)
	{
		const char *key = targets_json->keys[i];
		if (object->type != J_OBJECT) error_exit("Invalid data in target '%s'", key);
		BuildParseContext context = { filename, key, false };
		int type = get_valid_string_setting(context, object, "type", target_types, 0, ELEMENTLEN(target_types), "a target type like 'executable' or 'static-lib'");
		if (type < 0) error_exit("Target %s did not contain 'type' key.", key);
		project_add_target(context, project, &default_target, object, target_desc[type], type);
	}
	FOREACH(BuildTarget *, target, project->targets)
	{
		FOREACH(const char *, dependency, target->depends_on)
		{
			if (!project_find_target(project, dependency))
			{
				error_exit("Error reading %s: target '%s' depends on target '%s', which does not exist.", filename, target->name, dependency);
			}
		}
	}
}

static bool is_listed(const char **list, const char *name)
{
	return str_findlist(name, vec_size(list), list) >= 0;
}

static void add_dependency_order(const char *filename, Project *project, BuildTarget *target, const char ***path_ref, const char ***order_ref)
{
	FOREACH(const char *, name, target->depends_on)
	{
		if (is_listed(*path_ref, name))
		{
			scratch_buffer_clear();
			FOREACH(const char *, path_name, *path_ref)
			{
				scratch_buffer_printf("%s -> ", path_name);
			}
			scratch_buffer_append(name);
			error_exit("Error reading %s: circular 'depends-on': %s.", filename, scratch_buffer_to_string());
		}
		if (is_listed(*order_ref, name)) continue;
		vec_add(*path_ref, name);
		add_dependency_order(filename, project, project_find_target(project, name), path_ref, order_ref);
		vec_pop(*path_ref);
		vec_add(*order_ref, name);
	}
}

/**
 * The targets that must be built before the target, in the order they should be built.
 * Targets are built in the order they are listed in 'depends-on', after their own 'depends-on' targets,
 * and each target is only listed once.
 *
 * @return the names of the targets, not including the target itself.
 */
const char **project_dependency_order(const char *filename, Project *project, BuildTarget *target)
{
	const char **path = NULL;
	const char **order = NULL;
	vec_add(path, target->name);
	add_dependency_order(filename, project, target, &path, &order);
	return order;
}


/**
 * Select the project target. This may be given a target, if so it is looked for.
 * If the project has no targets, or the optional target can't be found, issue an error.
 *
 * @param project the project to look in.
 * @param optional_target the selected target, may be NULL.
 * @param compiler_command the command used.
 * @return the target if one is provided, otherwise the default target.
 */
BuildTarget *project_select_target(const char *filename, Project *project, const char *optional_target, CompilerCommand compiler_command)
{
	if (!vec_size(project->targets))
	{
		error_exit("No targets could be found in %s. Please define at least one target, for example an 'executable' and try again.", filename);
	}
	if (!optional_target)
	{
		BuildTarget *best = NULL;
		FOREACH(BuildTarget *, target, project->targets)
		{
			switch (target->type)
			{
				case TARGET_TYPE_BENCHMARK:
					if (compiler_command == COMMAND_BENCHMARK) return target;
					if (compiler_command == COMMAND_TEST) continue; // Not compatible
					break;
				case TARGET_TYPE_TEST:
					if (compiler_command == COMMAND_TEST) return target;
					if (compiler_command == COMMAND_BENCHMARK) continue; // Not compatible
					break;
				case TARGET_TYPE_DYNAMIC_LIB:
				case TARGET_TYPE_STATIC_LIB:
				case TARGET_TYPE_OBJECT_FILES:
					if (compiler_command == COMMAND_RUN) continue; // Not compatible
					return target;
				case TARGET_TYPE_PREPARE:
					if (compiler_command == COMMAND_BUILD) break;
					if (compiler_command == COMMAND_RUN) break; // Can be used but isn't the default
					continue; // Only compatible with build and dist
				case TARGET_TYPE_SOURCE_LIB:
					if (compiler_command == COMMAND_BUILD) return target;
					continue; // Only compatible with build and dist
				case TARGET_TYPE_EXECUTABLE:
					return target;
			}
			if (!best) best = target;
		}
		return best ? best : project->targets[0];
	}
	BuildTarget *found = project_find_target(project, optional_target);
	if (found) return found;
	error_exit("No build target named '%s' was found in %s. Was it misspelled?", optional_target, filename);
	UNREACHABLE
}

/**
 * Locate the project file upwards from the working directory, change to its directory and parse it.
 *
 * @return the project, or NULL with the reason in problem_ref.
 */
static JSONObject *project_json_try_load(const char **filename_ref, const char **problem_ref)
{
	if (!file_find_top_dir())
	{
		*problem_ref = str_printf("The root build directory containing %s could not be found. Did you use the correct directory?", PROJECT_JSON);
		return NULL;
	}
	const char *filename = *filename_ref = file_exists(PROJECT_JSON5) ? PROJECT_JSON5 : PROJECT_JSON;

	size_t size;
	char *read = file_read_all(filename, &size);

	JsonParser parser;
	json_init_string(&parser, read);
	JSONObject *json = json_parse(&parser);

	if (parser.error_message)
	{
		*problem_ref = str_printf("Error on line %d reading '%s':'%s'", parser.line, filename, parser.error_message);
		return NULL;
	}
	if (!json || json->type != J_OBJECT)
	{
		*problem_ref = str_printf("Expected a map of targets in '%s'.", filename);
		return NULL;
	}
	return json;
}

JSONObject *project_json_load(const char **filename_ref)
{
	const char *problem = NULL;
	JSONObject *json = project_json_try_load(filename_ref, &problem);
	if (!json) error_exit("%s", problem);
	return json;
}

/**
 * Check whether the project containing the working directory has a target with the name.
 * The working directory is left unchanged, and a missing project or one that does not parse has no targets.
 */
bool project_has_target(const char *name)
{
	char cwd[PATH_MAX + 1];
	if (!getcwd(cwd, PATH_MAX)) error_exit("Failed to store path.");
	const char *filename;
	const char *problem;
	JSONObject *json = project_json_try_load(&filename, &problem);
	JSONObject *targets = json ? json_map_get(json, "targets") : NULL;
	bool found = targets && targets->type == J_OBJECT && str_findlist(name, vec_size(targets->keys), targets->keys) >= 0;
	if (!dir_change(cwd)) error_exit("Failed to return to the directory '%s'.", cwd);
	return found;
}

Project *project_load(const char **filename_ref)
{
	Project *project = CALLOCS(Project);
	JSONObject *json = project_json_load(filename_ref);
	project_add_targets(*filename_ref, project, json);
	return project;
}
