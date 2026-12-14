#include "build/build.h"
#include "build/watch.h"
#include "compiler/compiler.h"
#include "compiler_tests/tests.h"
#include "utils/lib.h"
#include <compiler_tests/benchmark.h>

#ifdef __OpenBSD__
#include <sys/resource.h>
#endif
#if PLATFORM_WINDOWS
extern bool SetConsoleCP(uint32_t codepage);
extern bool SetConsoleOutputCP(uint32_t codepage);
#endif
#ifdef __linux__
#include <signal.h>
#endif

bool debug_log = false;

jmp_buf on_error_jump;

NORETURN void exit_compiler(int exit_value)
{
	ASSERT(exit_value != 0);
	longjmp(on_error_jump, exit_value);
}

static void cleanup(void)
{
	// Must run before the memory is released: the paths live in the arena.
	dir_delete_registered();
	symtab_destroy();
	memory_release();
}

#ifdef __linux__
NORETURN void segfault_handler(int signal)
{
	FATAL_ERROR("Segmentation Fault");
}
#endif

const char *compiler_exe_name;

int main_real(int argc, const char *argv[])
{
	srand((unsigned int)time(NULL));
	compiler_exe_name = argv[0];
#if PLATFORM_WINDOWS
	// Set the console input and output codepage to utf8 to handle utf8 text correctly
	SetConsoleCP(65001);
	SetConsoleOutputCP(65001);
#endif
#ifdef __linux__
	signal(SIGSEGV, segfault_handler);
#endif
	bench_begin();

	// Setjmp will allow us to add things like fuzzing with
	// easy restarts.
	int result = setjmp(on_error_jump);
	if (result)
	{
		cleanup();
		if (result == COMPILER_SUCCESS_EXIT) result = EXIT_SUCCESS;
		return result;
	}

	// Memory must be handled here
	long long max_mem = 0;
	for (int i = 0; i < argc; i++)
	{
		if (str_eq(argv[i], "--max-mem") && i < argc - 1)
		{
			max_mem = atoll(argv[i + 1]);
			if (max_mem) max_mem = next_highest_power_of_2(max_mem);
			break;
		}
	}
	// First setup memory
	memory_init(max_mem);

	// Parse arguments.
	BuildOptions build_options = parse_arguments(argc, argv);
	if (build_options.watch)
	{
		int status = watch_build(&build_options, argc, argv);
		cleanup();
		return status;
	}

	// Init the compiler
	compiler_init(&build_options);

	switch (build_options.command)
	{
		case COMMAND_PRINT_SYNTAX:
			print_syntax(&build_options);
			break;
		case COMMAND_INIT:
			create_project(&build_options);
			break;
		case COMMAND_INIT_LIB:
			create_library(&build_options);
			break;
		case COMMAND_UNIT_TEST:
			compiler_tests();
			break;
		case COMMAND_COMPILE:
		case COMMAND_COMPILE_ONLY:
		case COMMAND_COMPILE_RUN:
		case COMMAND_DYNAMIC_LIB:
		case COMMAND_STATIC_LIB:
		case COMMAND_SOURCE_LIB:
		case COMMAND_COMPILE_BENCHMARK:
		case COMMAND_COMPILE_TEST:
			compile_target(&build_options);
			break;
		case COMMAND_DOCGEN:
			if (build_options.is_project)
			{
				compile_file_list(&build_options);
			}
			else
			{
				compile_target(&build_options);
			}
			break;
		case COMMAND_CLEAN:
			compile_clean(&build_options);
			break;
		case COMMAND_VENDOR_FETCH:
			vendor_fetch(&build_options);
			break;
		case COMMAND_FETCH:
			fetch(&build_options);
			break;
		case COMMAND_FETCH_INFO:
			fetch_info(&build_options);
			break;
		case COMMAND_FETCH_LIST:
			fetch_list(&build_options);
			break;
		case COMMAND_CLEAN_RUN:
		case COMMAND_BUILD:
		case COMMAND_RUN:
		case COMMAND_DIST:
		case COMMAND_BENCHMARK:
		case COMMAND_TEST:
			compile_file_list(&build_options);
			break;
		case COMMAND_PROJECT:
			switch (build_options.project_options.command)
			{
				case SUBCOMMAND_VIEW:
					view_project(&build_options);
					break;
				case SUBCOMMAND_ADD:
					add_target_project(&build_options);
					break;
				case SUBCOMMAND_FETCH:
					fetch_project(&build_options);
					break;
				case SUBCOMMAND_MISSING:
					break;
			}
			break;
		case COMMAND_FETCH_SDK:
		{
			fetch_sdk(&build_options);
			break;
		}
		case COMMAND_MISSING:
			UNREACHABLE
	}

	cleanup();
	return 0;
}

#if (_MSC_VER)

int wmain(int argc, const uint16_t *argv[])
{
	char **args = cmalloc(sizeof(void *) * (unsigned)argc);
	for (int i = 0; i < (int)argc; i++)
	{
		args[i] = win_utf16to8(argv[i]);
	}
	return main_real(argc, (const char **)args);
}

#else

int main(int argc, const char *argv[]) { return main_real(argc, argv); }

#endif
