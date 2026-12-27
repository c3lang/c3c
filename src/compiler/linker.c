#include "compiler_internal.h"
#include "../utils/whereami.h"
#if LLVM_AVAILABLE
#include "c3_llvm.h"
#endif

#if PLATFORM_POSIX
#include <glob.h>
#endif

static const char *quote_arg = "\"";
static const char *concat_arg = ":";
static const char *concat_quote_arg = "+";
static const char *concat_file_arg = "/";
#define add_quote_arg(arg_) do { vec_add(*args_ref, quote_arg); vec_add(*args_ref, (arg_)); } while(0)
#define add_plain_arg(arg_) vec_add(*args_ref, (arg_))
#define add_concat_file_arg(arg_, arg2_) do { vec_add(*args_ref, concat_file_arg); vec_add(*args_ref, (arg_)); vec_add(*args_ref, (arg2_)); } while(0)
#define add_concat_arg(arg_, arg2_) do { vec_add(*args_ref, concat_arg); vec_add(*args_ref, (arg_)); vec_add(*args_ref, (arg2_)); } while(0)
#define add_concat_quote_arg(arg_, arg2_) do { vec_add(*args_ref, concat_quote_arg); vec_add(*args_ref, (arg_)); vec_add(*args_ref, (arg2_)); } while(0)


static char *assemble_linker_command(const char **args, bool extra_quote);
static int assemble_link_arguments(const char **arguments, int len);

static inline bool is_no_pie(RelocModel reloc)
{
	return reloc == RELOC_NONE;
}
static inline bool is_pie(RelocModel reloc)
{
	return reloc == RELOC_BIG_PIE || reloc == RELOC_SMALL_PIE;
}

static const char *ld_target(ArchType arch_type)
{
	switch (arch_type)
	{
		case ARCH_TYPE_X86_64:
			return "elf_x86_64";
		case ARCH_TYPE_X86:
			return "elf_i386";
		case ARCH_TYPE_AARCH64:
			return "aarch64elf";
		case ARCH_TYPE_RISCV32:
			return "elf32lriscv";
		case ARCH_TYPE_RISCV64:
			return "elf64lriscv";
		default:
			error_exit("Architecture currently not available for cross linking.");
	}
	UNREACHABLE
}

static const char *win_subsystem_name(WinSubsystem subsystem)
{
	switch (subsystem)
	{
		case WIN_SUBSYSTEM_WINDOWS:
			return "WINDOWS";
		case WIN_SUBSYSTEM_NATIVE:
			return "NATIVE";
		case WIN_SUBSYSTEM_POSIX:
			return "POSIX";
		case WIN_SUBSYSTEM_BOOT_APPLICATION:
			return "BOOT_APPLICATION";
		case WIN_SUBSYSTEM_EFI_APPLICATION:
			return "EFI_APPLICATION";
		case WIN_SUBSYSTEM_EFI_BOOT_SERVICE_DRIVER:
			return "EFI_BOOT_SERVICE_DRIVER";
		case WIN_SUBSYSTEM_EFI_ROM:
			return "EFI_ROM";
		case WIN_SUBSYSTEM_EFI_RUNTIME_DRIVER:
			return "EFI_RUNTIME_DRIVER";
		case WIN_SUBSYSTEM_CONSOLE:
		default:
			return "CONSOLE";
	}
}

static void linker_setup_windows(const char ***args_ref, Linker linker_type UNUSED, const char *output_file)
{
	add_concat_arg("/SUBSYSTEM:", win_subsystem_name(compiler.build.win.subsystem));
	if (link_libc()) linking_add_link(&compiler.linking, "dbghelp");
	add_plain_arg(compiler.platform.arch == ARCH_TYPE_ARM ? "/MACHINE:ARM" : compiler.platform.arch == ARCH_TYPE_AARCH64 ? "/MACHINE:ARM64" 
		: compiler.platform.arch == ARCH_TYPE_X86 ? "/MACHINE:X86" : "/MACHINE:X64");
	const char *suffix = NULL;
	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_ARM: suffix = "arm"; break;
		case ARCH_TYPE_AARCH64: suffix = "arm64"; break;
		case ARCH_TYPE_X86_64: suffix = "x64"; break;
		case ARCH_TYPE_X86: suffix = "x86"; break;
		default: break;
	}
	bool is_debug = false;
	switch (compiler.build.debug_info)
	{
		case DEBUG_INFO_NOT_SET:
			break;
		case DEBUG_INFO_NONE:
			add_plain_arg("/DEBUG:NONE");
			break;
		case DEBUG_INFO_LINE_TABLES:
		case DEBUG_INFO_FULL:
			add_plain_arg("/DEBUG:FULL");
			is_debug = true;
			break;
		default:
			UNREACHABLE_VOID
	}
	if (!link_libc()) return;
	bool link_with_dynamic_debug_libc = true;
#if !PLATFORM_WINDOWS
	// The debug version of libc is usually not available on target machines,
	// so we do not link with debug dll versions of libc.
	link_with_dynamic_debug_libc = false;
#endif
	WinCrtLinking crt_linking = compiler.build.win.crt_linking;
	FOREACH(Library *, library, compiler.build.library_list)
	{
		WinCrtLinking wincrt = library->target_used->win_crt;
		if (wincrt == WIN_CRT_DEFAULT || wincrt == crt_linking) continue;
		if (crt_linking != WIN_CRT_DEFAULT)
		{
			WARNING("Mismatch between CRT linking in library %s and previously selected type.", library->dir);
			continue;
		}
		crt_linking = wincrt;
	}

	if (!compiler.build.win.sdk && !compiler.build.win.vs_dirs)
	{
		const char *path = suffix ? windows_cross_compile_library(suffix) : NULL;
		if (!path && !windows_get_sdk())
		{
			const char **auto_archs = NULL;
			if (suffix) vec_add(auto_archs, suffix);
			BuildOptions options = {
				.verbosity_level = (compiler.build.silent || compiler.build.quiet) ? -1 : 0,
				.fetch_accept_license = false,
				.fetch_sdk_archs = auto_archs,
			};
			fetch_winsdk(&options);
			path = suffix ? windows_cross_compile_library(suffix) : NULL;
		}
		// Note that path here may be allocated on the string scratch buffer.
		if (path)
		{
			if (!compiler.build.quiet && !compiler.build.silent)
			{
				OUTF("Using MSVC SDK at: %s\n", path);
			}

			if (suffix)
			{
				char *full_path = file_append_path(path, suffix);
				if (file_exists(full_path))
				{
					compiler.build.win.sdk = full_path;
					// If we only use the msvc cross compile on windows, we
					// avoid linking with dynamic debug dlls.
					link_with_dynamic_debug_libc = false;
				}
			}
		}
	}
	if (compiler.build.win.def)
	{
		add_concat_quote_arg("/def:", compiler.build.win.def);
	}
	if (compiler.build.win.sdk)
	{
		add_concat_quote_arg("/LIBPATH:", compiler.build.win.sdk);
	}
	else
	{
		if (compiler.build.win.vs_dirs)
		{
			const char *c = strstr(compiler.build.win.vs_dirs, ";");
			int len = (int)(c - compiler.build.win.vs_dirs);
			if (!c || !len) error_exit("''win-vs-dirs' override was invalid.");
			char *um = str_printf("%.*s\\um\\%s", len, compiler.build.win.vs_dirs, suffix);
			char *ucrt = str_printf("%.*s\\ucrt\\%s", len, compiler.build.win.vs_dirs, suffix);
			c++;
			if (!file_is_dir(um) || !file_is_dir(ucrt) || !file_is_dir(c))
			{
				error_exit("''win-vs-dirs' override paths were not valid.");
			}
			add_concat_quote_arg("/LIBPATH:", um);
			add_concat_quote_arg("/LIBPATH:", ucrt);
			add_concat_quote_arg("/LIBPATH:", c);
		}
		else
		{
			WindowsSDK *windows_sdk = windows_get_sdk();
			if (!windows_sdk) error_exit("Windows applications cannot be cross compiled without --win-sdk.");

			if (!file_is_dir(windows_sdk->vs_library_path)) error_exit("Failed to find windows sdk.");

			char *um = str_printf("%s\\um\\%s", windows_sdk->windows_sdk_path, suffix);
			char *ucrt = str_printf("%s\\ucrt\\%s", windows_sdk->windows_sdk_path, suffix);

			add_concat_quote_arg("/LIBPATH:", um);
			add_concat_quote_arg("/LIBPATH:", ucrt);
			add_concat_quote_arg("/LIBPATH:", windows_sdk->vs_library_path);
		}
	}

	// Link sanitizer runtime libraries
	const char *compiler_path = find_executable_path();
	const char *asan_dll_src_path = file_append_path(compiler_path, "c3c_rt/clang_rt.asan_dynamic-x86_64.dll");
	const char *output_dir = "";
	if (compiler.build.output_dir)
	{
		output_dir = compiler.build.output_dir;
	}
	else
	{
		char *filename;
		file_namesplit(output_file, &filename, (char**)&output_dir);
	}
	const char *asan_dll_dst_path = file_append_path(output_dir, "clang_rt.asan_dynamic-x86_64.dll");
	file_delete_file(asan_dll_dst_path);
	if (compiler.build.feature.sanitize_address)
	{
		if (crt_linking == WIN_CRT_STATIC)
		{
			// This path is now unreachable due to the check in compiler.c
			add_concat_file_arg(compiler_path, "c3c_rt/clang_rt.asan-x86_64.lib");
		}
		else
		{
			add_concat_file_arg(compiler_path, "c3c_rt/clang_rt.asan_dynamic-x86_64.lib");
			add_concat_file_arg(compiler_path, "c3c_rt/clang_rt.asan_dynamic_runtime_thunk-x86_64.lib");
			DEBUG_LOG("Copying '%s' to '%s'\n", asan_dll_src_path, asan_dll_dst_path);
			file_copy_file(asan_dll_src_path, asan_dll_dst_path, true);
		}
	}

	linking_add_link(&compiler.linking, "kernel32");
	linking_add_link(&compiler.linking, "ntdll");
	linking_add_link(&compiler.linking, "user32");
	linking_add_link(&compiler.linking, "shell32");
	linking_add_link(&compiler.linking, "shlwapi");
	linking_add_link(&compiler.linking, "ws2_32");
	linking_add_link(&compiler.linking, "legacy_stdio_definitions");

	// Windows ARM64 has setjmpex instead of setjmp and intrinsic_setjmp
	if (compiler.platform.arch == ARCH_TYPE_AARCH64)
	{
		add_plain_arg("/alternatename:_setjmp=_setjmpex");
		add_plain_arg("/alternatename:__intrinsic_setjmp=_setjmpex");
	}
	// Do not link any.
	if (crt_linking == WIN_CRT_NONE) return;

	if (crt_linking == WIN_CRT_DEFAULT)
	{
		// When cross compiling we might not have the relevant debug libraries.
		// if so, then exclude them.
		crt_linking = is_debug && link_with_dynamic_debug_libc ? WIN_CRT_DYNAMIC_DEBUG : WIN_CRT_DYNAMIC;
	}

	if (crt_linking == WIN_CRT_STATIC_DEBUG)
	{
		linking_add_link(&compiler.linking, "libucrtd");
		linking_add_link(&compiler.linking, "libvcruntimed");
		linking_add_link(&compiler.linking, "libcmtd");
		linking_add_link(&compiler.linking, "libcpmtd");
	}
	else if (crt_linking == WIN_CRT_STATIC)
	{
		linking_add_link(&compiler.linking, "libucrt");
		linking_add_link(&compiler.linking, "libvcruntime");
		linking_add_link(&compiler.linking, "libcmt");
		linking_add_link(&compiler.linking, "libcpmt");
	}
	else if (crt_linking == WIN_CRT_DYNAMIC_DEBUG)
	{
		linking_add_link(&compiler.linking, "ucrtd");
		linking_add_link(&compiler.linking, "vcruntimed");
		linking_add_link(&compiler.linking, "msvcrtd");
		linking_add_link(&compiler.linking, "msvcprtd");
	}
	else
	{
		linking_add_link(&compiler.linking, "ucrt");
		linking_add_link(&compiler.linking, "vcruntime");
		linking_add_link(&compiler.linking, "msvcrt");
		linking_add_link(&compiler.linking, "msvcprt");
	}

	add_plain_arg("/NOLOGO");
}

static void _linker_setup_darwin_version(const char ***args_ref, DarwinSDK *sdk, const char *min_version, const char *sdk_version)
{
	if (min_version)
	{
		add_plain_arg(min_version);
	}
	else
	{
		add_plain_arg(str_printf("%d.%d.0", sdk->min_deploy_target.major, sdk->min_deploy_target.minor));
	}
	if (sdk_version)
	{
		add_plain_arg(sdk_version);
	}
	else
	{
		add_plain_arg(str_printf("%d.%d", sdk->deploy_target.major, sdk->deploy_target.minor));
	}

}
static void linker_setup_darwin(const char ***args_ref, Linker linker_type)
{
	bool is_ios = compiler.platform.os == OS_TYPE_IOS;
	bool is_macos = !is_ios;
	if (linker_type == LINKER_CC)
	{
		add_plain_arg("-target");
		add_plain_arg(compiler.platform.target_triple);
		add_plain_arg("-isysroot");
		add_quote_arg(is_ios ? compiler.build.ios.sysroot : compiler.build.macos.sysroot);
		if (strip_unused() && compiler.build.type == TARGET_TYPE_EXECUTABLE) add_plain_arg("-Wl,-dead_strip");
		return;
	}
	add_plain_arg("-arch");
	add_plain_arg(arch_to_linker_arch(compiler.platform.arch));
	if (strip_unused() && compiler.build.type == TARGET_TYPE_EXECUTABLE)
	{
		add_plain_arg("-no_exported_symbols");
		add_plain_arg("-dead_strip");
	}

	// Skip if no libc.
	if (!link_libc()) return;
	if (!compiler.build.macos.sdk && is_macos)
	{
		error_exit("Cannot crosslink MacOS without providing --macos-sdk.");
	}
	if (!compiler.build.ios.sdk && is_ios)
	{
		error_exit("Cannot crosslink iOS without providing --ios-sdk.");
	}
	linking_add_link(&compiler.linking, "System");
	if (compiler.linking.link_math && is_macos) linking_add_link(&compiler.linking, "m");
	add_plain_arg("-syslibroot");
	add_quote_arg(is_ios ? compiler.build.ios.sysroot : compiler.build.macos.sysroot);
	if (is_no_pie(compiler.platform.reloc_model) && compiler.platform.os != OS_TYPE_IOS) add_plain_arg("-no_pie");
	if (is_pie(compiler.platform.reloc_model) || compiler.platform.os == OS_TYPE_IOS) add_plain_arg("-pie");
	add_plain_arg("-platform_version");
	if (compiler.platform.os == OS_TYPE_IOS)
	{
		if (compiler.build.ios.simulator)
		{
			add_plain_arg("ios-simulator");
		}
		else
		{
			add_plain_arg("ios");
		}
		_linker_setup_darwin_version(args_ref, compiler.build.ios.sdk, compiler.build.ios.min_version, compiler.build.ios.sdk_version);
	}
	else
	{
		add_plain_arg("macos");
		_linker_setup_darwin_version(args_ref, compiler.build.macos.sdk, compiler.build.macos.min_version, compiler.build.macos.sdk_version);
	}
}

static const char *find_bsd_crt(void)
{
	if (compiler.build.bsd_sysroot)
	{
		const char *sysroot_usr_lib = file_append_path(compiler.build.bsd_sysroot, "usr/lib");
		if (file_exists(file_append_path(sysroot_usr_lib, "crt1.o")) || file_exists(file_append_path(sysroot_usr_lib, "crt0.o")))
		{
			return sysroot_usr_lib;
		}
		if (file_exists(file_append_path(compiler.build.bsd_sysroot, "crt1.o")) || file_exists(file_append_path(compiler.build.bsd_sysroot, "crt0.o")))
		{
			return compiler.build.bsd_sysroot;
		}
		return NULL;
	}
	if (file_exists("/usr/lib/crt1.o") || file_exists("/usr/lib/crt0.o"))
	{
		if (file_exists("/usr/lib/crtbegin.o") || file_exists("/usr/lib/crtend.o"))
		{
			return "/usr/lib/";
		}
	}
	return NULL;
}

static const char *find_arch_glob_path(const char *glob_path, int file_len)
{
#if PLATFORM_POSIX
	glob_t globbuf;
	if (!glob(glob_path, 0, NULL, &globbuf))
	{
		for (int i = 0; i < (int)globbuf.gl_pathc; i++)
		{
			const char *path = globbuf.gl_pathv[i];
			// Avoid qemu problems
			if (compiler.platform.arch != ARCH_TYPE_RISCV64
			    && compiler.platform.arch != ARCH_TYPE_RISCV32
			    && strstr(path, "riscv")) continue;
			size_t len = strlen(path);
			ASSERT(len > (size_t)file_len);
			const char *res = str_copy(path, len - file_len);
			globfree(&globbuf);
			return res;
		}
		globfree(&globbuf);
	}
#endif
	return NULL;
}

static const char *get_linux_crt_arch_glob(void)
{
	bool musl = compiler.build.linuxpaths.libc == LINUX_LIBC_MUSL;
	switch (compiler.build.arch_os_target)
	{
		case LINUX_X64:
			return musl ? "/usr/lib/x86_64*musl*/crt1.o" : "/usr/lib/x86_64*linux*/crt1.o";
		case LINUX_X86:
			return musl ? "/usr/lib/i686*musl*/crt1.o" : "/usr/lib/i686*linux*/crt1.o";
		case LINUX_AARCH64:
			return musl ? "/usr/lib/aarch64*musl*/crt1.o" : "/usr/lib/aarch64*linux*/crt1.o";
		case LINUX_RISCV32:
			return musl ? "/usr/lib/riscv32*musl*/crt1.o" : "/usr/lib/riscv32*linux*/crt1.o";
		case LINUX_RISCV64:
			return musl ? "/usr/lib/riscv64*musl*/crt1.o" : "/usr/lib/riscv64*linux*/crt1.o";
		default:
			return musl ? "/usr/lib/*musl*/crt1.o" : "/usr/lib/*/crt1.o";
	}
}

static const char *get_linux_crt_begin_arch_glob(void)
{
	bool musl = compiler.build.linuxpaths.libc == LINUX_LIBC_MUSL;
	switch (compiler.build.arch_os_target)
	{
		case LINUX_X64:
			return musl ? "/usr/lib/gcc/x86_64*musl*/*/crtbegin.o" : "/usr/lib/gcc/x86_64*linux*/*/crtbegin.o";
		case LINUX_X86:
			return musl ? "/usr/lib/gcc/i686*musl*/*/crtbegin.o" : "/usr/lib/gcc/i686*linux*/*/crtbegin.o";
		case LINUX_AARCH64:
			return musl ? "/usr/lib/gcc/aarch64*musl*/*/crtbegin.o" : "/usr/lib/gcc/aarch64*linux*/*/crtbegin.o";
		case LINUX_RISCV32:
			return musl ? "/usr/lib/gcc/riscv32*musl*/*/crtbegin.o" : "/usr/lib/gcc/riscv32*linux*/*/crtbegin.o";
		case LINUX_RISCV64:
			return musl ? "/usr/lib/gcc/riscv64*musl*/*/crtbegin.o" : "/usr/lib/gcc/riscv64*linux*/*/crtbegin.o";
		default:
			return musl ? "/usr/lib/gcc/*musl*/*/crtbegin.o" : "/usr/lib/gcc/*/*/crtbegin.o";
	}
}

static const char *find_linux_crt(void)
{
	if (compiler.build.linuxpaths.crt) return compiler.build.linuxpaths.crt;

	bool is_musl = compiler.build.linuxpaths.libc == LINUX_LIBC_MUSL;

	if (is_musl)
	{
		if (file_exists("/usr/lib/musl/lib/crt1.o"))
		{
			INFO_LOG("Found musl crt at /usr/lib/musl/lib/");
			return "/usr/lib/musl/lib/";
		}
	}

	const char *arch_glob_path = get_linux_crt_arch_glob();

	if (compiler.platform.arch == ARCH_TYPE_RISCV64 || compiler.platform.arch == ARCH_TYPE_RISCV32)
	{
		const char *is_64 = compiler.platform.arch == ARCH_TYPE_RISCV64 ? "64" : "32";
		char *p1 = str_printf("/usr/*riscv%s*linux*/usr/lib/crt1.o", is_64);
		const char *path = find_arch_glob_path(p1, 6);
		if (path)
		{
			INFO_LOG("Found crt at %s", path);
			return path;
		}

		char *p2 = str_printf("/usr/lib/riscv%s*linux*/crt1.o", is_64);
		path = find_arch_glob_path(p2, 6);
		if (path)
		{
			INFO_LOG("Found crt at %s", path);
			return path;
		}
	}
	else
	{
		const char *path = find_arch_glob_path(arch_glob_path, 6);
		if (path)
		{
			INFO_LOG("Found crt at %s", path);
			return path;
		}
	}

	bool is_host_arch = compiler.platform.arch == target_host_arch();

	if (is_host_arch)
	{
		const char *arch_linux_crt1_path = "/usr/lib/crt1.o";
		const char *arch_linux_64_crt1_path = "/usr/lib64/crt1.o";

		// If we are looking for musl, we don't want to pick up /usr/lib/crt1.o unless there are no other options,
		// or if we're on a pure musl system (like Alpine).
		// On glibc systems, /usr/lib/crt1.o is glibc.
		bool glibc_system = file_exists("/lib/libc.so.6") || file_exists("/usr/lib/libc.so.6") || file_exists("/lib64/libc.so.6") ||
		                    file_exists("/lib/x86_64-linux-gnu/libc.so.6") || file_exists("/usr/lib/x86_64-linux-gnu/libc.so.6") ||
		                    file_exists("/lib/aarch64-linux-gnu/libc.so.6") || file_exists("/usr/lib/aarch64-linux-gnu/libc.so.6");
		INFO_LOG("is_musl: %d, glibc_system: %d, is_host: %d", is_musl, glibc_system, is_host_arch);

		if (file_exists(arch_linux_crt1_path))
		{
			if (!is_musl || !glibc_system)
			{
				const char *arch_linux_path = "/usr/lib";
				INFO_LOG("Found crt at %s (arch_linux)", arch_linux_path);
				return arch_linux_path;
			}
			INFO_LOG("Skipping %s because it is probably glibc while targeting musl", arch_linux_crt1_path);
		}
		if (file_exists(arch_linux_64_crt1_path))
		{
			if (!is_musl || !glibc_system)
			{
				const char* arch_linux_path = "/usr/lib64";
				INFO_LOG("Found crt at %s (arch_linux)", arch_linux_path);
				return arch_linux_path;
			}
		}
	}

	INFO_LOG("No crt found in standard paths or via globs.");
	return NULL;
}

static const char *find_linux_crt_begin(void)
{
	if (compiler.build.linuxpaths.crtbegin) return compiler.build.linuxpaths.crtbegin;
	const char *arch_glob_path = get_linux_crt_begin_arch_glob();
	const char *path = find_arch_glob_path(arch_glob_path, 10);
	if (!path)
	{
		// Fallback for distros like openSUSE that put gcc crt files in /usr/lib64/gcc/
		if (strncmp(arch_glob_path, "/usr/lib/", 9) == 0)
		{
			char *lib64_glob = str_printf("/usr/lib64/%s", arch_glob_path + 9);
			path = find_arch_glob_path(lib64_glob, 10);
		}

		if (!path)
		{
			INFO_LOG("No crtbegin in /usr/lib/gcc/*/*/ or /usr/lib64/gcc/*/*/");
			return NULL;
		}
	}
	INFO_LOG("Found crtbegin at %s", path);
	return path;
}

static const char *find_linux_ld(void)
{
	if (compiler.platform.environment_type == ENV_TYPE_ANDROID) return "/system/ld-android.so";
	switch (compiler.build.linuxpaths.libc)
	{
		case LINUX_LIBC_MUSL:
			switch (compiler.platform.arch)
			{
				case ARCH_TYPE_ARM: return "/lib/ld-musl-arm.so.1";
				case ARCH_TYPE_ARMB: return "/lib/ld-musl-armeb.so.1";
				case ARCH_TYPE_AARCH64: return "/lib/ld-musl-aarch64.so.1";
				case ARCH_TYPE_AARCH64_BE: return "/lib/ld-musl-aarch64_be.so.1";
				case ARCH_TYPE_MIPS: return "/lib/ld-musl-mips.so.1";
				case ARCH_TYPE_MIPSEL: return "/lib/ld-musl-mipsel.so.1";
				case ARCH_TYPE_MIPS64: return "/lib/ld-musl-mips64.so.1";
				case ARCH_TYPE_MIPS64EL: return "/lib/ld-musl-mips64el.so.1";
				case ARCH_TYPE_PPC: return "/lib/ld-musl-powerpc.so.1";
				case ARCH_TYPE_PPC64: return "/lib/ld-musl-powerpc64.so.1";
				case ARCH_TYPE_RISCV32: return "/lib/ld-musl-riscv32.so.1";
				case ARCH_TYPE_RISCV64: return "/lib/ld-musl-riscv64.so.1";
				case ARCH_TYPE_X86: return "/lib/ld-musl-i386.so.1";
				case ARCH_TYPE_X86_64: return "/lib/ld-musl-x86_64.so.1";
				default: return "/lib/ld-musl-unknown.so.1"; // a placeholder for now
			}
			UNREACHABLE;
			break;
		case LINUX_LIBC_GNU:
			switch (compiler.platform.arch)
			{
				case ARCH_TYPE_ARM:
					return "/lib/ld-linux.so.3";
				case ARCH_TYPE_AARCH64:
					return "/lib/ld-linux-aarch64.so.1";
				case ARCH_TYPE_MIPS:
				case ARCH_TYPE_MIPSEL:
				case ARCH_TYPE_MIPS64:
				case ARCH_TYPE_MIPS64EL:
					return "/lib/ld-linux-mipsn8.so.1";
				case ARCH_TYPE_RISCV32:
				{
					int flen = compiler.platform.riscv.flen;
					if (flen == 8) return "/lib/ld-linux-riscv32-ilp32d.so.1";
					if (flen == 4) return "/lib/ld-linux-riscv32-ilp32f.so.1";
					return "/lib/ld-linux-riscv32-ilp32.so.1";
				}
				case ARCH_TYPE_RISCV64:
				{
					int flen = compiler.platform.riscv.flen;
					if (flen == 8) return "/lib/ld-linux-riscv64-lp64d.so.1";
					if (flen == 4) return "/lib/ld-linux-riscv64-lp64f.so.1";
					return "/lib/ld-linux-riscv64-lp64.so.1";
				}
				case ARCH_TYPE_SPARCV9:
					return "/lib/ld-linux.so.2";
				case ARCH_TYPE_X86:
					return "/lib64/ld-linux.so.2";
				case ARCH_TYPE_X86_64:
					return "/lib64/ld-linux-x86-64.so.2";
				default:
					return "/lib/ld-linux-unknown.so.2"; // another placeholder until we have all of them
			}
			FALLTHROUGH;
		default:
			UNREACHABLE;
	}
}

static void linker_setup_linux(const char ***args_ref, Linker linker_type, bool is_dylib)
{
	if (link_libc()) linking_add_link(&compiler.linking, "dl");
	if (linker_type == LINKER_CC)
	{
		if (!link_libc())
		{
			add_plain_arg("-nostdlib");
			return;
		}
		if (compiler.linking.link_math) linking_add_link(&compiler.linking, "m");
		if (compiler.build.debug_info == DEBUG_INFO_FULL)
		{
			add_plain_arg("-rdynamic");
		}
		// tcc's linker has no --gc-sections.
		if (strip_unused() && compiler.build.type == TARGET_TYPE_EXECUTABLE && !cc_is_tcc(find_c_compiler())) add_plain_arg("-Wl,--gc-sections");
		add_plain_arg("-pthread");
		return;
	}
	if (compiler.build.debug_info == DEBUG_INFO_FULL)
	{
		add_plain_arg("-export-dynamic");
	}
	bool is_exe = compiler.build.type == TARGET_TYPE_EXECUTABLE;
	if (is_exe)
	{
		if (is_pie(compiler.platform.reloc_model)) add_plain_arg("-pie");
		if (is_no_pie(compiler.platform.reloc_model)) add_plain_arg("-no-pie");
	}
	add_plain_arg("--eh-frame-hdr");
	if (!link_libc()) return;
	bool is_musl = compiler.build.linuxpaths.libc == LINUX_LIBC_MUSL;
	const char *crt_begin_dir = is_musl ? NULL : find_linux_crt_begin();
	const char *crt_dir = find_linux_crt();

	if (is_exe && strip_unused()) add_plain_arg("--gc-sections");
	if (!crt_dir || (!is_musl && !crt_begin_dir))
	{
		error_exit("Failed to find the C runtime at link time.");
	}

	add_plain_arg("-m");
	add_plain_arg(ld_target(compiler.platform.arch));
	if (link_libc())
	{
		add_plain_arg("--dynamic-linker");
		add_plain_arg(find_linux_ld());
	}

	if (is_pie_pic(compiler.platform.reloc_model))
	{
		add_concat_file_arg(crt_dir, "crti.o");
		if (!is_dylib) add_concat_file_arg(crt_dir, "Scrt1.o");
		if (!is_musl) add_concat_file_arg(crt_begin_dir, "crtbeginS.o");
		if (!is_musl) add_concat_file_arg(crt_begin_dir, "crtendS.o");
	}
	else
	{
		add_concat_file_arg(crt_dir, "crti.o");
		if (!is_dylib) add_concat_file_arg(crt_dir, "crt1.o");
		if (!is_musl) add_concat_file_arg(crt_begin_dir, "crtbegin.o");
		if (!is_musl) add_concat_file_arg(crt_begin_dir, "crtend.o");
	}
	add_concat_file_arg(crt_dir, "crtn.o");
	add_concat_quote_arg("-L", crt_dir);
	if (!is_musl) add_concat_quote_arg("-L", crt_begin_dir);

	if (compiler.platform.arch == ARCH_TYPE_RISCV64 || compiler.platform.arch == ARCH_TYPE_RISCV32)
	{
		const char *is_64 = compiler.platform.arch == ARCH_TYPE_RISCV64 ? "64" : "32";
		char *sysroot = str_printf("/usr/riscv%s-linux-gnu", is_64);
		if (file_is_dir(sysroot))
		{
			add_plain_arg(str_printf("--sysroot=%s", sysroot));
		}
		char *p1 = str_printf("/usr/riscv%s-linux-gnu/lib", is_64);
		if (file_is_dir(p1)) add_plain_arg(str_printf("-L%s", p1));
		char *p2 = str_printf("/usr/riscv%s-linux-gnu/usr/lib", is_64);
		if (file_is_dir(p2)) add_plain_arg(str_printf("-L%s", p2));
	}

	if (compiler.linking.link_math) linking_add_link(&compiler.linking, "m");
	linking_add_link(&compiler.linking, "pthread");
	if (!is_musl)
	{
		linking_add_link(&compiler.linking, "gcc");
		linking_add_link(&compiler.linking, "gcc_s");
	}
	linking_add_link(&compiler.linking, "c");
	add_plain_arg("-L/usr/lib/");
	add_plain_arg("-L/lib/");
}

static const char *android_arch_name(void)
{
	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_ARM: return "arm";
		case ARCH_TYPE_AARCH64: return "aarch64";
		case ARCH_TYPE_X86_64: return "x86_64";
		default: UNREACHABLE
	}
}

static const char *android_sysroot_lib_path(const char *api_dir_file)
{
	const char *prebuilt_dir = android_ndk_prebuilt_dir();
	scratch_buffer_clear();
	scratch_buffer_append(prebuilt_dir);
	scratch_buffer_append("/sysroot/usr/lib/");
	scratch_buffer_append(android_arch_name());
	scratch_buffer_append(compiler.platform.arch == ARCH_TYPE_ARM ? "-linux-androideabi" : "-linux-android");
	if (api_dir_file)
	{
		scratch_buffer_append_char('/');
		scratch_buffer_append_signed_int(compiler.build.android.api_version);
		if (api_dir_file[0])
		{
			scratch_buffer_append_char('/');
			scratch_buffer_append(api_dir_file);
		}
	}
	return scratch_buffer_copy();
}

// The emutls runtime (__emutls_get_address) lives in the NDK's compiler-rt builtins.
static const char *android_find_builtins(void)
{
	const char *clang_dir = file_append_path(android_ndk_prebuilt_dir(), "lib/clang");
	const char *name = str_printf("libclang_rt.builtins-%s-android.a", android_arch_name());
	if (file_is_dir(clang_dir))
	{
		const char **files = NULL;
		const char *suffixes[] = { ".a" };
		file_add_wildcard_files(&files, clang_dir, true, suffixes, 1);
		FOREACH(const char *, file, files)
		{
			char *filename;
			if (file_namesplit(file, &filename, NULL) && str_eq(filename, name)) return file;
		}
	}
	error_exit("'%s' was not found under '%s'. It is needed for thread locals below Android API %d. "
	           "Use a complete NDK with --android-ndk, or delete the cached NDK so it is fetched again.",
	           name, clang_dir, ANDROID_API_ELF_TLS);
}

static void linker_setup_android(const char ***args_ref, Linker linker_type, bool is_dylib)
{
	if (!android_uses_ndk())
	{
		linker_setup_linux(args_ref, linker_type, is_dylib);
		return;
	}
#if !defined(__linux__) && !defined(__APPLE__) && !defined(_WIN32)
	error_exit("Unsupported OS for Android host");
#endif
	// Mirrors the NDK clang driver: shared libraries use the _so crt objects and are
	// loaded into an existing process, so they get neither -pie nor a dynamic linker.
	if (!is_dylib)
	{
		if (is_no_pie(compiler.platform.reloc_model)) add_plain_arg("-no-pie");
		if (is_pie(compiler.platform.reloc_model)) add_plain_arg("-pie");
		const char *loader = compiler.platform.arch == ARCH_TYPE_ARM ? "/system/bin/linker" : "/system/bin/linker64";
		if (linker_type == LINKER_CC)
		{
			add_concat_arg("-Wl,-dynamic-linker,", loader);
		}
		else
		{
			add_plain_arg("-dynamic-linker"); add_plain_arg(loader);
		}
	}
	// 16 KB pages are 64-bit only.
	add_plain_arg("-z"); add_plain_arg(compiler.platform.arch == ARCH_TYPE_ARM ? "max-page-size=4096" : "max-page-size=16384");
	add_plain_arg("-z"); add_plain_arg("relro");

	if (linker_type == LINKER_CC)
	{
		add_plain_arg("-nostartfiles");
	}
	else
	{
		// The clang driver adds these itself when it is the linker.
		add_plain_arg("--eh-frame-hdr");
		if (compiler.platform.arch == ARCH_TYPE_AARCH64) add_plain_arg("--fix-cortex-a53-843419");
		// Crash unwinders before API 29 mishandle rosegment (NDK issue 1196).
		if (compiler.build.android.api_version < 29) add_plain_arg("--no-rosegment");
		// Packed relocations: SHT_RELR from API 30, Android's RELR tags 28-29, APS2 from 23.
		// Only lld has these; GNU ld can be a custom linker.
		const char *custom = compiler.build.linker_type == LINKER_TYPE_CUSTOM ? compiler.build.custom_linker_path : NULL;
		if (!custom || strstr(custom, "lld"))
		{
			int api = compiler.build.android.api_version;
			if (api >= 28) add_plain_arg("--pack-dyn-relocs=android+relr");
			else if (api >= 23) add_plain_arg("--pack-dyn-relocs=android");
			if (api >= 28 && api < 30) add_plain_arg("--use-android-relr-tags");
		}
	}

	add_concat_quote_arg("-L", android_sysroot_lib_path(""));
	add_concat_quote_arg("-L", android_sysroot_lib_path(NULL));
	add_quote_arg(android_sysroot_lib_path(is_dylib ? "crtbegin_so.o" : "crtbegin_dynamic.o"));
}

// Libraries and crtend go after every object and user library, as the clang driver orders
// them: crtend ends .eh_frame.
static void linker_finish_android(const char ***args_ref, bool is_dylib)
{
	if (!android_uses_ndk()) return;
	if (compiler.platform.emulated_tls) add_quote_arg(android_find_builtins());
	add_plain_arg("-ldl");
	if (compiler.linking.link_math) add_plain_arg("-lm");
	add_plain_arg("-lc");
	add_quote_arg(android_sysroot_lib_path(is_dylib ? "crtend_so.o" : "crtend_android.o"));
}

static void linker_setup_bsd(const char ***args_ref, Linker linker_type, bool is_dylib)
{
	if (linker_type == LINKER_CC)
	{
		if (compiler.linking.link_math) linking_add_link(&compiler.linking, "m");
		linking_add_link(&compiler.linking, "pthread");
		linking_add_link(&compiler.linking, "execinfo");
		if (compiler.build.bsd_sysroot) add_concat_quote_arg("--sysroot=", compiler.build.bsd_sysroot);
		if (compiler.build.debug_info == DEBUG_INFO_FULL) add_plain_arg("-rdynamic");
		// tcc's linker has no --gc-sections.
		if (strip_unused() && compiler.build.type == TARGET_TYPE_EXECUTABLE && !cc_is_tcc(find_c_compiler())) add_plain_arg("-Wl,--gc-sections");
		return;
	}
	if (compiler.build.bsd_sysroot)
	{
		add_plain_arg(str_printf("--sysroot=%s", compiler.build.bsd_sysroot));
	}
	if (is_no_pie(compiler.platform.reloc_model)) add_plain_arg("-no-pie");
	add_plain_arg("--eh-frame-hdr");
	if (!link_libc()) return;
	const char *crt_dir = find_bsd_crt();
	if (!crt_dir)
	{
		if (!compiler.build.bsd_sysroot)
		{
			error_exit("Cross-compiling to a BSD target requires a BSD sysroot. Please specify it using --bsd-sysroot.");
		}
		error_exit("Failed to find BSD C runtime at link time in the specified --bsd-sysroot: %s", compiler.build.bsd_sysroot);
	}
	if (strip_unused() && compiler.build.type == TARGET_TYPE_EXECUTABLE) add_plain_arg("--gc-sections");
	bool is_openbsd = compiler.platform.os == OS_TYPE_OPENBSD;
	bool is_netbsd = compiler.platform.os == OS_TYPE_NETBSD;
	bool is_pie_pic_mode = is_pie_pic(compiler.platform.reloc_model);
	if (is_openbsd)
	{
		if (!is_dylib) add_concat_file_arg(crt_dir, "crt0.o");
		add_concat_file_arg(crt_dir, "crtbegin.o");
		add_concat_file_arg(crt_dir, "crtend.o");
	}
	else
	{
		if (!is_openbsd) add_concat_file_arg(crt_dir, "crti.o");
		if (is_dylib || is_pie_pic_mode)
		{
			if (!is_dylib && is_pie(compiler.platform.reloc_model)) add_plain_arg("-pie");
			if (!is_dylib) add_concat_file_arg(crt_dir, is_netbsd ? "crt0.o" : "Scrt1.o");
			add_concat_file_arg(crt_dir, "crtbeginS.o");
			add_concat_file_arg(crt_dir, "crtendS.o");
		}
		else
		{
			if (!is_dylib) add_concat_file_arg(crt_dir, is_netbsd ? "crt0.o" : "crt1.o");
			add_concat_file_arg(crt_dir, "crtbegin.o");
			add_concat_file_arg(crt_dir, "crtend.o");
		}
		if (!is_openbsd) add_concat_file_arg(crt_dir, "crtn.o");
	}
	add_concat_quote_arg("-L", crt_dir);
	if (compiler.build.bsd_sysroot)
	{
		add_concat_quote_arg("-L", file_append_path(compiler.build.bsd_sysroot, "usr/lib"));
	}
	else
	{
		add_plain_arg("-L/usr/lib/");
	}
	switch (compiler.platform.os)
	{
		case OS_TYPE_NETBSD:
			add_plain_arg("--dynamic-linker=/usr/libexec/ld.elf_so");
			if (is_dylib)
			{
				add_plain_arg("--no-rosegment");
				add_plain_arg("-znorelro");
			}
			break;
		case OS_TYPE_OPENBSD:
			add_plain_arg("--dynamic-linker=/usr/libexec/ld.so");
			break;
		default:
			add_plain_arg("--dynamic-linker=/libexec/ld-elf.so.1");
	}
	linking_add_link(&compiler.linking, "c");
	if (is_openbsd)
	{
		linking_add_link(&compiler.linking, "execinfo");
	}
	else
	{
		linking_add_link(&compiler.linking, "gcc");
		linking_add_link(&compiler.linking, "gcc_s");
	}
	if (compiler.linking.link_math) linking_add_link(&compiler.linking, "m");
	add_plain_arg("-m");
	add_plain_arg(ld_target(compiler.platform.arch));
}

static void add_linked_libs(const char ***args_ref, const char **libs, bool is_win)
{
	FOREACH(const char *, lib, libs)
	{
		INFO_LOG("Linking %s", lib);
		const char *framework = str_remove_suffix(lib, ".framework");
		if (framework)
		{
			add_plain_arg("-framework");
			add_plain_arg(framework);
			continue;
		}
		if (is_win)
		{
			if (str_has_suffix(lib, ".lib"))
			{
				add_plain_arg(lib);
			}
			else
			{
				add_concat_arg(lib, ".lib");
			}
		}
		else
		{
			if (str_has_suffix(lib, ".a") || str_has_suffix(lib, ".so") ||
			    str_has_suffix(lib, ".dylib") || str_has_suffix(lib, ".tbd"))
			{
				add_plain_arg(lib);
			}
			else
			{
				add_concat_quote_arg("-l", lib);
			}
		}
	}
}

static void linker_setup_emscripten(const char ***args_ref, Linker linker_type)
{
	if (linker_type == LINKER_CC)
	{
		if (compiler.build.build_test)
		{
			// minimal 3 linker flags to make the unit test pass
			// `c3c compile-test -O1 --target emscripten -o test.js test/unit/ && node test.js`
			add_plain_arg("-pthread");
			add_plain_arg("-sSTACK_SIZE=128kb");
			add_plain_arg("-sALLOW_MEMORY_GROWTH");
		}

		if (compiler.build.build_benchmark)
		{
			add_plain_arg("-sALLOW_MEMORY_GROWTH");
		}

		// // In non-optimized builds, we may want to enable some debugging flags for Emscripten
		// if (compiler.build.optlevel == OPTIMIZATION_NONE)
		// {
		// 	add_plain_arg("-sASSERTIONS=1");
		// 	add_plain_arg("-sSTACK_OVERFLOW_CHECK=1");
		// }

	}
}

static bool linker_setup(const char ***args_ref, const char **files_to_link, int file_count,
                         const char *output_file, Linker linker_type, Linking *linking)
{
	bool is_dylib = compiler.build.type == TARGET_TYPE_DYNAMIC_LIB;
	bool use_win = linker_type == LINKER_LINK_EXE;
	if (!use_win)
	{
		add_plain_arg("-o");
		add_quote_arg(output_file);
	}
	switch (linker_type)
	{
		case LINKER_UNKNOWN:
			break;
		case LINKER_WASM:
			if (!is_dylib && compiler.build.no_entry) add_plain_arg("--no-entry");
			break;
		case LINKER_LD64:
			if (is_dylib) add_plain_arg("-dylib");
			break;
		case LINKER_LD:
			if (is_dylib) add_plain_arg("-shared");
			break;
		case LINKER_LINK_EXE:
			add_concat_quote_arg("/OUT:", output_file);
			if (is_dylib)
			{
				add_plain_arg("/DLL");
				add_concat_quote_arg("/IMPLIB:", static_lib_name());
			}
			break;
		case LINKER_CC:
			if (is_dylib) add_plain_arg("-shared");
			// clang links for the host unless told the target. Darwin passes its own -target.
			if (compiler.build.arch_os_target != default_target && !os_is_apple(compiler.platform.os)
				&& cc_is_clang(find_c_compiler()))
			{
				add_plain_arg(str_printf("--target=%s", compiler.platform.target_triple));
			}
			break;
		default:
			UNREACHABLE
	}
	const char *lib_path_opt = use_win ? "/LIBPATH:" : "-L";

	switch (compiler.platform.os)
	{
		case OS_UNSUPPORTED:
			UNREACHABLE
		case OS_TYPE_WIN32:
			linker_setup_windows(args_ref, linker_type, output_file);
			break;
		case OS_TYPE_WATCHOS:
		case OS_TYPE_IOS:
		case OS_TYPE_TVOS:
		case OS_TYPE_MACOSX:
			linker_setup_darwin(args_ref, linker_type);
			break;
		case OS_TYPE_WASI:
		case OS_TYPE_EMSCRIPTEN:
			linker_setup_emscripten(args_ref, linker_type);
			break;
		case OS_TYPE_FREEBSD:
		case OS_TYPE_OPENBSD:
		case OS_TYPE_NETBSD:
			linker_setup_bsd(args_ref, linker_type, is_dylib);
			break;
		case OS_TYPE_LINUX:
			linker_setup_linux(args_ref, linker_type, is_dylib);
			break;
		case OS_TYPE_ANDROID:
			linker_setup_android(args_ref, linker_type, is_dylib);
			break;
		case OS_TYPE_UNKNOWN:
			if (link_libc())
			{
				error_exit("Linking is not supported for unknown OS.");
			}
			break;
		case OS_TYPE_NONE:
		case OS_TYPE_ELFIAMCU:
			break;
	}

	for (int i = 0; i < file_count; i++)
	{
		add_quote_arg(files_to_link[i]);
	}

	FOREACH(const char *, dir, compiler.build.linker_libdirs)
	{
		add_concat_quote_arg(lib_path_opt, dir);
	}
	FOREACH(const char *, arg, compiler.build.link_args)
	{
		add_plain_arg(arg);
	}
	add_linked_libs(args_ref, compiler.build.linker_libs, use_win);
	FOREACH(Library *, library, compiler.build.library_list)
	{
		LibraryTarget *target = library->target_used;
		FOREACH(const char *, flag, target->link_flags) add_plain_arg(flag);
		add_linked_libs(args_ref, target->linked_libs, use_win);
	}
	add_linked_libs(args_ref, linking->links, use_win);
	linker_finish_android(args_ref, is_dylib);

	// Link sanitizer runtime libraries
	if (compiler.platform.os == OS_TYPE_MACOSX)
	{
		if (compiler.build.feature.sanitize_address || compiler.build.feature.sanitize_thread)
		{
			const char *compiler_path = find_executable_path();
			if (compiler.build.feature.sanitize_address)
			{
				add_concat_file_arg(compiler_path, "c3c_rt/libclang_rt.asan_osx_dynamic.dylib");
			}
			if (compiler.build.feature.sanitize_thread)
			{
				add_concat_file_arg(compiler_path, "c3c_rt/libclang_rt.tsan_osx_dynamic.dylib");
			}

			// Add rpath for sanitizer runtime libraries last, after user-provided link args have been added.
			add_plain_arg("-rpath");
			add_concat_file_arg(compiler_path, "c3c_rt");
		}
	}
	else if (compiler.platform.os == OS_TYPE_LINUX)
	{
		if (compiler.build.feature.sanitize_address) add_plain_arg("-fsanitize=address");
		if (compiler.build.feature.sanitize_memory) add_plain_arg("-fsanitize=memory");
		if (compiler.build.feature.sanitize_thread) add_plain_arg("-fsanitize=thread");
	}

	return true;
}
#undef add_arg2
#undef add_arg

static void append_fpie_pic_options(RelocModel reloc, const char ***args_ref)
{
	switch (reloc)
	{
		case RELOC_DEFAULT:
			UNREACHABLE_VOID
		case RELOC_NONE:
			add_plain_arg("-fno-pic");
			break;
		case RELOC_SMALL_PIC:
			add_plain_arg("-fpic");
			break;
		case RELOC_BIG_PIC:
			add_plain_arg("-fPIC");
			break;
		case RELOC_SMALL_PIE:
			add_plain_arg("-fpie");
			break;
		case RELOC_BIG_PIE:
			add_plain_arg("-fPIE");
			break;
	}
}

static Linker linker_find_linker_type(void)
{
	if (arch_is_wasm(compiler.platform.arch)) return LINKER_WASM;
	switch (compiler.platform.os)
	{
		case OS_UNSUPPORTED:
		case OS_TYPE_UNKNOWN:
		case OS_TYPE_NONE:
		case OS_TYPE_ELFIAMCU:
		case OS_TYPE_FREEBSD:
		case OS_TYPE_LINUX:
		case OS_TYPE_NETBSD:
		case OS_TYPE_OPENBSD:
		case OS_TYPE_ANDROID:
			return LINKER_LD;
		case OS_DARWIN_TYPES:
			return LINKER_LD64;
		case OS_TYPE_WIN32:
			return LINKER_LINK_EXE;
		case OS_TYPE_WASI:
		case OS_TYPE_EMSCRIPTEN:
			return LINKER_WASM;
	}
	UNREACHABLE
}

static int assemble_link_arguments(const char **arguments, int len)
{
	int count = 0;
	for (int i = 0; i < len ; i++)
	{
		const char *arg = arguments[i];
		if (arg == quote_arg) continue;
		if (arg == concat_arg || arg == concat_quote_arg)
		{
			const char *a = arguments[++i];
			const char *b = arguments[++i];
			arguments[count++] = str_cat(a, b);
			continue;
		}
		if (arg == concat_file_arg)
		{
			const char *a = arguments[++i];
			const char *b = arguments[++i];
			arguments[count++] = file_append_path(a, b);
			continue;
		}
		if (count != i)
		{
			arguments[count] = arg;
		}
		count++;
	}
	if (compiler.build.print_linking)
	{
		for (int i = 0; i < count - 1; i++) printf("%s ", arguments[i]);
		puts(arguments[count - 1]);
	}
	return count;
}

#if !LLVM_AVAILABLE && PLATFORM_WINDOWS
static const char *find_msvc_linker(void)
{
	WindowsSDK *sdk = windows_get_sdk();
	if (sdk && sdk->cl_path)
	{
		char *dir = file_get_dir(sdk->cl_path);
		char *link = file_append_path(dir, "link.exe");
		if (file_exists(link)) return link;
	}
	return "link.exe";
}
#endif

#if LLVM_AVAILABLE
// Links with lld, which prints its own diagnostics.
static bool lld_link(const char **args)
{
	// First, so that a user flag can override it.
	if (use_ansi()) vec_insert_first(args, "--color-diagnostics");
	int count = assemble_link_arguments(args, vec_size(args));
	switch (compiler.platform.object_format)
	{
		case OBJ_FORMAT_COFF:
			return llvm_link_coff(args, count);
		case OBJ_FORMAT_ELF:
			return llvm_link_elf(args, count);
		case OBJ_FORMAT_MACHO:
			return llvm_link_macho(args, count);
		case OBJ_FORMAT_WASM:
			return llvm_link_wasm(args, count);
		default:
			UNREACHABLE
	}
}
#endif

static bool link_exe(const char *output_file, const char **files_to_link, int file_count)
{
	INFO_LOG("Using linker directly.");
	const char **args = NULL;
	Linker linker_type = linker_find_linker_type();
	linker_setup(&args, files_to_link, file_count, output_file, linker_type, &compiler.linking);

	const char *error = NULL;
	// This isn't used in most cases, but its contents should get freed after linking.

	bool success;
#if LLVM_AVAILABLE
	success = lld_link(args);
	if (!success) error = "the built-in linker (lld) failed";
#elif PLATFORM_WINDOWS
	vec_insert_first(args, find_msvc_linker());
	const char *cmd = assemble_linker_command(args, true);
	if (compiler.build.print_linking) puts(cmd);
	success = (system(cmd) == 0);
	if (!success) error = "link.exe failed";
#else
	success = false;
	error = "linking (.exe) is not implemented for C3C compiled without LLVM";
#endif
	if (!success)
	{
		error_exit("Failed to create an executable: %s", error);
	}
	INFO_LOG("Linking complete.");
	OUTF("Program linked to executable '%s'.\n", output_file);
	return true;
}

bool obj_format_linking_supported(ObjectFormatType format_type)
{
	switch (format_type)
	{
		case OBJ_FORMAT_XCOFF:
		case OBJ_FORMAT_AOUT:
		case OBJ_FORMAT_GOFF:
		case OBJ_FORMAT_UNSUPPORTED:
			return false;
		case OBJ_FORMAT_COFF:
		case OBJ_FORMAT_ELF:
		case OBJ_FORMAT_MACHO:
		case OBJ_FORMAT_WASM:
			return true;
	}
	UNREACHABLE

}

static char *assemble_linker_command(const char **args, bool extra_quote)
{
	scratch_buffer_clear();
	if (extra_quote) scratch_buffer_append_char('"');
	int count = vec_size(args);
	for (int i = 0; i < count; i++)
	{
		if (i != 0) scratch_buffer_append_char(' ');
		const char *arg = args[i];
		ASSERT(arg != scratch_buffer_ptr() && "Incorrectly passed a scratch buffer string as an argument.");
		if (arg == quote_arg)
		{
			scratch_buffer_append_cmd_argument(args[++i]);
			continue;
		}
		if (arg == concat_arg)
		{
			scratch_buffer_append(args[++i]);
			scratch_buffer_append(args[++i]);
			continue;
		}
		if (arg == concat_file_arg)
		{
			const char *a = args[++i];
			const char *path = file_append_path_temp(a, args[++i]);
			scratch_buffer_append_cmd_argument(path);
			continue;
		}
		if (arg == concat_quote_arg)
		{
			scratch_buffer_append(args[++i]);
			scratch_buffer_append_cmd_argument(args[++i]);
			continue;
		}
		scratch_buffer_append(arg);
	}
	if (extra_quote) scratch_buffer_append_char('"');
	return scratch_buffer_to_string();
}


void platform_linker(const char *output_file, const char **files, int file_count)
{
	const char **parts = NULL;
	const char ***args_ref = &parts;
	Linker linker_type = LINKER_CC;
	if (compiler.build.linker_type == LINKER_TYPE_CUSTOM)
	{
		INFO_LOG("Using linker %s.", compiler.build.custom_linker_path);
		add_quote_arg(compiler.build.custom_linker_path);
		switch (compiler.platform.object_format)
		{
			case OBJ_FORMAT_UNSUPPORTED:
			case OBJ_FORMAT_GOFF:
			case OBJ_FORMAT_XCOFF:
			case OBJ_FORMAT_AOUT:
				linker_type = LINKER_UNKNOWN;
				break;
			case OBJ_FORMAT_COFF:
				linker_type = LINKER_LINK_EXE;
				break;
			case OBJ_FORMAT_ELF:
				linker_type = LINKER_LD;
				break;
			case OBJ_FORMAT_MACHO:
				linker_type = LINKER_LD64;
				break;
			case OBJ_FORMAT_WASM:
				linker_type = LINKER_WASM;
				break;
		}
	}
	else
	{
		INFO_LOG("Using cc linker.");
		add_quote_arg(find_c_compiler());
	}

	if (file_is_dir(output_file))
	{
		error_exit("Failed to link executable '%s', a directory with that name already exists.", output_file);
	}

	linker_setup(&parts, files, file_count, output_file, linker_type, &compiler.linking);
	const char *output = assemble_linker_command(parts, PLATFORM_WINDOWS);
	if (compiler.build.print_linking) puts(output);
	if (system(output) != 0) // NOLINT
	{
		error_exit("Failed to link executable '%s' using command '%s'.\n", output_file, output);
	}
	if (os_is_apple(compiler.platform.os) && compiler.build.debug_info == DEBUG_INFO_FULL)
	{
		// Create .dSYM
		scratch_buffer_clear();
		scratch_buffer_printf("dsymutil -arch %s \"", arch_to_linker_arch(compiler.platform.arch));
		scratch_buffer_append_in_quote(output_file);
		scratch_buffer_append("\"");
		if (compiler.build.print_linking) puts(scratch_buffer_to_string());
		if (system(scratch_buffer_to_string()) != 0) // NOLINT
		{
			OUTN("Failed to create .dSYM files, debugging will be impacted.");
		}
	}
	OUTF("Program linked to executable '%s'.\n", output_file);
}

const char *cc_compiler(const char *cc, const char *file, const char *out_name, const char *flags, const char **include_dirs, const char *output_subdir, char *cfile_out)
{
	lock_acquire();

	if (!out_name)
	{
		const char *dir = compiler.build.object_file_dir;
		if (!dir) dir = compiler.build.build_dir;
		if (output_subdir) dir = dir ? file_append_path(dir, output_subdir) : output_subdir;
		if (dir) dir_make(dir);
		char *filename = cfile_out;
		if (!cfile_out)
		{
			bool split_worked = file_namesplit(file, &filename, NULL);
			if (!split_worked)
			{
				lock_release();
				eprintf("Cannot compile '%s'\n", file);
				return NULL;
			}
		}
		size_t len = strlen(filename);
		// Remove .cpp or .c
		if (len > 5 && memcmp(filename + len - 4, ".cpp", 4) == 0)
		{
			len -= 4;
			filename[len] = 0;
		}
		else if (len > 2 && memcmp(filename + len - 2, ".c", 2) == 0)
		{
			len -= 2;
			filename[len] = 0;
		}
		out_name = dir
			? str_printf("%s/%s%s", dir, filename, get_object_extension())
			: str_printf("%s%s", filename, get_object_extension());
	}
	bool is_cl_exe = cc_is_msvc(cc);

	const char **parts = NULL;
	const char ***args_ref = &parts;
	add_quote_arg(cc);
	// cc cannot detect ios platform unless -target and -isysroot is supplied
	if (compiler.platform.os == OS_TYPE_IOS)
	{
		add_plain_arg("-target");
		add_plain_arg(compiler.platform.target_triple);
		if (compiler.build.ios.sysroot)
		{
			add_plain_arg("-isysroot");
			add_plain_arg(compiler.build.ios.sysroot);
		}
	}

	if (compiler.platform.os == OS_TYPE_ANDROID && compiler.build.arch_os_target != default_target && cc_is_clang(cc))
	{
		add_plain_arg(str_printf("--target=%s", compiler.platform.target_triple));
	}
	if (is_cl_exe) add_plain_arg("/nologo");

	FOREACH(const char *, include_dir, include_dirs)
	{
		add_concat_quote_arg(is_cl_exe ? "/I" : "-I ", include_dir);
	}

	const bool pie_set =
		flags != NULL &&
		(strstr(flags, "-fno-PIE") || // This is a weird case, but probably don't set PIE if
		 strstr(flags, "-fno-pie") || // it is being set in user defined cflags.
		 strstr(flags, "-fpie") ||
		 strstr(flags, "-fPIE")); // strcasestr is apparently nonstandard >:(

	// Windows has no PIC/PIE compile mode, clang rejects -fPIE/-fPIC for *-windows-msvc.
	if (!pie_set && compiler.platform.os != OS_TYPE_WIN32)
	{
		append_fpie_pic_options(compiler.platform.reloc_model, &parts);
	}

	add_plain_arg(is_cl_exe ? "/c" : "-c");
	if (flags) add_plain_arg(flags);
	add_quote_arg(file);
	if (is_cl_exe)
	{
		add_concat_quote_arg("/Fo:", out_name);
	}
	else
	{
		add_plain_arg("-o");
		add_quote_arg(out_name);
	}

#if PLATFORM_WINDOWS
	if (is_cl_exe)
	{
		WindowsSDK *sdk = windows_get_sdk();
		if (sdk && sdk->cl_include_env && !getenv("INCLUDE"))
		{
			_putenv_s("INCLUDE", sdk->cl_include_env);
		}
	}
#endif

	const char *output = assemble_linker_command(parts, PLATFORM_WINDOWS);

	char *cmd = strdup(output);
	lock_release();

	if (compiler.build.print_linking)
	{
		puts(cmd);
	}
	DEBUG_LOG("Compiling c sources using '%s'", cmd);
	if (system(cmd) != 0) // NOLINT
	{
		fprintf(stderr, "Failed to compile c sources using command '%s'.\n", cmd);
		out_name = NULL;
	}
	free(cmd);
	return out_name;
}

bool dynamic_lib_linker(const char *output_file, const char **files, int file_count)
{
#if !LLVM_AVAILABLE
#if PLATFORM_WINDOWS
	return link_exe(output_file, files, file_count);
#else
	platform_linker(output_file, files, file_count);
	return true;
#endif
#else
	// lld rejects tcc's relocations in read-only data, tcc links them.
	if (compiler.build.backend == BACKEND_C && compiler.build.linker_type == LINKER_TYPE_NOT_SET && cc_is_tcc(find_c_compiler()))
	{
		platform_linker(output_file, files, file_count);
		return true;
	}
	INFO_LOG("Using linker directly.");
	const char **args = NULL;
	if (compiler.build.linker_type == LINKER_TYPE_CUSTOM) vec_add(args, compiler.build.custom_linker_path);
	Linker linker_type = linker_find_linker_type();
	linker_setup(&args, files, file_count, output_file, linker_type, &compiler.linking);

	if (compiler.build.linker_type == LINKER_TYPE_CUSTOM)
	{
		const char *command = assemble_linker_command(args, PLATFORM_WINDOWS);
		if (compiler.build.print_linking) puts(command);
		DEBUG_LOG("Linker arguments: %s to %d", command, compiler.platform.object_format);
		if (system(command) != 0) // NOLINT
		{
			error_exit("Failed to create a dynamic library using command '%s'.", command);
		}
		return true;
	}
	if (!lld_link(args))
	{
		error_exit("Failed to create a dynamic library: the built-in linker (lld) failed.");
	}
	INFO_LOG("Linking complete.");
	return true;
#endif
}

#if !LLVM_AVAILABLE
static const char *find_archiver(void)
{
	const char *ar = getenv("C3C_AR");
	if (ar && *ar) return ar;
	ar = getenv("AR");
	if (ar && *ar) return ar;
#if PLATFORM_WINDOWS
	WindowsSDK *sdk = windows_get_sdk();
	if (sdk && sdk->vs_library_path)
	{
		char *lib = file_append_path(sdk->vs_library_path, "lib.exe");
		if (file_exists(lib)) return lib;
	}
	return "lib.exe";
#else
	return "ar";
#endif
}
#endif

bool static_lib_linker(const char *output_file, const char **files, int file_count)
{
#if LLVM_AVAILABLE
	ArFormat format;
	switch (compiler.platform.os)
	{
		case OS_DARWIN_TYPES:
			format = AR_DARWIN;
			break;
		case OS_TYPE_WIN32:
			format = AR_COFF;
			break;
		case OS_TYPE_FREEBSD:
		case OS_TYPE_NETBSD:
		case OS_TYPE_OPENBSD:
			format = AR_BSD;
			break;
		case OS_TYPE_LINUX:
		default:
			format = AR_GNU;
			break;
	}
	return llvm_ar(output_file, files, file_count, format);
#else
	const char *ar = find_archiver();
	file_delete_file(output_file);
	const char **parts = NULL;
	const char ***args_ref = &parts;
	add_quote_arg(ar);
	bool is_lib_exe = str_ends_with(ar, "lib.exe") || str_ends_with(ar, "lib");
	add_plain_arg(is_lib_exe ? "/NOLOGO" : "rcs");
	if (is_lib_exe) add_concat_quote_arg("/OUT:", output_file);
	else add_quote_arg(output_file);
	for (int i = 0; i < file_count; i++) add_quote_arg(files[i]);
	const char *cmd = assemble_linker_command(parts, PLATFORM_WINDOWS);
	if (compiler.build.print_linking) puts(cmd);
	return system(cmd) == 0;
#endif
}

bool linker(const char *output_file, const char **files, int file_count)
{
	return link_exe(output_file, files, file_count);
}

/**
 * From Clang
 * .Cases("aarch64elf", "aarch64linux", {ELF64LEKind, EM_AARCH64})
		  .Cases("aarch64elfb", "aarch64linuxb", {ELF64BEKind, EM_AARCH64})
		  .Cases("armelf", "armelf_linux_eabi", {ELF32LEKind, EM_ARM})
		  .Case("elf32_x86_64", {ELF32LEKind, EM_X86_64})
		  .Cases("elf32btsmip", "elf32btsmipn32", {ELF32BEKind, EM_MIPS})
		  .Cases("elf32ltsmip", "elf32ltsmipn32", {ELF32LEKind, EM_MIPS})
		  .Case("elf32lriscv", {ELF32LEKind, EM_RISCV})
		  .Cases("elf32ppc", "elf32ppclinux", {ELF32BEKind, EM_PPC})
		  .Cases("elf32lppc", "elf32lppclinux", {ELF32LEKind, EM_PPC})
		  .Case("elf64btsmip", {ELF64BEKind, EM_MIPS})
		  .Case("elf64ltsmip", {ELF64LEKind, EM_MIPS})
		  .Case("elf64lriscv", {ELF64LEKind, EM_RISCV})
		  .Case("elf64ppc", {ELF64BEKind, EM_PPC64})
		  .Case("elf64lppc", {ELF64LEKind, EM_PPC64})
		  .Cases("elf_amd64", "elf_x86_64", {ELF64LEKind, EM_X86_64})
		  .Case("elf_i386", {ELF32LEKind, EM_386})
		  .Case("elf_iamcu", {ELF32LEKind, EM_IAMCU})
		  .Case("elf64_sparc", {ELF64BEKind, EM_SPARCV9})
		  .Case("msp430elf", {ELF32LEKind, EM_MSP430})
 */
