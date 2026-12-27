// Copyright (c) 2022 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by a LGPLv3.0
// a copy of which can be found in the LICENSE file.

#include "compiler_internal.h"


static WindowsSDK *sdk = NULL;

// find paths to library directories.
// ex:
// C:\\Program Files (x86)\\Microsoft Visual Studio\\2019\\BuildTools\\VC\\Tools\\MSVC\\14.28.29910\\lib\\x64
// C:\\Program Files (x86)\\Microsoft Visual Studio\\2019\\BuildTools\\VC\\Tools\\MSVC\\14.28.29910\\atlmfc\\lib\\x64
// C:\\Program Files (x86)\\Windows Kits\\10\\Lib\\10.0.19041.0\\ucrt\\x64
// C:\\Program Files (x86)\\Windows Kits\\10\\Lib\\10.0.19041.0\\um\\x64

#if PLATFORM_WINDOWS

WindowsSDK get_windows_paths(const char* target);

static WindowsSDK loaded;
WindowsSDK *windows_get_sdk(void)
{
	static bool has_searched = false;
	if (!has_searched)
	{
		has_searched = true;
		loaded = get_windows_paths(windows_arch_name());
		if (loaded.windows_sdk_path && loaded.vs_library_path)
		{
			sdk = &loaded;
		}
	}
	return sdk;
}

#else

WindowsSDK *windows_get_sdk(void)
{
	return NULL;
}

#endif

const char *windows_cross_compile_library(const char *arch)
{
	const char *local = find_rel_exe_dir("msvc_sdk");
	if (local)
	{
		if (file_is_dir(file_append_path(local, arch))) return local;
	}

	char *msvc_sdk = getenv("C3_MSVC_SDK");
	if (msvc_sdk)
	{
		if (file_is_dir(file_append_path(msvc_sdk, arch))) return msvc_sdk;
	}

#if PLATFORM_WINDOWS
	char *app_data = getenv("LOCALAPPDATA");
	if (app_data)
	{
		scratch_buffer_clear();
		scratch_buffer_printf("%s/c3/msvc_sdk", app_data);
		const char *path = scratch_buffer_to_string();
		if (file_is_dir(file_append_path(path, arch))) return path;
	}
#else
	char *cache_home = getenv("XDG_CACHE_HOME");
	if (cache_home)
	{
		scratch_buffer_clear();
		scratch_buffer_printf("%s/c3/msvc_sdk", cache_home);
		const char *path = scratch_buffer_to_string();
		if (file_is_dir(file_append_path(path, arch))) return path;
	}

	char *home = getenv("HOME");
	if (home)
	{
		scratch_buffer_clear();
		scratch_buffer_printf("%s/.cache/c3/msvc_sdk", home);
		const char *path = scratch_buffer_to_string();
		if (file_is_dir(file_append_path(path, arch))) return path;
	}
#endif
	return NULL;
}

const char *windows_arch_name(void)
{
	switch (compiler.platform.arch)
	{
		case ARCH_TYPE_ARM: return "arm";
		case ARCH_TYPE_AARCH64: return "arm64";
		case ARCH_TYPE_X86_64: return "x64";
		case ARCH_TYPE_X86: return "x86";
		default: error_exit("Unsupported target architecture for MSVC.");
	}
}

WindowsLibs windows_find_libs(void)
{
	const char *arch = windows_arch_name();
	WinLibSource source = WIN_LIB_SOURCE_SETTING;
	const char *sdk_dir = compiler.build.win.sdk;
	const char *vs_lib_dir = compiler.build.win.vs_lib_dir;
	if (sdk_dir && !vs_lib_dir) return (WindowsLibs) { source, { sdk_dir } };
	if (!sdk_dir)
	{
		const char *fetched = windows_cross_compile_library(arch);
		if (fetched) return (WindowsLibs) { WIN_LIB_SOURCE_FETCHED, { file_append_path(fetched, arch) } };

		WindowsSDK *visual_studio = windows_get_sdk();
		if (!visual_studio) return (WindowsLibs) { WIN_LIB_SOURCE_NONE };
		source = WIN_LIB_SOURCE_VISUAL_STUDIO;
		sdk_dir = visual_studio->windows_sdk_path;
		vs_lib_dir = visual_studio->vs_library_path;
	}
	return (WindowsLibs) { source, {
		file_append_path(file_append_path(sdk_dir, "um"), arch),
		file_append_path(file_append_path(sdk_dir, "ucrt"), arch),
		vs_lib_dir } };
}

// msvcrt must precede vcruntime, or lld reports a duplicate __report_gsfailure.
const WindowsCrt windows_crts[] = {
	[WIN_CRT_NONE]          = { "/Zl",  { NULL } },
	[WIN_CRT_DYNAMIC]       = { "/MD",  { "ucrt", "msvcrt", "vcruntime", "msvcprt" } },
	[WIN_CRT_DYNAMIC_DEBUG] = { "/MDd", { "ucrtd", "msvcrtd", "vcruntimed", "msvcprtd" } },
	[WIN_CRT_STATIC]        = { "/MT",  { "libucrt", "libvcruntime", "libcmt", "libcpmt" } },
	[WIN_CRT_STATIC_DEBUG]  = { "/MTd", { "libucrtd", "libvcruntimed", "libcmtd", "libcpmtd" } },
};

WinCrtLinking windows_crt_linking(void)
{
	if (!link_libc()) return WIN_CRT_NONE;
	if (compiler.build.win.crt_linking != WIN_CRT_DEFAULT) return compiler.build.win.crt_linking;
#if PLATFORM_WINDOWS
	if (compiler.build.debug_info == DEBUG_INFO_LINE_TABLES || compiler.build.debug_info == DEBUG_INFO_FULL)
	{
		switch (windows_find_libs().source)
		{
			case WIN_LIB_SOURCE_SETTING:
			case WIN_LIB_SOURCE_VISUAL_STUDIO:
				return WIN_CRT_DYNAMIC_DEBUG;
			// The fetched SDK has no debug DLLs, and with no source it is about to be fetched.
			case WIN_LIB_SOURCE_FETCHED:
			case WIN_LIB_SOURCE_NONE:
				break;
		}
	}
#endif
	return WIN_CRT_DYNAMIC;
}
