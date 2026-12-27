#include "platform.h" // IWYU pragma: keep
#include "fetch_utils.h"
#include "../../compiler/compiler_internal.h"

#ifdef __linux__
	#define ANDROID_HOST_TAG "linux-x86_64"
#elif __APPLE__
	#define ANDROID_HOST_TAG "darwin-x86_64"
#elif _WIN32
	#define ANDROID_HOST_TAG "windows-x86_64"
#else
	#define ANDROID_HOST_TAG "unknown"
#endif
#define NDK_PREBUILT_DIR "toolchains/llvm/prebuilt/" ANDROID_HOST_TAG

// The sysroot and compiler-rt builtins are the same in every host's NDK, so an NDK for another
// host (e.g. an aarch64 one used in Termux) works too.
static const char *ndk_find_prebuilt_dir(const char *ndk_path)
{
	const char *base = file_append_path(ndk_path, "toolchains/llvm/prebuilt");
	const char *host = file_append_path(base, ANDROID_HOST_TAG);
	if (file_is_dir(host)) return host;
	DIR *d = opendir(base);
	if (d)
	{
		struct dirent *entry;
		while ((entry = readdir(d)) != NULL)
		{
			if (entry->d_name[0] == '.') continue;
			const char *path = file_append_path(base, entry->d_name);
			if (!file_is_dir(path)) continue;
			closedir(d);
			return path;
		}
		closedir(d);
	}
	error_exit("No toolchains/llvm/prebuilt/<host> directory in the Android NDK at '%s'.", ndk_path);
}

// The NDK's clang, or NULL: NDKs fetched by older versions of c3c have none, or one that isn't executable.
static const char *ndk_find_clang(const char *prebuilt_dir)
{
#if PLATFORM_WINDOWS
	const char *clang = file_append_path(prebuilt_dir, "bin/clang.exe");
	return file_exists(clang) ? clang : NULL;
#else
	const char *clang = file_append_path(prebuilt_dir, "bin/clang");
	return access(clang, X_OK) == 0 ? clang : NULL;
#endif
}

static bool check_license(bool accept_all)
{
	if (accept_all) return true;
	printf("Do you accept the license? https://developer.android.com/studio/terms (Y/n): ");
	char c = (char)getchar();
	return (c == 'y' || c == 'Y' || c == '\n');
}

// The toolchain files kept: clang and lld with the libraries they load (Linux: libxml2; macOS: libxml2, libc++;
// Windows: libxml2, libwinpthread), clang's headers, the Android runtime libraries and the sysroot.
static bool ndk_keep_file(const char *name)
{
	static const char *prebuilt = "/toolchains/llvm/prebuilt/";
	const char *path = strstr(name, prebuilt);
	if (!path) return false;
	path = strchr(path + strlen(prebuilt), '/');
	if (!path) return false;
	path++;
	if (str_start_with(path, "sysroot/")) return true;
	if (str_start_with(path, "lib/clang/"))
	{
		if (str_has_suffix(path, "/libunwind.a")) return true;
		if (strstr(path, "/libclang_rt.builtins-")) return str_has_suffix(path, "-android.a");
		const char *version_end = strchr(path + strlen("lib/clang/"), '/');
		return version_end && str_start_with(version_end, "/include/");
	}
	static const char *files[] = {
		"bin/clang", "bin/lld", "bin/ld.lld", "lib/libxml2.so.2", "lib/libxml2.2.dylib", "lib/libc++.dylib",
		"bin/clang.exe", "bin/ld.lld.exe", "bin/libxml2.dll", "bin/libwinpthread-1.dll"
	};
	for (size_t i = 0; i < ELEMENTLEN(files); i++)
	{
		if (str_eq(path, files[i])) return true;
	}
	// bin/clang links to bin/clang-<version>
	static const char *versioned = "bin/clang-";
	if (!str_start_with(path, versioned)) return false;
	path += strlen(versioned);
	return *path && strspn(path, "0123456789") == strlen(path);
}

static void extract_ndk_zip(const char *zip_path, const char *out_root)
{
	FILE *f = file_open_read(zip_path);
	if (!f) error_exit("Failed to open %s", zip_path);
	ZipDirIterator iter;
	const char *err = zip_dir_iterator(f, &iter);
	if (err) error_exit("Zip error: %s", err);

	ZipFile zfile;
	while (iter.current_file < iter.files)
	{
		err = zip_dir_iterator_next(&iter, &zfile);
		if (err) error_exit("Zip iteration error: %s", err);
		if (!ndk_keep_file(zfile.name) || str_has_suffix(zfile.name, "/")) continue;
		err = zip_file_is_symlink(&zfile) ? zip_file_write_symlink(f, &zfile, out_root)
		                                  : zip_file_write(f, &zfile, out_root, true);
		if (err) error_exit("Failed to extract '%s': %s", zfile.name, err);
	}
	fclose(f);
}

// The android-ndk-* directory inside 'dir', or NULL.
static char *ndk_find_in(const char *dir)
{
	DIR *d = opendir(dir);
	if (!d) return NULL;
	char *result = NULL;
	struct dirent *entry;
	while (!result && (entry = readdir(d)) != NULL)
	{
		if (strstr(entry->d_name, "android-ndk")) result = file_append_path(dir, entry->d_name);
	}
	closedir(d);
	return result;
}

char *fetch_android_ndk(BuildOptions *options)
{
	char *ndk_output = get_cache_output_path("android_ndk");
	char *cached = ndk_find_in(ndk_output);
	if (cached)
	{
		// A build that needs the missing clang reports it.
		if (options->command != COMMAND_FETCH_SDK || ndk_find_clang(file_append_path(cached, NDK_PREBUILT_DIR))) return cached;
		printf("The Android NDK in '%s' was fetched by an older version of c3c and lacks a C compiler, replacing it.\n", cached);
	}

	if (!options->fetch_accept_license)
	{
		printf("To cross-compile to android-*, you need the Android NDK.\n");
		printf("Downloading to %s.\n", ndk_output);
	}

	if (!check_license(options->fetch_accept_license))
	{
		error_exit("License not accepted.");
	}

#if PLATFORM_WINDOWS
	const char *url = "https://dl.google.com/android/repository/android-ndk-r29-windows.zip";
#elif defined(__APPLE__)
	const char *url = "https://dl.google.com/android/repository/android-ndk-r29-darwin.zip";
#else
	const char *url = "https://dl.google.com/android/repository/android-ndk-r29-linux.zip";
#endif

	if (!download_available())
	{
		error_exit("Failed to find Android NDK.\n"
		           "To download the NDK automatically, please ensure libcurl is installed.\n"
		           "Alternatively, provide the NDK path manually using --android-ndk.");
	}

	const char *tmp_dir_base = dir_make_temp_dir();
	if (!tmp_dir_base) error_exit("Failed to create temp directory");
	dir_make_recursive((char *)tmp_dir_base);

	char *zpath = (char *)file_append_path(tmp_dir_base, "android_ndk.zip");

	printf("Downloading Android NDK r29...\n");
	const char *err = download_file(url, "", zpath, use_ansi());
	if (err) error_exit("Download failed: %s", err);

	// Extract next to the final location, so an interrupted extraction is never used.
	printf("Extracting NDK...\n");
	dir_make_recursive(ndk_output);
	const char *extract_dir = dir_make_temp_dir_in(ndk_output);
	if (!extract_dir) error_exit("Failed to create a temp directory in '%s'.", ndk_output);
	extract_ndk_zip(zpath, extract_dir);
	file_delete_dir(tmp_dir_base);

	char *extracted = ndk_find_in(extract_dir);
	if (!extracted || !ndk_find_clang(file_append_path(extracted, NDK_PREBUILT_DIR))) error_exit("The downloaded Android NDK doesn't have the expected files.");
	char *ndk_path = file_append_path(ndk_output, filename(extracted));
	if (!file_replace(extracted, ndk_path)) error_exit("Failed to move the Android NDK to '%s'.", ndk_path);
	if (cached && !str_eq(cached, ndk_path)) file_delete_dir(cached);
	file_delete_dir(extract_dir);
	return ndk_path;
}

// Cross builds link with the NDK; native builds on Android (Termux) only with --android-ndk.
bool android_uses_ndk(void)
{
	if (compiler.platform.os != OS_TYPE_ANDROID) return false;
	return compiler.build.android.ndk_path || compiler.build.arch_os_target != default_target;
}

// The toolchain directory of the NDK set with --android-ndk or ANDROID_NDK, otherwise of c3c's own, fetched if missing.
const char *android_ndk_prebuilt_dir(void)
{
	static const char *prebuilt_dir = NULL;
	if (prebuilt_dir) return prebuilt_dir;
	const char *ndk_path = compiler.build.android.ndk_path;
	if (!ndk_path) ndk_path = getenv("ANDROID_NDK");
	if (!ndk_path)
	{
		BuildOptions options = {
			.verbosity_level = (compiler.build.silent || compiler.build.quiet) ? -1 : 0,
			.fetch_accept_license = false,
		};
		ndk_path = fetch_android_ndk(&options);
	}
	if (!ndk_path) error_exit("Can't find Android NDK, please set --android-ndk.");
	compiler.build.android.ndk_path = str_dup(ndk_path);
	return prebuilt_dir = ndk_find_prebuilt_dir(ndk_path);
}

const char *android_ndk_clang(void)
{
	const char *prebuilt_dir = android_ndk_prebuilt_dir();
	const char *clang = ndk_find_clang(prebuilt_dir);
	if (!clang)
	{
		error_exit("The Android NDK has no C compiler in '%s'. If c3c fetched this NDK, run 'c3c fetch-sdk android' to replace it. "
		           "Otherwise set a C compiler for the target with --cc.", prebuilt_dir);
	}
#if defined(__linux__) && !defined(__x86_64__)
	// Google only has an x86-64 NDK for Linux.
	char *out = NULL;
	scratch_buffer_clear();
	scratch_buffer_append_cmd_argument(clang);
	scratch_buffer_append(" --version");
	if (!execute_cmd_failable(scratch_buffer_to_string(), &out, NULL, 4096))
	{
		error_exit("The Android NDK's C compiler '%s' can't run on this machine. Set a C compiler for the target with --cc.", clang);
	}
#endif
	return clang;
}
