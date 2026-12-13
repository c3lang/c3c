#include "platform.h"
#include "fetch_utils.h"
#include "../../compiler/compiler_internal.h"
#include "../json.h"

#ifdef __linux__
	#define ANDROID_HOST_TAG "linux-x86_64"
#elif __APPLE__
	#define ANDROID_HOST_TAG "darwin-x86_64"
#elif _WIN32
	#define ANDROID_HOST_TAG "windows-x86_64"
#else
	#define ANDROID_HOST_TAG "unknown"
#endif

// The sysroot and compiler-rt builtins are the same in every host's NDK, so an NDK for another
// host (e.g. an aarch64 one used in Termux) works too.
const char *android_ndk_prebuilt_dir(const char *ndk_path)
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

static bool check_license(bool accept_all)
{
	if (accept_all) return true;
	printf("Do you accept the license? https://developer.android.com/studio/terms (Y/n): ");
	char c = (char)getchar();
	return (c == 'y' || c == 'Y' || c == '\n');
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
		// Linking only needs the sysroot (crt objects, library stubs, headers) and the
		// compiler-rt builtins (emutls below API 29), not the toolchain.
		if (!strstr(zfile.name, "/toolchains/llvm/prebuilt/")) continue;
		bool is_builtins = strstr(zfile.name, "/lib/clang/") && strstr(zfile.name, "/libclang_rt.builtins-")
		                   && str_has_suffix(zfile.name, "-android.a");
		if (!is_builtins && !strstr(zfile.name, "/sysroot/")) continue;
		zip_file_write(f, &zfile, out_root, true);
	}
	fclose(f);
}

char *fetch_android_ndk(BuildOptions *options)
{
	char *ndk_output = get_cache_output_path("android_ndk");

	// If the folder already exists and has an NDK, just return it
	DIR *d_check = opendir(ndk_output);
	if (d_check)
	{
		struct dirent *dir;
		while ((dir = readdir(d_check)) != NULL)
		{
			if (strstr(dir->d_name, "android-ndk"))
			{
				char *final_path = file_append_path(ndk_output, dir->d_name);
				closedir(d_check);
				return final_path;
			}
		}
		closedir(d_check);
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

	printf("Extracting NDK...\n");
	extract_ndk_zip(zpath, ndk_output);

	file_delete_dir(tmp_dir_base);

	// Find the android-ndk-* directory inside ndk_output
	DIR *d = opendir(ndk_output);
	if (d)
	{
		struct dirent *dir;
		while ((dir = readdir(d)) != NULL)
		{
			if (strstr(dir->d_name, "android-ndk"))
			{
				char *final_path = file_append_path(ndk_output, dir->d_name);
				closedir(d);
				return final_path;
			}
		}
		closedir(d);
	}

	return str_dup(ndk_output);
}
