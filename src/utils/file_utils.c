// Copyright (c) 2019 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by the GNU LGPLv3.0 license
// a copy of which can be found in the LICENSE file.

#include <sys/stat.h>
#include <limits.h>
#include "common.h"
#include "lib.h"

#if PLATFORM_WINDOWS
#include <windows.h>
#endif

#if PLATFORM_WINDOWS
#define PATH_SEPARATOR '\\'
#else
#define PATH_SEPARATOR '/'
#endif

#ifndef _MSC_VER
#include <dirent.h>
#include <unistd.h>
#else
#include <fileapi.h>
#include <stringapiset.h>

// copied from https://github.com/kindkaktus/libconfig/commit/d6222551c5c01c326abc99627e151d549e0f0958
#ifndef S_ISDIR
#define S_ISDIR(mode)  (((mode) & S_IFMT) == S_IFDIR)
#endif
// copied from https://stackoverflow.com/questions/11238918/s-isreg-macro-undefined
#if !defined(S_ISREG) && defined(S_IFMT) && defined(S_IFREG)
#define S_ISREG(m) (((m) & S_IFMT) == S_IFREG)
#endif
#endif

#include <errno.h>
#include "whereami.h"

#ifndef PATH_MAX
#define PATH_MAX 1024
#endif


uint16_t *win_utf8to16(const char *value UNUSED)
{
#if PLATFORM_WINDOWS
	size_t len = strlen(value);
	int needed = MultiByteToWideChar(CP_UTF8, 0, value, len + 1, NULL, 0);
	if (needed <= 0)
	{
		error_exit("Failed to convert name '%s'.", value);
	}
	uint16_t *wide = cmalloc(needed * sizeof(uint16_t));
	if (MultiByteToWideChar(CP_UTF8, 0, value, len + 1, wide, needed) <= 0)
	{
		error_exit("Failed to convert name '%s'.", value);
	}
	return wide;
#else
	UNREACHABLE
#endif
}

#include <wchar.h>
char *win_utf16to8(const uint16_t *wname UNUSED)
{
#if PLATFORM_WINDOWS
	size_t len = wcslen(wname);
	int needed = WideCharToMultiByte(CP_UTF8, 0, wname, len + 1, NULL, 0, NULL, NULL);
	if (needed <= 0)
	{
		error_exit("Failed to convert wide name.");
	}
	char *chars = cmalloc(needed);
	if (WideCharToMultiByte(CP_UTF8, 0, wname, len + 1, chars, needed, NULL, NULL) <= 0)
	{
		error_exit("Failed to convert wide name.");
	}
	return chars;
#else
	UNREACHABLE
#endif
}

static int file_stat_mode(const char *path, int *mode)
{
#if PLATFORM_WINDOWS
	struct _stat64 info;
	int err = _wstat64(win_utf8to16(path), &info);
#else
	struct stat info;
	int err = stat(path, &info);
#endif
	*mode = err ? 0 : info.st_mode;
	return err;
}

bool dir_make(const char *path)
{
#if (_MSC_VER)
	return CreateDirectoryW(win_utf8to16(path), NULL);
#else
	return mkdir(path, 0755) == 0;
#endif
}

const char *dir_make_numbered(const char *prefix)
{
	for (int i = 0; i < 1000; i++)
	{
		const char *dir = str_printf("%s%d", prefix, i);
		if (dir_make(dir)) return dir;
	}
	error_exit("Failed to create a temporary directory '%s<number>' in the current directory.", prefix);
}

#if !PLATFORM_WINDOWS
const char *find_temp_dir(void)
{
	const char* temp_base;
	if ((temp_base = getenv("TMPDIR"))) return temp_base;
	if ((temp_base = getenv("TMP"))) return temp_base;
	if ((temp_base = getenv("TEMP"))) return temp_base;
	if ((temp_base = getenv("TEMPDIR"))) return temp_base;
	return "/tmp";
}
#endif

static const char **dirs_to_delete;

const char *dir_make_temp_dir_in(const char *base)
{
	const char *copy;
#if PLATFORM_WINDOWS
	// The paths are UTF-8, so use the wide functions.
	wchar_t buffer[MAX_PATH];
	if (!GetTempFileNameW(win_utf8to16(base), L"c3c", 0, buffer)) return NULL;

	// Delete the temp file
	if (!DeleteFileW(buffer)) return NULL;

	// Create a directory instead
	if (!CreateDirectoryW(buffer, NULL))
	{
		return NULL;
	}
	copy = win_utf16to8(buffer);
#else
	char buffer[PATH_MAX];
	const char *format = str_has_suffix(base, "/") ? "%sc3cXXXXXXX" : "%s/c3cXXXXXXX";
	int result = snprintf(buffer, PATH_MAX, format, base);
	if (result < 0 || result >= PATH_MAX) return NULL;
	const char *out = mkdtemp(buffer);
	if (out == NULL) return NULL;
	copy = str_dup(buffer);
#endif
	dir_delete_on_cleanup(copy);
	return copy;
}

const char *dir_make_temp_dir(void)
{
#if PLATFORM_WINDOWS
	wchar_t temp_path[MAX_PATH + 1];
	if (!GetTempPathW(MAX_PATH, temp_path)) return NULL;
	return dir_make_temp_dir_in(win_utf16to8(temp_path));
#else
	return dir_make_temp_dir_in(find_temp_dir());
#endif
}

void dir_delete_on_cleanup(const char *path)
{
	vec_add(dirs_to_delete, path);
}

void dir_delete_registered(void)
{
	FOREACH(const char *, dir, dirs_to_delete)
	{
		file_delete_dir(dir);
	}
	dirs_to_delete = NULL;
}

bool dir_make_recursive(char *path)
{
	size_t len = strlen(path);
	for (size_t i = len; i > 1; i--)
	{
		char c = path[i];
		if (c == '\\' || c == '/')
		{
			path[i] = '\0';
			dir_make_recursive(path);
			path[i] = c;
			break;
		}
	}
	return dir_make(path);
}

bool dir_change(const char *path)
{
#if (_MSC_VER)
	return SetCurrentDirectoryW(win_utf8to16(path));
#else
	return chdir(path) == 0;
#endif
}

static inline bool is_path_separator(char c)
{
#if PLATFORM_WINDOWS
	return c == '/' || c == '\\';
#else
	return c == '/';
#endif
}

const char *filename(const char *path)
{
	// Find the filename.
	for (size_t j = strlen(path); j > 0; j--)
	{
		switch (path[j - 1])
		{
			case '/':
			case '\\':
				return &path[j];
			default:
				break;
		}
	}
	return path;
}

/**
 * Split a file into path + filename, allocating memory for them and returning them in
 * the out params
 * 'foo' => '.' / 'foo'
 * '/' => false
 * '.' => false
 * '..' => false
 * 'bar/' => false
 *
 * @param path the path to extract the filename from.
 * @param filename_ptr the pointer to return the filename in.
 * @param directory_ptr the pointer to return the directory in.
 * @return false if only a directory could be found, true otherwise
 */
bool file_namesplit(const char *path, char** filename_ptr, char** directory_ptr)
{
	size_t len = strlen(path);
	if (len == 0) return false;
	size_t found_at = (size_t)-1;
	for (size_t i = len - 1; i > 0; i--)
	{
		if (is_path_separator(path[i]))
		{
			found_at = i;
			break;
		}
	}
	size_t file_len = (found_at != ((size_t)-1)) ? len - found_at - 1 : len;
	if (file_len == 1 && path[found_at + 1] == '.') return false;
	if (file_len == 2 && path[found_at + 1] == '.' && path[found_at + 2] == '.') return false;
	if (!file_len) return false;
	if (filename_ptr) *filename_ptr = str_copy(&path[len - file_len], file_len);
	if (!directory_ptr) return true;
	if (file_len < len)
	{
		size_t dir_len = len - file_len;
		*directory_ptr = str_copy(path, dir_len - 1);
	}
	else
	{
		*directory_ptr = calloc_string(2);
		(*directory_ptr)[0] = '.';
	}
	return true;
}

const char *file_expand_path(const char *path)
{
	if (path[0] == '~' && path[1] == '/')
	{
		char *home = getenv("HOME");
		if (!home) return &path[2];
		return str_printf("%s%s", home, &path[1]);
	}
	return path;
}

FILE *file_open_read(const char *path)
{
#if (_MSC_VER)
	return _wfopen(win_utf8to16(path), L"rb");
#else
	return fopen(path, "rb");
#endif
}

FILE *file_open_write(const char *path)
{
#if (_MSC_VER)
	return _wfopen(win_utf8to16(path), L"wb");
#else
	return fopen(path, "wb");
#endif
}

bool file_touch(const char *path)
{
#if (_MSC_VER)
	FILE *file = _wfopen(win_utf8to16(path), L"a");
#else
	FILE *file = fopen(path, "a");
#endif
	if (!file) return false;
	return fclose(file) == 0;
}

size_t file_clean_buffer(char *buffer, const char *path, size_t file_size)
{
	if (file_size == 0) return 0;
	size_t offset = 0;
	// Simple UTF16 detection
	if ((buffer[0] == (char)0xFF && buffer[1] == (char)0xFE) ||
		(buffer[0] == (char)0xFE && buffer[1] == (char)0xFF))
	{
		error_exit("The file \"%s\" does not seem to be an UTF8 file, is it perhaps UTF16?\n", path);
	}
	// Filter BOM
	if (buffer[0] == (char)0xEF && buffer[1] == (char)0xBB && buffer[2] == (char)0xBF)
	{
		offset += 3;
	}
	// Filter '\r' early.
	const char *first = offset ? buffer : memchr(buffer + offset, '\r', file_size - offset);
	if (first)
	{
		for (size_t i = first - buffer; i < file_size - offset; i++)
		{
			char c = buffer[i + offset];
			if (c == '\r')
			{
				offset++;
				i--;
				continue;
			}
			if (offset)
			{
				buffer[i] = c;
			}
		}
		file_size -= offset;
	}
	buffer[file_size] = '\0';
	return file_size;
}

bool file_write_all(const char *path, const char *data, size_t len)
{
	FILE *file = file_open_write(path);
	if (file == NULL) return false;
	bool success = len == fwrite(data, 1, len, file);
	fclose(file);
	return success;
}

char *file_read_all(const char *path, size_t *return_size)
{
	FILE *file = file_open_read(path);

	if (file == NULL)
	{
		error_exit("Could not open file \"%s\".\n", path);
	}

	fseek(file, 0L, SEEK_END);
	size_t file_size = (size_t)ftell(file);
	*return_size = file_size;
	rewind(file);

	char *buffer = (char *)MALLOC(file_size + 1);
	if (buffer == NULL)
	{
		error_exit("Not enough memory to read \"%s\".\n", path);
	}

	size_t bytes_read = fread(buffer, sizeof(char), file_size, file);
	if (bytes_read < file_size)
	{
		error_exit("Failed to read file \"%s\".\n", path);
	}
	ASSERT(bytes_read == file_size);

	buffer[bytes_read] = '\0';
	fclose(file);
	file_clean_buffer(buffer, path, file_size);
	return buffer;
}

static bool file_read(FILE *file, char *buffer, size_t *read)
{
	size_t to_read = *read;
	size_t total_read = 0;
	while (to_read > 0)
	{
		size_t bytes_read = fread(buffer, sizeof(char), to_read, file);
		total_read += bytes_read;
		to_read -= bytes_read;
		buffer += bytes_read;
		if (bytes_read < to_read)
		{
			if (feof(file)) goto DONE;
			if (ferror(file)) return false;
		}
	}
DONE:
	*read = total_read;
	return true;
}

static char zero[1];

char *file_read_binary(const char *path, size_t *size)
{
	size_t max_read = *size;
	FILE *file = file_open_read(path);

	if (file == NULL) return NULL;

	fseek(file, 0L, SEEK_END);
	size_t file_size = (size_t)ftell(file);

	if (!file_size)
	{
		*size = 0;
		return zero;
	}
	if (file_size > max_read) file_size = max_read;
	rewind(file);
	char *buffer = (char *)MALLOC(file_size + 1);
	if (buffer == NULL)
	{
		error_exit("Not enough memory to read \"%s\".\n", path);
	}
	buffer[file_size] = 0;
	*size = file_size;
	bool success = file_read(file, buffer, size);
	fclose(file);
	return success ? buffer : NULL;
}

static inline const char *lib_find(const char *exe_path, const char *rel_path)
{
	int mode;
	scratch_buffer_clear();
	scratch_buffer_printf("%s%sstd", exe_path, rel_path);
	DEBUG_LOG("Checking %s", scratch_buffer_to_string());
	int err = file_stat_mode(scratch_buffer_to_string(), &mode);

	// Not a dir or had error?
	if (err || !S_ISDIR(mode)) return NULL;

	DEBUG_LOG("Potential lib found, sanity check for libc...");
	scratch_buffer_append("/libc/libc.c3");
	err = file_stat_mode(scratch_buffer_to_string(), &mode);
	if (err || !S_ISREG(mode)) return NULL;

	const char *lib_path = str_printf("%s%s", exe_path, rel_path);
	INFO_LOG("Library path found at %s", lib_path);
	return lib_path;
}

const char *find_rel_exe_dir(const char *dir)
{
	const char *path = find_executable_path();
	INFO_LOG("Detected executable path at %s", path);
	int mode;
	const char *attempts[5] = { "/../", "/lib/", "/../lib/", "/", "/../../lib/" };

	for (size_t i = 0; i < 5; i++)
	{
		scratch_buffer_clear();
		scratch_buffer_printf("%s%s%s", path, attempts[i], dir);
		DEBUG_LOG("Checking %s", scratch_buffer_to_string());
		int err = file_stat_mode(scratch_buffer_to_string(), &mode);

		// Not a dir or had error?
		if (err || !S_ISDIR(mode)) continue;
		return scratch_buffer_to_string();
	}
	return NULL;
}

const char *find_lib_dir(void)
{
	char *lib_dir_env = getenv("C3C_LIB");
	if (lib_dir_env && strlen(lib_dir_env) > 0)
	{
		INFO_LOG("Using stdlib library from env 'C3C_LIB': %s.", lib_dir_env);
		if (!file_exists(lib_dir_env))
		{
			error_exit("Library path from 'C3C_LIB' environment variable: '%s', could not be resolved.", lib_dir_env);
		}
		return strdup(lib_dir_env);
	}
	const char *path = find_executable_path();

	INFO_LOG("Detected executable path at %s", path);

	const char *lib_path = NULL;
	if ((lib_path = lib_find(path, "/../lib/c3/"))) goto DONE;
	if ((lib_path = lib_find(path, "/../lib/"))) goto DONE;
	if ((lib_path = lib_find(path, "/lib/c3/"))) goto DONE;
	if ((lib_path = lib_find(path, "/lib/"))) goto DONE;
	if ((lib_path = lib_find(path, "/c3/"))) goto DONE;
	if ((lib_path = lib_find(path, "/"))) goto DONE;
	if ((lib_path = lib_find(path, "/../c3/"))) goto DONE;
	if ((lib_path = lib_find(path, "/../"))) goto DONE;
	if ((lib_path = lib_find(path, "/../../lib/c3/"))) goto DONE;
	if ((lib_path = lib_find(path, "/../../lib/"))) goto DONE;

	INFO_LOG("Could not find the standard library /lib/std/");
DONE:;
	return lib_path;
}

void file_create_folders(const char *name)
{
	scratch_buffer_clear();
	scratch_buffer_append(name);
	char *path = scratch_buffer_to_string();
	char *dir;
	if (!file_namesplit(path, NULL, &dir))
	{
		error_exit("Failed to split %s", name);
	}
	if (str_eq(dir, ".") || dir[0] == '\0') return;
	if (!file_exists(dir)) dir_make_recursive(dir);
	if (!file_exists(dir))
	{
		error_exit("Failed to create directory %s", dir);
	}
	if (!file_is_dir(dir))
	{
		error_exit("File %s is not a directory", dir);
	}
}

char *file_get_dir(const char *full_path)
{
	char *dir = NULL;
	file_get_dir_and_filename_from_full(full_path, NULL, &dir);
	return dir;
}

void file_get_dir_and_filename_from_full(const char *full_path, char **filename, char **dir_path)
{
	if (!file_namesplit(full_path, filename, dir_path))
	{
		error_exit("The filename could not be extracted from '%s'.", full_path);
	}
}

// Change to the closest directory upwards containing the project file, returns false if there is none.
bool file_find_top_dir(void)
{
	while (1)
	{
		int mode;
		const char *filename = file_exists(PROJECT_JSON5) ? PROJECT_JSON5 : PROJECT_JSON;
		int err = file_stat_mode(filename, &mode);

		// Error and the it's not a "missing file"?
		if (err && errno != ENOENT)
		{
			error_exit("Can't open %s: %s.", filename, strerror(errno));
		}

		// Everything worked and it's a regular file? We're done!
		if (!err && S_ISREG(mode)) return true; // NOLINT(hicpp-signed-bitwise)

		// Otherwise just continue upwards.
		// Note that symbolically linked files are ignored.
		char start_path[PATH_MAX + 1];
		getcwd(start_path, PATH_MAX);
		if (!dir_change(".."))
		{
			error_exit("Can't change directory to search for %s: %s.", PROJECT_JSON, strerror(errno));
		}
		char new_path[PATH_MAX + 1];
		getcwd(new_path, PATH_MAX);
		if (strcmp(new_path, start_path) != 0) continue;
		return false;
	}
}

bool file_has_suffix_in_list(const char *file_name, int name_len, const char **suffix_list, int suffix_count)
{
	for (int i = 0; i < suffix_count; i++)
	{
		const char *suffix = suffix_list[i];
		int len = (int)strlen(suffix);
		if (name_len < len + 1) continue;
		if (strncmp(&file_name[name_len - len], suffix, len) == 0) return true;
	}
	return false;
}

bool file_is_dir(const char *file)
{
	int mode;
	if (file_stat_mode(file, &mode)) return false;
	return S_ISDIR(mode);
}

bool file_exists(const char *path)
{
	int mode;
	if (file_stat_mode(path, &mode)) return false;
	return S_ISDIR(mode) || S_ISREG(mode);
}

bool file_executable_in_path(const char *name)
{
	if (!name || !name[0]) return false;

#if PLATFORM_WINDOWS
	// Like the shell, resolve a name without extension through PATHEXT.
	char *filename;
	if (file_namesplit(name, &filename, NULL) && !strchr(filename, '.'))
	{
		const char *pathext = getenv("PATHEXT");
		StringSlice exts = slice_from_string(pathext && pathext[0] ? pathext : ".COM;.EXE;.BAT;.CMD");
		while (exts.len)
		{
			StringSlice ext = slice_next_token(&exts, ';');
			if (ext.len && file_executable_in_path(str_cat_len(name, strlen(name), ext.ptr, ext.len))) return true;
		}
	}
#endif

	if (strchr(name, '/')
#if PLATFORM_WINDOWS
		|| strchr(name, '\\')
#endif
		)
	{
		return file_exists(name);
	}

	const char *path_env = getenv("PATH");
	if (!path_env) return false;

#if PLATFORM_WINDOWS
	const char separator = ';';
#else
	const char separator = ':';
#endif

	StringSlice path = slice_from_string(path_env);
	while (path.len)
	{
		StringSlice dir = slice_next_token(&path, separator);
		if (dir.len)
		{
			scratch_buffer_clear();
			scratch_buffer_append_len(dir.ptr, dir.len);
			const char *full_path = file_append_path_temp(scratch_buffer_to_string(), name);
			if (file_exists(full_path))
			{
				return true;
			}
		}
	}
	return false;
}

const char *file_path_relative_to(const char *path, const char *dir)
{
	if (!dir || !str_start_with(path, dir)) return NULL;
	path += strlen(dir);
	return *path == '/' ? path + 1 : NULL;
}

bool file_path_is_relative(const char *file_name)
{
	assert(file_name);
	size_t len = strlen(file_name);
	if (!len) return false;

	// returns !full_path condition
#if PLATFORM_WINDOWS
	return !(file_name[0] == '\\' || (len >= 2 && char_is_letter(file_name[0]) && file_name[1] == ':'));
#else
	return file_name[0] != '/';
#endif
}

#define PATH_BUFFER_SIZE 16384
static char path_buffer[PATH_BUFFER_SIZE];

const char *file_append_path_temp(const char *path, const char *name)
{
	size_t path_len = strlen(path);
	if (!path_len) return name;
	size_t name_len = strlen(name);
	if (path_len + name_len + 2 > PATH_BUFFER_SIZE)
	{
		error_exit("Error generating path from %s and %s: buffer max size exceeded.", path, name);
	}


	// format the string safely
	bool insert_separator = path[path_len - 1] != '/' && path[path_len - 1] != PATH_SEPARATOR;
	int written = insert_separator
		              ? snprintf(path_buffer, PATH_BUFFER_SIZE, "%s%c%s", path, PATH_SEPARATOR, name)
		              : snprintf(path_buffer, PATH_BUFFER_SIZE, "%s%s", path, name);

	// check if truncation occurred
	if (written < 0 || (size_t)written >= PATH_BUFFER_SIZE)
	{
		error_exit("Error generating path from %s and %s: snprintf truncation occurred.", path, name);
	}

	return path_buffer;
}

char *file_append_path(const char *path, const char *name)
{
	size_t path_len = strlen(path);
	if (!path_len) return str_dup(name);
#if PLATFORM_WINDOWS
	if (path[path_len - 1] == '\\') return str_cat(path, name);
	if (path[path_len - 1] == '/') return str_cat(path, name);
	return str_printf("%s\\%s", path, name);
#else
	if (path[path_len - 1] == '/') return str_cat(path, name);
	return str_printf("%s/%s", path, name);
#endif
}

#ifdef _MSC_VER
#include <direct.h>
#endif

void file_copy_file(const char *src_path, const char *dst_path, bool overwrite)
{
	ASSERT(src_path);
	ASSERT(dst_path);
#if (_MSC_VER)
	CopyFileW(win_utf8to16(src_path), win_utf8to16(dst_path), !overwrite);
#else
	scratch_buffer_clear();
	scratch_buffer_append("cp ");
	if (!overwrite) scratch_buffer_append("-u ");
	scratch_buffer_append_cmd_argument(src_path);
	scratch_buffer_append_char(' ');
	scratch_buffer_append_cmd_argument(dst_path);
	execute_cmd(scratch_buffer_to_string(), true, NULL, 2048);
#endif
}

bool file_delete_file(const char *path)
{
	ASSERT(path);
	if (!file_exists(path)) return false;
#if (_MSC_VER)
	return DeleteFileW(win_utf8to16(path));
#else
	return !unlink(path);
#endif
}

bool file_replace(const char *src_path, const char *dst_path)
{
	// A concurrent fetch may put its copy in place between our delete and our rename, then we just try again.
	for (int attempt = 0; attempt < 5; attempt++)
	{
		if (file_is_dir(dst_path)) file_delete_dir(dst_path);
		file_delete_file(dst_path);
#if (_MSC_VER)
		if (MoveFileW(win_utf8to16(src_path), win_utf8to16(dst_path))) return true;
#else
		if (!rename(src_path, dst_path)) return true;
#endif
	}
	return false;
}

void file_copy_dir(const char *src_path, const char *dst_path)
{
	scratch_buffer_push();
	scratch_buffer_append(PLATFORM_WINDOWS ? "robocopy " : "cp -rf ");
	scratch_buffer_append_cmd_argument(src_path);
	scratch_buffer_append_char(' ');
	scratch_buffer_append_cmd_argument(dst_path);
	if (PLATFORM_WINDOWS) scratch_buffer_append(" /E /MT >nul 2>&1");
	execute_cmd(scratch_buffer_to_string(), true, NULL, 2048);
	scratch_buffer_pop();
}

void file_delete_dir(const char *path)
{
	scratch_buffer_push();
	scratch_buffer_append(PLATFORM_WINDOWS ? "rmdir /S /Q " : "rm -rf ");
	scratch_buffer_append_cmd_argument(path);
	if (PLATFORM_WINDOWS) scratch_buffer_append(" >nul 2>&1");
	execute_cmd(scratch_buffer_to_string(), true, NULL, 2048);
	scratch_buffer_pop();
}

void file_delete_all_files_in_dir_with_suffix(const char *path, const char *suffix)
{
	ASSERT(path);
#if (_WIN32)
	const char *cmd = "del /q \"%s\\*%s\" >nul 2>&1";
#else
	const char *cmd = "rm -f \"%s/*%s\"";
#endif
	execute_cmd(str_printf(cmd, path, suffix), true, NULL, 2048);
}

#if (_MSC_VER)

#include <io.h>

void file_add_wildcard_files(const char ***files, const char *path, bool recursive, const char **suffix_list, int suffix_count)
{
	bool path_ends_with_slash = is_path_separator(path[strlen(path) - 1]);
	struct _wfinddata_t file_data;
	intptr_t file_handle;
	const char *search = str_printf(path_ends_with_slash ? "%s*.*" : "%s\\*.*", path);
	DEBUG_LOG("Search %s", search);
	if ((file_handle = _wfindfirst(win_utf8to16(search), &file_data)) == -1L)
	{
		error_exit("Can't open the directory '%s'. Please check the paths. %s", path, strerror(errno));
	}
	do
	{
		char *name = win_utf16to8(file_data.name);
		if (file_has_suffix_in_list(name, strlen(name), suffix_list, suffix_count))
		{
			char *format = path_ends_with_slash ? "%s%s" : "%s\\%s";
			vec_add(*files, str_printf(format, path, name));
			continue;
		}
		if (!(file_data.attrib & _A_SUBDIR)) continue;
		if (recursive)
		{
			if (file_data.name[0] == L'.') continue;
			char *format = path_ends_with_slash ? "%s%s" : "%s\\%s";
			char *new_path = str_printf(format, path, name);
			file_add_wildcard_files(files, new_path, true, suffix_list, suffix_count);
		}
	} while (_wfindnext(file_handle, &file_data) == 0);
	_findclose(file_handle);
}
#else

void file_add_wildcard_files(const char ***files, const char *path, bool recursive, const char **suffix_list, int suffix_count)
{
	size_t len = strlen(path);
	if (len == 0)
	{
		path = "./";
		len = 2;
	}
	DIR *dir = opendir(path);
	bool path_ends_with_slash = is_path_separator(path[len - 1]);
	if (!dir)
	{
		error_exit("Can't open the directory '%s'. Please check the paths. %s", path, strerror(errno));
	}
	struct dirent *ent;
	while ((ent = readdir(dir)))
	{
		size_t namelen = strlen(ent->d_name);
		if (namelen == 0 || ent->d_name[0] == '.') continue;
		DEBUG_LOG("Searching file %s", ent->d_name);
		if (namelen < 3 || !file_has_suffix_in_list(ent->d_name, namelen, suffix_list, suffix_count))
		{
			char *format = path_ends_with_slash ? "%s%s" : "%s/%s";
			char *new_path = str_printf(format, path, ent->d_name);
			bool is_directory;
			struct stat st;
			if (stat(new_path, &st))
			{
				DEBUG_LOG("Failed to stat %s", new_path);
				continue;
			}
			is_directory = S_ISDIR(st.st_mode);
			if (is_directory && ent->d_name[0] != '.' && recursive)
			{
				DEBUG_LOG("Enter sub dir %s", ent->d_name);
				file_add_wildcard_files(files, new_path, recursive, suffix_list, suffix_count);
			}
			continue;
		}
		char *format = path_ends_with_slash ? "%s%s" : "%s/%s";
		INFO_LOG("Added file %s", ent->d_name);
		vec_add(*files, str_printf(format, path, ent->d_name));
	}
	closedir(dir);
}

#endif

const char **target_expand_source_names(const char *base_dir, const char** dirs, const char **suffix_list, const char ***object_list_ref, const char ***llvm_ir_list_ref, int suffix_count, bool error_on_mismatch)
{
	const char **files = NULL;
	FOREACH(const char *, name, dirs)
	{
		if (base_dir) name = file_append_path(base_dir, name);
		INFO_LOG("Searching for sources in %s", name);
		size_t name_len = strlen(name);
		if (name_len < 1) goto INVALID_NAME;
		const char ***extra_list_ref = NULL;
		const char *extra_kind = "object file";
		if (object_list_ref && (str_has_suffix(name, ".o") || str_has_suffix(name, ".obj")))
		{
			extra_list_ref = object_list_ref;
		}
		else if (llvm_ir_list_ref && (str_has_suffix(name, ".ll") || str_has_suffix(name, ".bc")))
		{
			extra_list_ref = llvm_ir_list_ref;
			extra_kind = "LLVM IR file";
		}
		if (extra_list_ref)
		{
			if (!file_exists(name))
			{
				if (!error_on_mismatch) continue;
				error_exit("The %s '%s' could not be found.", extra_kind, name);
			}
			vec_add(*extra_list_ref, name);
			continue;
		}
		if (name[name_len - 1] == '*')
		{
			if (name_len == 1 || name[name_len - 2] == '/')
			{
				char *path = str_copy(name, name_len - 1);
				file_add_wildcard_files(&files, path, false, suffix_list, suffix_count);
				continue;
			}
			if (name[name_len - 2] != '*') goto INVALID_NAME;
			INFO_LOG("Searching for wildcard sources in %s", name);
			if (name_len == 2 || name[name_len - 3] == '/')
			{
				const char *path = str_copy(name, name_len - 2);
				DEBUG_LOG("Reduced path %s", path);
				file_add_wildcard_files(&files, path, true, suffix_list, suffix_count);
				continue;
			}
			goto INVALID_NAME;
		}
		if (!file_has_suffix_in_list(name, name_len, suffix_list, suffix_count)) goto INVALID_NAME;
		vec_add(files, name);
		continue;
		INVALID_NAME:
		if (file_is_dir(name))
		{
			file_add_wildcard_files(&files, name, true, suffix_list, suffix_count);
			continue;
		}
		if (!error_on_mismatch) continue;
		error_exit("File names must be a non-empty name followed by %s or they cannot be compiled: '%s' is invalid.", suffix_list[0], name);
	}
	return files;
}


#if PLATFORM_WINDOWS
static wchar_t *cmd_exe_command(const char *cmd)
{
	// cmd.exe may strip the first and last quote of a command, so give it a pair to strip.
	size_t len = strlen(cmd);
	char *quoted = cmalloc(len + 3);
	snprintf(quoted, len + 3, "\"%s\"", cmd);
	wchar_t *command = win_utf8to16(quoted);
	free(quoted);
	return command;
}
#endif

bool run_cmd(const char *cmd)
{
#if PLATFORM_WINDOWS
	wchar_t *command = cmd_exe_command(cmd);
	bool success = _wsystem(command) == 0; // NOLINT
	free(command);
	return success;
#else
	return system(cmd) == 0; // NOLINT
#endif
}

#define BUFSIZE 1024
char *execute_cmd(const char *cmd, bool ignore_failure, const char *stdin_string, size_t limit)
{
	char *result = NULL;
	bool success = execute_cmd_failable(cmd, &result, stdin_string, limit);
	if (!success)
	{
		if (ignore_failure) return "";
		if (result && strlen(result))
		{
			eprintf("+-- Command output --------------------+\n");
			eprintf("%s\n", result);
			eprintf("+--------------------------------------+\n");
		}
		error_exit("Failed to execute '%s'.", cmd);
	}
	return result;
}

bool execute_cmd_failable(const char *cmd, char **result, const char *stdin_string, size_t limit)
{
	DEBUG_LOG("Executing: %s", cmd);
	char buffer[BUFSIZE];
	char *output = "";
	FILE *process = NULL;
	const char *stdin_dir = NULL;
	if (stdin_string)
	{
		stdin_dir = dir_make_numbered("__c3temp");
		const char *stdin_name = file_append_path(stdin_dir, "stdin");
		FILE *f = fopen(stdin_name, "w");
		if (!f) error_exit("Failed to create temporary file '%s' for stdin.", stdin_name);
		fputs(stdin_string, f);
		fclose(f);
		cmd = strdup(cmd);
		scratch_buffer_clear();
#if (PLATFORM_WINDOWS)
		scratch_buffer_printf("%s < %s", cmd, stdin_name);
#else
		scratch_buffer_printf("cat %s | %s", stdin_name, cmd);
#endif
		free((char*)cmd);
		cmd = scratch_buffer_to_string();
	}
#if (PLATFORM_WINDOWS)
	wchar_t *command = cmd_exe_command(cmd);
	process = _wpopen(command, L"rb");
	free(command);
	if (!process) return false;
#else
	if (!(process = popen(cmd, "r"))) return false;
#endif
	unsigned len = 0;
	while (fgets(buffer, BUFSIZE - 1, process))
	{
		if (limit)
		{
			if (len > limit)
			{
				output = str_cat(output, " ... [TRUNCATED]");
				break;
			}
			len += strlen(buffer);
		}
		output = str_cat(output, buffer);
	}
#if PLATFORM_WINDOWS
	int err = _pclose(process);
#else
	int err = pclose(process);
#endif
	if (stdin_dir) file_delete_dir(stdin_dir);
	while (output[0] != 0)
	{
		switch (output[0])
		{
			case ' ':
			case '\t':
			case '\n':
			case '\r':
				output++;
				continue;
			default:
				break;
		}
		break;
	}
	*result = str_trim(output);
	return !err;
}

#if PLATFORM_WINDOWS

char *realpath(const char *path, char *const resolved_path)
{
	char *result = NULL == resolved_path ? ccalloc(PATH_MAX + 1, 1) : resolved_path;
	if (NULL == result) return NULL;
	wchar_t wide[PATH_MAX];
	DWORD len = GetFullPathNameW(win_utf8to16(path), PATH_MAX, wide, NULL);
	if (!len || len >= PATH_MAX || !WideCharToMultiByte(CP_UTF8, 0, wide, -1, result, PATH_MAX, NULL, NULL))
	{
		if (NULL == resolved_path) free(result);
		return NULL;
	}
	for (char *c = result; *c != '\0'; ++c)
	{
		if ('\\' == *c) *c = '/';
	}
	return result;
}

char *win_getcwd(char *buffer, int size)
{
	wchar_t wide[PATH_MAX];
	if (!_wgetcwd(wide, PATH_MAX)) return NULL;
	if (!WideCharToMultiByte(CP_UTF8, 0, wide, -1, buffer, size, NULL, NULL)) return NULL;
	return buffer;
}

#endif
