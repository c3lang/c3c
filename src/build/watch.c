#include <sys/stat.h>
#include "watch.h"
#include "watch_events.h"
#include "utils/lib.h"
#include "compiler/subprocess.h"
#include <errno.h>
#if PLATFORM_WINDOWS
#define WIN32_LEAN_AND_MEAN
#define TokenType WindowsTokenType
#define MAX_PRIORITY WindowsMAX_PRIORITY
#include <windows.h>
#undef TokenType
#undef MAX_PRIORITY
#include <fcntl.h>
#include <io.h>
#else
#include <dirent.h>
#include <unistd.h>
#endif

static volatile sig_atomic_t watch_stopped;
static WatchEvents *volatile watch_active_events;
#if PLATFORM_WINDOWS
static volatile LONG watch_console_stopped;
#endif

static bool watch_cancelled(void)
{
#if PLATFORM_WINDOWS
	if (InterlockedCompareExchange(&watch_console_stopped, 0, 0)) watch_stopped = 1;
#endif
	return watch_stopped != 0;
}

static bool watch_equal(WatchSnapshot a, WatchSnapshot b)
{
	return a.hash == b.hash && a.files == b.files;
}

static char *watch_join(const char *base, const char *path)
{
	size_t len = strlen(base);
	char *result = cmalloc(len + strlen(path) + 2);
	memcpy(result, base, len);
	result[len] = '/';
	strcpy(result + len + 1, path);
	return result;
}

const char **watch_arguments(BuildOptions *options, int argc, const char *argv[])
{
	const char **args = NULL;
	int watch_index = 0;
	for (int i = 1; i < argc; i++)
	{
		if (watch_index < vec_size(options->watch_arg_indices) && i == options->watch_arg_indices[watch_index])
		{
			watch_index++;
			continue;
		}
		vec_add(args, argv[i]);
	}
	return args;
}

static uint64_t watch_hash(uint64_t hash, const void *data, size_t len)
{
	const unsigned char *bytes = data;
	for (size_t i = 0; i < len; i++) hash = (hash ^ bytes[i]) * UINT64_C(1099511628211);
	return hash;
}

static FILE *watch_open(const char *path)
{
#if PLATFORM_WINDOWS
	uint16_t *wide = win_utf8to16(path);
	HANDLE handle = CreateFileW(wide, GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
	                            NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
	free(wide);
	if (handle == INVALID_HANDLE_VALUE) return NULL;
	int descriptor = _open_osfhandle((intptr_t)handle, _O_RDONLY | _O_BINARY);
	if (descriptor < 0)
	{
		CloseHandle(handle);
		return NULL;
	}
	FILE *file = _fdopen(descriptor, "rb");
	if (!file) _close(descriptor);
	return file;
#else
	return fopen(path, "rb");
#endif
}

static void watch_file(WatchEvents *events, WatchSnapshot *snapshot, const char *path)
{
	watch_events_add(events, path, false);
	uint64_t hash = watch_hash(UINT64_C(14695981039346656037), path, strlen(path));
	FILE *file = watch_open(path);
	unsigned char status = file ? 1 : 0;
	if (file)
	{
		unsigned char buffer[8192];
		size_t len;
		while (!watch_cancelled() && (len = fread(buffer, 1, sizeof(buffer), file))) hash = watch_hash(hash, buffer, len);
		if (ferror(file)) status = 2;
		fclose(file);
	}
	snapshot->hash += watch_hash(hash, &status, 1);
	snapshot->files++;
}

static char *watch_path(const char *base, const char *path)
{
	char *joined = file_path_is_relative(path) ? watch_join(base, path) : NULL;
	if (joined) path = joined;
#if PLATFORM_WINDOWS
	char *resolved = realpath(path, NULL);
	free(joined);
	if (!resolved) error_exit("Could not resolve watch path '%s'.", base);
	return resolved;
#else
	char *result = cmalloc(strlen(path) + 1);
	result[0] = '/';
	size_t write = 1;
	for (size_t read = 1; path[read];)
	{
		while (path[read] == '/') read++;
		size_t start = read;
		while (path[read] && path[read] != '/') read++;
		size_t len = read - start;
		if (!len || (len == 1 && path[start] == '.')) continue;
		if (len == 2 && path[start] == '.' && path[start + 1] == '.')
		{
			while (write > 1 && result[--write] != '/') {}
			continue;
		}
		if (write > 1) result[write++] = '/';
		memmove(result + write, path + start, len);
		write += len;
	}
	result[write] = 0;
	free(joined);
	return result;
#endif
}

static bool watch_path_within(const char *path, const char *entry)
{
	if (!entry) return false;
	size_t len = strlen(entry);
#if PLATFORM_WINDOWS
	bool matches = _strnicmp(path, entry, len) == 0;
#else
	bool matches = strncmp(path, entry, len) == 0;
#endif
	return matches && (!path[len] || path[len] == '/' || (PLATFORM_WINDOWS && path[len] == '\\'));
}

static bool watch_excluded(const char *path, const char **excluded)
{
	for (int i = 0; excluded[i]; i++) if (watch_path_within(path, excluded[i])) return true;
	return false;
}

static bool watch_suffix(const char *path)
{
	static const char *suffixes[] = { ".c3", ".c3i", ".c", ".h", ".json", ".json5", ".c3l" };
	return file_has_suffix_in_list(path, strlen(path), suffixes, sizeof(suffixes) / sizeof(suffixes[0]));
}

static void watch_directory(WatchEvents *events, WatchSnapshot *snapshot, const char *path, bool recursive, const char **excluded)
{
	if (watch_excluded(path, excluded)) return;
	watch_events_add(events, path, true);
#if PLATFORM_WINDOWS
	char *search = watch_join(path, "*");
	uint16_t *wide = win_utf8to16(search);
	free(search);
	WIN32_FIND_DATAW data;
	HANDLE handle = FindFirstFileW(wide, &data);
	free(wide);
	if (handle == INVALID_HANDLE_VALUE) return;
	do
	{
		if (watch_cancelled()) break;
		if (data.cFileName[0] == L'.') continue;
		char *name = win_utf16to8(data.cFileName);
		char *entry = watch_join(path, name);
		free(name);
		if (watch_excluded(entry, excluded))
		{
			free(entry);
			continue;
		}
		if (data.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY)
		{
			if (recursive && !(data.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT))
			{
				watch_directory(events, snapshot, entry, true, excluded);
			}
		}
		else if (watch_suffix(entry)) watch_file(events, snapshot, entry);
		free(entry);
	} while (FindNextFileW(handle, &data));
	FindClose(handle);
#else
	DIR *dir = opendir(path);
	if (!dir) return;
	struct dirent *ent;
	while ((ent = readdir(dir)))
	{
		if (watch_cancelled()) break;
		if (ent->d_name[0] == '.') continue;
		char *entry = watch_join(path, ent->d_name);
		if (watch_excluded(entry, excluded))
		{
			free(entry);
			continue;
		}
		struct stat st;
		if (lstat(entry, &st))
		{
			free(entry);
			continue;
		}
		if (S_ISDIR(st.st_mode))
		{
			if (recursive) watch_directory(events, snapshot, entry, true, excluded);
		}
		else if ((S_ISREG(st.st_mode) || S_ISLNK(st.st_mode)) && watch_suffix(entry))
		{
			watch_file(events, snapshot, entry);
		}
		free(entry);
	}
	closedir(dir);
#endif
}

static void watch_source(WatchEvents *events, WatchSnapshot *snapshot, const char *base, const char *source, const char **excluded)
{
	size_t len = strlen(source);
	if (!len) return;
	bool recursive = true;
	char *pattern = NULL;
	bool wildcard = source[len - 1] == '*';
	if (wildcard)
	{
		recursive = len > 1 && source[len - 2] == '*';
		pattern = cmalloc(len + 1);
		strcpy(pattern, source);
		pattern[len - (recursive ? 2 : 1)] = 0;
		source = pattern;
		if (!source[0]) source = ".";
	}
	char *path = watch_path(base, source);
	free(pattern);
	if (!watch_excluded(path, excluded))
	{
		if (wildcard || file_is_dir(path)) watch_directory(events, snapshot, path, recursive, excluded);
		else watch_file(events, snapshot, path);
	}
	free(path);
}

static WatchSnapshot watch_scan(BuildOptions *options, const char *root, WatchEvents *events)
{
	if (events) watch_events_begin(events);
	WatchSnapshot snapshot = { 0 };
	const char *excluded[] = { options->build_dir, options->output_dir, options->header_out,
	                          options->output_name, options->is_project ? "build" : NULL,
	                          options->is_project ? "out" : NULL,
	                          options->command == COMMAND_STATIC_LIB || options->command == COMMAND_DYNAMIC_LIB ? "headers" : NULL,
	                          NULL };
	char *library = NULL;
	if (options->command == COMMAND_SOURCE_LIB && options->output_name)
	{
		library = cmalloc(strlen(options->output_name) + 5);
		strcpy(library, options->output_name);
		strcat(library, ".c3l");
		excluded[7] = library;
	}
	const char *paths[sizeof(excluded) / sizeof(excluded[0]) + 1] = { 0 };
	unsigned count = 0;
	for (unsigned i = 0; i < sizeof(excluded) / sizeof(excluded[0]); i++)
	{
		if (!excluded[i]) continue;
		char *path = watch_path(root, excluded[i]);
		if (str_eq(path, root)) free(path);
		else paths[count++] = path;
	}
	free(library);
	if (options->is_project) watch_directory(events, &snapshot, root, true, paths);
	FOREACH(const char *, source, options->files) watch_source(events, &snapshot, root, source, paths);
	if (events) watch_events_end(events);
	for (unsigned i = 0; i < count; i++) free((void *)paths[i]);
	return snapshot;
}

WatchSnapshot watch_snapshot(BuildOptions *options, const char *root)
{
	return watch_scan(options, root, NULL);
}

#if PLATFORM_WINDOWS
static BOOL WINAPI watch_console_handler(DWORD event)
{
	if (event != CTRL_C_EVENT && event != CTRL_BREAK_EVENT) return FALSE;
	InterlockedExchange(&watch_console_stopped, 1);
	watch_events_interrupt(NULL);
	return TRUE;
}
#else
static void watch_signal_handler(int sig)
{
	watch_stopped = sig;
	watch_events_interrupt(watch_active_events);
}
#endif

static bool watch_project(const char *root)
{
	char *json = watch_join(root, PROJECT_JSON);
	char *json5 = watch_join(root, PROJECT_JSON5);
	bool found = file_exists(json) || file_exists(json5);
	free(json);
	free(json5);
	return found;
}

int watch_build(BuildOptions *options, int argc, const char *argv[])
{
	const char **args = watch_arguments(options, argc, argv);
	char *root = realpath(options->path ? options->path : ".", NULL);
	if (!root) error_exit("Could not resolve the watch directory: %s", strerror(errno));
	if (options->is_project)
	{
		char *candidate = realpath(root, NULL);
		while (candidate && !watch_project(candidate))
		{
			char *parent = watch_join(candidate, "..");
			char *resolved = realpath(parent, NULL);
			free(parent);
			if (!resolved || str_eq(resolved, candidate))
			{
				free(resolved);
				break;
			}
			free(candidate);
			candidate = resolved;
		}
		if (candidate && watch_project(candidate))
		{
			free(root);
			root = candidate;
		}
		else free(candidate);
	}
	watch_stopped = 0;
#if PLATFORM_WINDOWS
	InterlockedExchange(&watch_console_stopped, 0);
	if (!SetConsoleCtrlHandler(watch_console_handler, TRUE)) error_exit("Could not install the watch console handler.");
#else
	void (*old_sigint)(int) = signal(SIGINT, watch_signal_handler);
	void (*old_sigterm)(int) = signal(SIGTERM, watch_signal_handler);
#endif
	watch_active_events = watch_events_create();
	WatchSnapshot snapshot = watch_scan(options, root, watch_active_events);
	while (!watch_cancelled())
	{
		int status = run_subprocess_interruptible(argv[0], args, &watch_stopped);
		if (watch_cancelled()) break;
		if (options->verbosity_level > 0) fprintf(stderr, "Watch: build finished (%d).\n", status);
		if (options->verbosity_level >= 0) fprintf(stderr, "Watching for changes.\n");
		fflush(stderr);
		while (!watch_cancelled())
		{
			if (!watch_events_wait(watch_active_events, &watch_stopped, -1)) break;
			watch_events_debounce(watch_active_events, &watch_stopped);
			if (watch_cancelled()) break;
			// A full scan also recovers changes lost when the native event queue overflows.
			WatchSnapshot changed = watch_scan(options, root, watch_active_events);
			bool rebuild = !watch_equal(snapshot, changed);
			snapshot = changed;
			if (rebuild) break;
		}
	}
	WatchEvents *events = watch_active_events;
	watch_active_events = NULL;
	watch_events_destroy(events);
#if PLATFORM_WINDOWS
	SetConsoleCtrlHandler(watch_console_handler, FALSE);
#else
	signal(SIGINT, old_sigint);
	signal(SIGTERM, old_sigterm);
#endif
	free(root);
#if PLATFORM_WINDOWS
	return 130;
#else
	return 128 + watch_stopped;
#endif
}
