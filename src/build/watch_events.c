#if defined(_WIN32) && !defined(_WIN32_WINNT)
#define _WIN32_WINNT 0x0600
#endif

#include <sys/stat.h>
#include "watch_events.h"
#include "utils/lib.h"
#include <errno.h>
#if PLATFORM_WINDOWS
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
static SRWLOCK watch_interrupt_lock = SRWLOCK_INIT;
static HANDLE watch_interrupt_queue;
#else
#include <fcntl.h>
#include <unistd.h>
#include <time.h>
#if defined(__linux__)
#include <sys/inotify.h>
#include <poll.h>
#else
#include <sys/event.h>
#include <sys/resource.h>
#if defined(__APPLE__)
#include <sys/sysctl.h>
#endif
#endif
#endif

typedef struct WatchEntry_
{
	struct WatchEntry_ *next;
	struct WatchEntry_ *hash_next;
	char *path;
	unsigned generation;
#if PLATFORM_WINDOWS
	HANDLE handle;
	OVERLAPPED overlapped;
	char buffer[65536];
	bool retiring;
#else
	int descriptor;
#endif
} WatchEntry;

struct WatchEvents_
{
	WatchEntry *entries;
	WatchEntry *buckets[1024];
	unsigned generation;
#if PLATFORM_WINDOWS
	HANDLE queue;
#else
	int queue;
	int wake[2];
#endif
};

static bool watch_separator(char c)
{
	return c == '/' || (PLATFORM_WINDOWS && c == '\\');
}

static bool watch_parent(char *path)
{
	size_t root = 1;
#if PLATFORM_WINDOWS
	if (path[0] && path[1] == ':') root = 3;
	else if (watch_separator(path[0]) && watch_separator(path[1]))
	{
		root = 2;
		while (path[root] && !watch_separator(path[root])) root++;
		if (path[root]) root++;
		while (path[root] && !watch_separator(path[root])) root++;
	}
#endif
	size_t len = strlen(path);
	while (len > root && watch_separator(path[len - 1])) path[--len] = 0;
	if (len <= root) return false;
	while (len > root && !watch_separator(path[len - 1])) len--;
	path[len > root ? len - 1 : root] = 0;
	return true;
}

static unsigned watch_bucket(const char *path)
{
	unsigned hash = 2166136261U;
	for (; *path; path++)
	{
		unsigned char c = (unsigned char)*path;
#if PLATFORM_WINDOWS
		if (c >= 'A' && c <= 'Z') c += 'a' - 'A';
#endif
		hash = (hash ^ c) * 16777619U;
	}
	return hash % 1024;
}

static void watch_entry_add(WatchEvents *events, WatchEntry *entry)
{
	unsigned bucket = watch_bucket(entry->path);
	entry->hash_next = events->buckets[bucket];
	events->buckets[bucket] = entry;
	entry->next = events->entries;
	events->entries = entry;
}

static void watch_entry_free(WatchEvents *events, WatchEntry *entry)
{
	WatchEntry **next = &events->buckets[watch_bucket(entry->path)];
	while (*next != entry) next = &(*next)->hash_next;
	*next = entry->hash_next;
	free(entry->path);
	free(entry);
}

#if defined(__linux__)
static void watch_remove(WatchEvents *events, WatchEntry *entry)
{
	for (WatchEntry *other = events->entries; other; other = other->next)
	{
		if (other != entry && other->descriptor == entry->descriptor) return;
	}
	inotify_rm_watch(events->queue, entry->descriptor);
}
#endif

WatchEvents *watch_events_create(void)
{
	WatchEvents *events = ccalloc(1, sizeof(WatchEvents));
#if PLATFORM_WINDOWS
	events->queue = CreateIoCompletionPort(INVALID_HANDLE_VALUE, NULL, 0, 0);
	if (!events->queue) error_exit("Could not create the watch completion port: %lu", GetLastError());
	AcquireSRWLockExclusive(&watch_interrupt_lock);
	watch_interrupt_queue = events->queue;
	ReleaseSRWLockExclusive(&watch_interrupt_lock);
#elif defined(__linux__)
	events->queue = inotify_init1(IN_CLOEXEC | IN_NONBLOCK);
	if (events->queue < 0) error_exit("Could not create the filesystem watcher: %s", strerror(errno));
#else
	struct rlimit limit;
	if (!getrlimit(RLIMIT_NOFILE, &limit))
	{
		rlim_t maximum = limit.rlim_max;
#if defined(__APPLE__)
		int kernel_maximum;
		size_t len = sizeof(kernel_maximum);
		if (!sysctlbyname("kern.maxfilesperproc", &kernel_maximum, &len, NULL, 0) && kernel_maximum > 0 &&
		    maximum > (rlim_t)kernel_maximum) maximum = (rlim_t)kernel_maximum;
#endif
		if (limit.rlim_cur < maximum)
		{
			limit.rlim_cur = maximum;
			setrlimit(RLIMIT_NOFILE, &limit);
		}
	}
	events->queue = kqueue();
	if (events->queue < 0) error_exit("Could not create the filesystem watcher: %s", strerror(errno));
	if (fcntl(events->queue, F_SETFD, FD_CLOEXEC)) error_exit("Could not protect the watch queue: %s", strerror(errno));
#endif

#if !PLATFORM_WINDOWS
	if (pipe(events->wake)) error_exit("Could not create the watch wake pipe: %s", strerror(errno));
	for (int i = 0; i < 2; i++)
	{
		if (fcntl(events->wake[i], F_SETFD, FD_CLOEXEC) || fcntl(events->wake[i], F_SETFL, O_NONBLOCK))
		{
			error_exit("Could not configure the watch wake pipe: %s", strerror(errno));
		}
	}
#if !defined(__linux__)
	struct kevent wake;
	EV_SET(&wake, events->wake[0], EVFILT_READ, EV_ADD, 0, 0, 0);
	if (kevent(events->queue, &wake, 1, NULL, 0, NULL) < 0)
	{
		error_exit("Could not register the watch wake pipe: %s", strerror(errno));
	}
#endif
#endif
	return events;
}

void watch_events_interrupt(WatchEvents *events)
{
#if !PLATFORM_WINDOWS
	if (!events) return;
	int error = errno;
	// A signal arriving just before the wait must still wake it.
	char byte = 0;
	ssize_t result UNUSED = write(events->wake[1], &byte, 1);
	errno = error;
#else
	(void)events;
	AcquireSRWLockShared(&watch_interrupt_lock);
	if (watch_interrupt_queue) PostQueuedCompletionStatus(watch_interrupt_queue, 0, 0, NULL);
	ReleaseSRWLockShared(&watch_interrupt_lock);
#endif
}

void watch_events_begin(WatchEvents *events)
{
	events->generation++;
}

#if PLATFORM_WINDOWS
static void watch_read(WatchEntry *entry)
{
	memset(&entry->overlapped, 0, sizeof(entry->overlapped));
	if (!ReadDirectoryChangesW(entry->handle, entry->buffer, sizeof(entry->buffer), FALSE,
	                          FILE_NOTIFY_CHANGE_FILE_NAME | FILE_NOTIFY_CHANGE_DIR_NAME |
	                          FILE_NOTIFY_CHANGE_LAST_WRITE | FILE_NOTIFY_CHANGE_SIZE | FILE_NOTIFY_CHANGE_ATTRIBUTES,
	                          NULL, &entry->overlapped, NULL))
	{
		error_exit("Could not watch '%s': %lu", entry->path, GetLastError());
	}
}
#endif

static void watch_register(WatchEvents *events, const char *input, bool directory UNUSED)
{
	char *path = cmalloc(strlen(input) + 1);
	strcpy(path, input);
#if PLATFORM_WINDOWS
	for (char *c = path; *c; c++) if (*c == '\\') *c = '/';
#endif
#if PLATFORM_WINDOWS || defined(__linux__)
	if (!directory && !watch_parent(path))
	{
		free(path);
		return;
	}
#endif
	for (;;)
	{
		WatchEntry *entry = events->buckets[watch_bucket(path)];
		for (; entry; entry = entry->hash_next)
		{
#if PLATFORM_WINDOWS
			if (entry->retiring) continue;
			if (!_stricmp(path, entry->path)) break;
#else
			if (str_eq(path, entry->path)) break;
#endif
		}
#if PLATFORM_WINDOWS
		if (entry)
		{
			entry->generation = events->generation;
			free(path);
			return;
		}
		uint16_t *wide = win_utf8to16(path);
		HANDLE handle = CreateFileW(wide, FILE_LIST_DIRECTORY, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
		                            NULL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OVERLAPPED, NULL);
		free(wide);
		if (handle == INVALID_HANDLE_VALUE)
		{
			DWORD error = GetLastError();
			if ((error == ERROR_FILE_NOT_FOUND || error == ERROR_PATH_NOT_FOUND) && watch_parent(path)) continue;
			error_exit("Could not watch '%s': %lu", path, error);
		}
		entry = ccalloc(1, sizeof(WatchEntry));
		entry->path = path;
		entry->handle = handle;
		if (!CreateIoCompletionPort(handle, events->queue, (ULONG_PTR)entry, 0))
		{
			error_exit("Could not register '%s' with the watch completion port: %lu", path, GetLastError());
		}
		watch_entry_add(events, entry);
		entry->generation = events->generation;
		watch_read(entry);
#elif defined(__linux__)
		int descriptor = inotify_add_watch(events->queue, path, IN_CREATE | IN_DELETE | IN_MODIFY | IN_ATTRIB |
		                                   IN_MOVED_FROM | IN_MOVED_TO | IN_DELETE_SELF | IN_MOVE_SELF | IN_ONLYDIR);
		if (descriptor < 0)
		{
			if ((errno == ENOENT || errno == ENOTDIR) && watch_parent(path)) continue;
			error_exit("Could not watch '%s': %s", path, strerror(errno));
		}
		if (!entry)
		{
			entry = ccalloc(1, sizeof(WatchEntry));
			entry->path = path;
			watch_entry_add(events, entry);
		}
		else
		{
			free(path);
			if (entry->descriptor != descriptor) watch_remove(events, entry);
		}
		entry->descriptor = descriptor;
		entry->generation = events->generation;
#else
		struct stat current, previous;
		if (entry && !stat(path, &current) && !fstat(entry->descriptor, &previous) &&
		    current.st_dev == previous.st_dev && current.st_ino == previous.st_ino)
		{
			entry->generation = events->generation;
			free(path);
			return;
		}
#if defined(__APPLE__)
		int descriptor = open(path, O_EVTONLY | O_CLOEXEC);
#else
		int descriptor = open(path, O_RDONLY | O_NONBLOCK | O_CLOEXEC);
#endif
		if (descriptor < 0)
		{
			if ((errno == ENOENT || errno == ENOTDIR) && watch_parent(path)) continue;
			error_exit("Could not watch '%s': %s", path, strerror(errno));
		}
		struct kevent change;
		EV_SET(&change, descriptor, EVFILT_VNODE, EV_ADD | EV_CLEAR,
		       NOTE_WRITE | NOTE_DELETE | NOTE_RENAME | NOTE_ATTRIB | NOTE_EXTEND | NOTE_REVOKE, 0, 0);
		if (kevent(events->queue, &change, 1, NULL, 0, NULL) < 0)
		{
			error_exit("Could not register '%s' with the filesystem watcher: %s", path, strerror(errno));
		}
		struct stat watched;
		if (stat(path, &current) || fstat(descriptor, &watched) ||
		    current.st_dev != watched.st_dev || current.st_ino != watched.st_ino)
		{
			close(descriptor);
			continue;
		}
		if (!entry)
		{
			entry = ccalloc(1, sizeof(WatchEntry));
			entry->path = path;
			watch_entry_add(events, entry);
		}
		else
		{
			free(path);
			close(entry->descriptor);
		}
		entry->descriptor = descriptor;
		entry->generation = events->generation;
#endif
		return;
	}
}

void watch_events_add(WatchEvents *events, const char *path, bool directory)
{
	if (!events) return;
#if PLATFORM_WINDOWS
	if (directory)
	{
		watch_register(events, path, true);
		char *parent = cmalloc(strlen(path) + 1);
		strcpy(parent, path);
		watch_parent(parent);
		watch_register(events, parent, true);
		free(parent);
		return;
	}
#endif
	watch_register(events, path, directory);
#if !PLATFORM_WINDOWS
#if defined(__linux__)
	if (!directory)
	{
		char *resolved = realpath(path, NULL);
		if (resolved)
		{
			if (!str_eq(resolved, path)) watch_register(events, resolved, false);
			free(resolved);
		}
	}
	else
#endif
	{
		char *parent = cmalloc(strlen(path) + 1);
		strcpy(parent, path);
		if (watch_parent(parent)) watch_register(events, parent, true);
		free(parent);
	}
#endif
}

void watch_events_end(WatchEvents *events)
{
	WatchEntry **next = &events->entries;
	while (*next)
	{
		WatchEntry *entry = *next;
		if (entry->generation == events->generation)
		{
			next = &entry->next;
			continue;
		}
#if PLATFORM_WINDOWS
		if (!entry->retiring)
		{
			// Cancelled reads retain their buffers until their queued completions arrive.
			entry->retiring = true;
			CancelIoEx(entry->handle, &entry->overlapped);
			CloseHandle(entry->handle);
		}
		next = &entry->next;
#else
#if defined(__linux__)
		watch_remove(events, entry);
#else
		close(entry->descriptor);
#endif
		*next = entry->next;
		watch_entry_free(events, entry);
#endif
	}
}

static uint64_t watch_milliseconds(void)
{
#if PLATFORM_WINDOWS
	return GetTickCount64();
#else
	struct timespec now;
	if (clock_gettime(CLOCK_MONOTONIC, &now)) error_exit("Could not read the watch clock: %s", strerror(errno));
	return (uint64_t)now.tv_sec * 1000 + (uint64_t)now.tv_nsec / 1000000;
#endif
}

void watch_events_debounce(WatchEvents *events, volatile sig_atomic_t *stopped)
{
	uint64_t deadline = watch_milliseconds() + 50;
	while (!*stopped)
	{
		uint64_t now = watch_milliseconds();
		if (now >= deadline || !watch_events_wait(events, stopped, (int)(deadline - now))) return;
	}
}

bool watch_events_wait(WatchEvents *events, volatile sig_atomic_t *stopped, int timeout_ms)
{
	uint64_t deadline = timeout_ms < 0 ? 0 : watch_milliseconds() + (unsigned)timeout_ms;
	while (!*stopped)
	{
		if (timeout_ms >= 0)
		{
			uint64_t now = watch_milliseconds();
			if (now >= deadline) return false;
			timeout_ms = (int)(deadline - now);
		}
#if PLATFORM_WINDOWS
		DWORD bytes;
		ULONG_PTR key;
		OVERLAPPED *overlapped;
		BOOL success = GetQueuedCompletionStatus(events->queue, &bytes, &key, &overlapped,
		                                              timeout_ms < 0 ? INFINITE : (DWORD)timeout_ms);
		if (!overlapped)
		{
			if (!success && GetLastError() == WAIT_TIMEOUT) return false;
			if (success)
			{
				*stopped = 1;
				return false;
			}
			error_exit("Could not wait for filesystem changes: %lu", GetLastError());
		}
		WatchEntry *entry = (WatchEntry *)key;
		if (entry->retiring)
		{
			WatchEntry **next = &events->entries;
			while (*next != entry) next = &(*next)->next;
			*next = entry->next;
			watch_entry_free(events, entry);
			continue;
		}
		if (!success)
		{
			DWORD error = GetLastError();
			if (error != ERROR_ACCESS_DENIED && error != ERROR_NOTIFY_ENUM_DIR)
			{
				error_exit("Could not read filesystem changes for '%s': %lu", entry->path, error);
			}
			WatchEntry **next = &events->entries;
			while (*next != entry) next = &(*next)->next;
			*next = entry->next;
			CloseHandle(entry->handle);
			watch_entry_free(events, entry);
			return true;
		}
		watch_read(entry);
		return true;
#elif defined(__linux__)
		struct pollfd descriptors[] = { { .fd = events->queue, .events = POLLIN }, { .fd = events->wake[0], .events = POLLIN } };
		int result = poll(descriptors, 2, timeout_ms);
		if (!result) return false;
		if (result < 0)
		{
			if (errno == EINTR) continue;
			error_exit("Could not wait for filesystem changes: %s", strerror(errno));
		}
		if (*stopped || descriptors[1].revents) return false;
		union
		{
			uint64_t alignment;
			char bytes[8192];
		} buffer;
		ssize_t len = read(events->queue, buffer.bytes, sizeof(buffer.bytes));
		if (len < 0)
		{
			if (errno == EAGAIN || errno == EINTR) continue;
			error_exit("Could not read filesystem changes: %s", strerror(errno));
		}
		bool changed = false;
		for (ssize_t offset = 0; offset < len;)
		{
			struct inotify_event *event = (struct inotify_event *)(buffer.bytes + offset);
			if (!(event->mask & IN_IGNORED)) changed = true;
			offset += sizeof(struct inotify_event) + event->len;
		}
		if (changed) return true;
#else
		struct kevent change;
		struct timespec timeout = { .tv_sec = timeout_ms / 1000, .tv_nsec = (timeout_ms % 1000) * 1000000L };
		int result = kevent(events->queue, NULL, 0, &change, 1, timeout_ms < 0 ? NULL : &timeout);
		if (!result) return false;
		if (result < 0)
		{
			if (errno == EINTR) continue;
			error_exit("Could not wait for filesystem changes: %s", strerror(errno));
		}
		if (result)
		{
			if (change.filter == EVFILT_READ && change.ident == (uintptr_t)events->wake[0]) return false;
			return true;
		}
#endif
	}
	return false;
}

void watch_events_destroy(WatchEvents *events)
{
#if PLATFORM_WINDOWS
	AcquireSRWLockExclusive(&watch_interrupt_lock);
	watch_interrupt_queue = NULL;
	ReleaseSRWLockExclusive(&watch_interrupt_lock);
	for (WatchEntry *entry = events->entries; entry; entry = entry->next)
	{
		if (!entry->retiring)
		{
			entry->retiring = true;
			CancelIoEx(entry->handle, &entry->overlapped);
			CloseHandle(entry->handle);
		}
	}
	while (events->entries)
	{
		DWORD bytes;
		ULONG_PTR key;
		OVERLAPPED *overlapped;
		BOOL success = GetQueuedCompletionStatus(events->queue, &bytes, &key, &overlapped, INFINITE);
		if (!overlapped)
		{
			if (success) continue;
			error_exit("Could not finish cancelling filesystem watches: %lu", GetLastError());
		}
		WatchEntry *entry = (WatchEntry *)key;
		WatchEntry **next = &events->entries;
		while (*next != entry) next = &(*next)->next;
		*next = entry->next;
		watch_entry_free(events, entry);
	}
	CloseHandle(events->queue);
#else
	while (events->entries)
	{
		WatchEntry *entry = events->entries;
		events->entries = entry->next;
#if !defined(__linux__)
		close(entry->descriptor);
#endif
		watch_entry_free(events, entry);
	}
	close(events->queue);
	close(events->wake[0]);
	close(events->wake[1]);
#endif
	free(events);
}
