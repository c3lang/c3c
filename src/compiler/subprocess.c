#if defined(_WIN32) && !defined(_WIN32_WINNT)
#define _WIN32_WINNT 0x0600
#endif

#include "../utils/common.h"
#include "../utils/lib.h"
#include <errno.h>
#include "subprocess.h"

#if PLATFORM_POSIX
static volatile sig_atomic_t *volatile subprocess_stopped;
#include <sys/wait.h>
#include <signal.h>

#if __has_include(<spawn.h>) && !defined(__ANDROID__)
#define HAS_POSIX_SPAWN 1
#include <spawn.h>
extern char **environ;
#else
#define HAS_POSIX_SPAWN 0
#endif

pid_t cpid;
#endif

#if PLATFORM_WINDOWS
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
static SRWLOCK subprocess_lock = SRWLOCK_INIT;
static HANDLE subprocess_cancel;
#endif

#if PLATFORM_POSIX
void signal_to_subprocess(int sig)
{
	if (subprocess_stopped) *subprocess_stopped = sig;
	int error = errno;
	if (cpid > 0) kill(subprocess_stopped ? -cpid : cpid, subprocess_stopped ? SIGKILL : sig);
	errno = error;
}
#endif

#if PLATFORM_WINDOWS
static BOOL WINAPI subprocess_console_handler(DWORD event)
{
	if (event != CTRL_C_EVENT && event != CTRL_BREAK_EVENT) return FALSE;
	AcquireSRWLockShared(&subprocess_lock);
	BOOL handled = subprocess_cancel != NULL;
	if (handled) SetEvent(subprocess_cancel);
	ReleaseSRWLockShared(&subprocess_lock);
	return handled;
}
#endif

int run_subprocess_interruptible(const char *name, const char **args, volatile sig_atomic_t *stopped)
{
#if PLATFORM_WINDOWS
	// https://docs.microsoft.com/en-us/windows/win32/procthread/creating-a-child-process-with-redirected-input-and-output
	HANDLE job = NULL;
	HANDLE cancel = NULL;
	bool handler_installed = false;
	bool completed = false;
	int status = -1;
	DWORD error = 0;
	const char *operation = NULL;
	PROCESS_INFORMATION piProcInfo = { 0 };
	if (stopped)
	{
		job = CreateJobObjectW(NULL, NULL);
		JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits = { 0 };
		limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
		if (!job || !SetInformationJobObject(job, JobObjectExtendedLimitInformation, &limits, sizeof(limits)))
		{
			operation = "create watch process job";
			goto windows_error;
		}
		cancel = CreateEventW(NULL, TRUE, FALSE, NULL);
		if (!cancel)
		{
			operation = "create watch cancellation event";
			goto windows_error;
		}
		AcquireSRWLockExclusive(&subprocess_lock);
		subprocess_cancel = cancel;
		ReleaseSRWLockExclusive(&subprocess_lock);
		if (!SetConsoleCtrlHandler(subprocess_console_handler, TRUE))
		{
			operation = "install watch process console handler";
			goto windows_error;
		}
		handler_installed = true;
		if (*stopped) SetEvent(cancel);
	}

	STARTUPINFOW siStartInfo;
	ZeroMemory(&siStartInfo, sizeof(siStartInfo));
	siStartInfo.cb = sizeof(STARTUPINFOW);
	// NOTE: theoretically setting NULL to std handles should not be a problem
	// https://docs.microsoft.com/en-us/windows/console/getstdhandle?redirectedfrom=MSDN#attachdetach-behavior
	// TODO: check for errors in GetStdHandle
	siStartInfo.hStdError = GetStdHandle(STD_ERROR_HANDLE);
	siStartInfo.hStdOutput = GetStdHandle(STD_OUTPUT_HANDLE);
	siStartInfo.hStdInput = GetStdHandle(STD_INPUT_HANDLE);
	siStartInfo.dwFlags |= STARTF_USESTDHANDLES;

	scratch_buffer_clear();
	bool name_needs_quoting = strpbrk(name, "\t\v ") != NULL;
	if (name_needs_quoting) scratch_buffer_append_char('"');
	scratch_buffer_append(name);
	if (name_needs_quoting) scratch_buffer_append_char('"');
	for (int i = 0; i < vec_size(args); i++)
	{
		scratch_buffer_append_char(' ');
		scratch_buffer_append_cmd_argument(args[i]);
	}
	LPWSTR command_line = win_utf8to16(scratch_buffer_to_string());
	BOOL bSuccess = CreateProcessW(
		NULL,
		command_line,
		NULL,
		NULL,
		TRUE,
		stopped ? CREATE_SUSPENDED : 0,
		NULL,
		NULL,
		&siStartInfo,
		&piProcInfo);
	if (!bSuccess) error = GetLastError();
	free(command_line);

	if (!bSuccess)
	{
		operation = "create child process";
		goto windows_cleanup;
	}

	if (stopped)
	{
		if (!AssignProcessToJobObject(job, piProcInfo.hProcess))
		{
			operation = "assign watch process job";
			goto windows_error;
		}
		if (ResumeThread(piProcInfo.hThread) == (DWORD)-1)
		{
			operation = "resume watch process";
			goto windows_error;
		}
	}
	CloseHandle(piProcInfo.hThread);
	piProcInfo.hThread = NULL;

	HANDLE handles[] = { cancel, piProcInfo.hProcess };
	DWORD result = stopped ? WaitForMultipleObjects(2, handles, FALSE, INFINITE)
	                       : WaitForSingleObject(piProcInfo.hProcess, INFINITE);
	if (stopped && result == WAIT_OBJECT_0)
	{
		*stopped = 1;
		if (!TerminateJobObject(job, 130))
		{
			operation = "terminate watch process job";
			goto windows_error;
		}
		result = WaitForSingleObject(piProcInfo.hProcess, INFINITE);
	}
	if (result == WAIT_FAILED)
	{
		operation = "wait on child process";
		goto windows_error;
	}

	DWORD exit_status;
	if (!GetExitCodeProcess(piProcInfo.hProcess, &exit_status))
	{
		operation = "get child process exit code";
		goto windows_error;
	}
	completed = true;
	status = (int)exit_status;
	goto windows_cleanup;

windows_error:
	error = GetLastError();
windows_cleanup:
	if (handler_installed) SetConsoleCtrlHandler(subprocess_console_handler, FALSE);
	if (stopped)
	{
		AcquireSRWLockExclusive(&subprocess_lock);
		if (cancel && WaitForSingleObject(cancel, 0) == WAIT_OBJECT_0) *stopped = 1;
		subprocess_cancel = NULL;
		if (cancel) CloseHandle(cancel);
		ReleaseSRWLockExclusive(&subprocess_lock);
	}
	if (!completed && piProcInfo.hProcess) TerminateProcess(piProcInfo.hProcess, 1);
	if (job) CloseHandle(job);
	if (!completed && piProcInfo.hProcess) WaitForSingleObject(piProcInfo.hProcess, INFINITE);
	if (piProcInfo.hThread) CloseHandle(piProcInfo.hThread);
	if (piProcInfo.hProcess) CloseHandle(piProcInfo.hProcess);
	if (operation) eprintf("Could not %s: %lu\n", operation, error);
	return status;
#else
	int exit_status = -1;
	bool child_waited = false;
	const char **args_null = cmalloc(sizeof(char *) * ((size_t)vec_size(args) + 2));
	args_null[0] = name;
	for (int i = 0; i < vec_size(args); i++) args_null[i + 1] = args[i];
	args_null[vec_size(args) + 1] = NULL;
	sigset_t blocked, old_mask;
	sigemptyset(&blocked);
	sigaddset(&blocked, SIGINT);
	if (stopped) sigaddset(&blocked, SIGTERM);
	if (sigprocmask(SIG_BLOCK, &blocked, &old_mask))
	{
		eprintf("Could not block subprocess signals: %s\n", strerror(errno));
		free(args_null);
		return -1;
	}
	struct sigaction action = { .sa_handler = signal_to_subprocess }, old_sigint, old_sigterm;
	sigemptyset(&action.sa_mask);
	if (sigaction(SIGINT, &action, &old_sigint))
	{
		eprintf("Could not install subprocess SIGINT handler: %s\n", strerror(errno));
		sigprocmask(SIG_SETMASK, &old_mask, NULL);
		free(args_null);
		return -1;
	}
	if (stopped && sigaction(SIGTERM, &action, &old_sigterm))
	{
		eprintf("Could not install subprocess SIGTERM handler: %s\n", strerror(errno));
		sigaction(SIGINT, &old_sigint, NULL);
		sigprocmask(SIG_SETMASK, &old_mask, NULL);
		free(args_null);
		return -1;
	}
	cpid = 0;
	subprocess_stopped = stopped;

#if HAS_POSIX_SPAWN
	posix_spawnattr_t attr;
	{
		int status = posix_spawnattr_init(&attr);
		if (status)
		{
			eprintf("Could not initialize subprocess attributes: %s\n", strerror(status));
			goto cleanup;
		}
		status = posix_spawnattr_setsigmask(&attr, &old_mask);
		if (!status && stopped) status = posix_spawnattr_setpgroup(&attr, 0);
		if (!status) status = posix_spawnattr_setflags(&attr, POSIX_SPAWN_SETSIGMASK | (stopped ? POSIX_SPAWN_SETPGROUP : 0));
		if (status)
		{
			eprintf("Could not set subprocess attributes: %s\n", strerror(status));
			posix_spawnattr_destroy(&attr);
			goto cleanup;
		}
	}
	int spawn_status = posix_spawnp(&cpid, name, NULL, &attr, (char *const *)args_null, environ);
	posix_spawnattr_destroy(&attr);
	if (spawn_status != 0)
	{
		eprintf("Could not spawn child process %s: %s\n", name, strerror(spawn_status));
		cpid = 0;
		goto cleanup;
	}
#else
	cpid = fork();
	if (cpid < 0)
	{
		eprintf("Could not fork child process %s: %s\n", name, strerror(errno));
		cpid = 0;
		goto cleanup;
	}

	if (cpid == 0)
	{
		if (stopped && setpgid(0, 0)) _exit(1);
		sigaction(SIGINT, &old_sigint, NULL);
		if (stopped) sigaction(SIGTERM, &old_sigterm, NULL);
		sigprocmask(SIG_SETMASK, &old_mask, NULL);
		if (execvp(name, (char *const *)args_null) < 0)
		{
			eprintf("Could not exec child process %s: %s\n", name, strerror(errno));
			_exit(1);
		}
		exit(0);
	}
#endif

#if !HAS_POSIX_SPAWN
	if (stopped && setpgid(cpid, cpid) && errno != EACCES && errno != ESRCH)
	{
		eprintf("Could not set subprocess group: %s\n", strerror(errno));
		kill(cpid, SIGKILL);
		goto cleanup;
	}
#endif
	if (stopped && *stopped) kill(-cpid, SIGKILL);
	if (sigprocmask(SIG_SETMASK, &old_mask, NULL))
	{
		eprintf("Could not restore subprocess signal mask: %s\n", strerror(errno));
		goto cleanup;
	}
	for (;;)
	{
		int wstatus = 0;
		pid_t waited = waitpid(cpid, &wstatus, 0);
		if (waited < 0)
		{
			if (errno != EINTR)
			{
				eprintf("Could not wait on %s (pid %d): %s\n", name, cpid, strerror(errno));
				goto cleanup;
			}
			continue;
		}

		if (WIFEXITED(wstatus))
		{
			child_waited = true;
			exit_status = WEXITSTATUS(wstatus);
			goto cleanup;
		}

		if (WIFSIGNALED(wstatus))
		{
			child_waited = true;
			eprintf("Program interrupted by signal %d.\n", WTERMSIG(wstatus));
			goto cleanup;
		}
	}

cleanup:
	if (sigprocmask(SIG_BLOCK, &blocked, NULL)) eprintf("Could not block subprocess signals during cleanup: %s\n", strerror(errno));
	if (stopped && cpid > 0) kill(-cpid, SIGKILL);
	if (stopped && cpid > 0 && !child_waited)
	{
		while (waitpid(cpid, NULL, 0) < 0 && errno == EINTR) {}
	}
	cpid = 0;
	subprocess_stopped = NULL;
	if (sigaction(SIGINT, &old_sigint, NULL)) eprintf("Could not restore subprocess SIGINT handler: %s\n", strerror(errno));
	if (stopped && sigaction(SIGTERM, &old_sigterm, NULL)) eprintf("Could not restore subprocess SIGTERM handler: %s\n", strerror(errno));
	if (sigprocmask(SIG_SETMASK, &old_mask, NULL)) eprintf("Could not restore subprocess signal mask: %s\n", strerror(errno));
	free(args_null);
	return exit_status;
#endif
}

int run_subprocess(const char *name, const char **args)
{
	return run_subprocess_interruptible(name, args, NULL);
}
