#pragma once

#include <signal.h>

int run_subprocess(const char *name, const char **args);
int run_subprocess_interruptible(const char *name, const char **args, volatile sig_atomic_t *stopped);
