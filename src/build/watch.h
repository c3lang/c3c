#pragma once

#include "build.h"
#include <signal.h>

typedef struct
{
	uint64_t hash;
	size_t files;
} WatchSnapshot;

WatchSnapshot watch_snapshot(BuildOptions *options, const char *root);
const char **watch_arguments(BuildOptions *options, int argc, const char *argv[]);
int watch_build(BuildOptions *options, int argc, const char *argv[]);
