#pragma once

#include "utils/common.h"
#include <signal.h>

typedef struct WatchEvents_ WatchEvents;

WatchEvents *watch_events_create(void);
void watch_events_destroy(WatchEvents *events);
void watch_events_begin(WatchEvents *events);
void watch_events_add(WatchEvents *events, const char *path, bool directory);
void watch_events_end(WatchEvents *events);
void watch_events_interrupt(WatchEvents *events);
bool watch_events_wait(WatchEvents *events, volatile sig_atomic_t *stopped, int timeout_ms);
void watch_events_debounce(WatchEvents *events, volatile sig_atomic_t *stopped);
