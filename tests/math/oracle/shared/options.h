// Reads the values of options that have a least and a most.
#pragma once

#include <stdlib.h>

#include "failure.h"

// The thread arrays of the oracles hold this many.
enum { MOST_THREADS = 64 };

static inline int read_thread_count(const char *value) {
    int threads = atoi(value);

    if (threads < 1 || threads > MOST_THREADS) {
        stop_run("threads=%s is not from 1 to %d", value, MOST_THREADS);
    }

    return threads;
}
