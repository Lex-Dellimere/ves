// The command line of oracle64.
#pragma once

#include <stdint.h>

#include "functions.h"

typedef struct {
    const Function64 *chosen;
    const char *program;
    int threads;
    int shown;
} Settings64;

typedef struct {
    const char *list;
    uint64_t random_count;
    uint64_t spread_count;
    uint64_t seed;
    double low;
    double high;
} InputSettings;

extern Settings64 settings;
extern InputSettings input_settings;

// Returns 0, or the exit code after it has said what is wrong.
int read_settings64(int argument_count, char **arguments);
