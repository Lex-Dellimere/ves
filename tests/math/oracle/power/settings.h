// The command line of oracle_power.
#pragma once

#include <stdint.h>

#include "formats.h"

typedef struct {
    const Format *format;
    const char *name;
    const char *program;
    // Whether the exponent is a whole number of 32 bits, and the base may be below 0.
    int is_whole;
    int shown;
} PowerSettings;

typedef struct {
    const char *list;
    // Of the chosen pairs one in so many is judged.
    uint64_t thin;
    uint64_t random_count;
    uint64_t seed;
} PowerRuns;

extern PowerSettings settings;
extern PowerRuns runs;

// Returns 0, or the exit code after it has said what is wrong.
int read_power_settings(int argument_count, char **arguments);
