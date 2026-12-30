// The command line of oracle_pair.
#pragma once

#include <stdint.h>

#include "functions.h"

typedef struct {
    const PairFunction *chosen;
    const char *program;
    int is_length;
    int pure;
    int shown;
} PairSettings;

typedef struct {
    const char *list;
    int cases;
    int thin;
    int threads;
    uint64_t random_count;
    uint64_t seed;
} PairRuns;

extern PairSettings settings;
extern PairRuns runs;

// Returns 0, or the exit code after it has said what is wrong.
int read_pair_settings(int argument_count, char **arguments);
