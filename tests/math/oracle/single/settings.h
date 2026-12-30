// The command line of oracle32.
#pragma once

#include <stdint.h>
#include <stdio.h>

#include "functions.h"
#include "quick.h"

typedef struct {
    const Function32 *chosen;
    int pure;
    int search;
    int shown;
    long double share;
    FILE *hard;
} JudgeSettings;

typedef struct {
    const char *program;
    quick_function quick;
    int odd;
    int threads;
    uint64_t first;
    uint64_t last;
} RunSettings;

typedef struct {
    const char *path;
    uint64_t random_count;
    uint64_t seed;
} ListSettings;

extern JudgeSettings judging;
extern RunSettings running;
extern ListSettings listing;

// Returns 0, or the exit code after it has said what is wrong.
int read_settings32(int argument_count, char **arguments);
