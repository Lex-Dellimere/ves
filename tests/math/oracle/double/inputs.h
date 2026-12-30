// The inputs of oracle64 and the results that the program gives for them.
#pragma once

#include <stdint.h>

enum { BLOCK_SIZE = 1 << 22 }; /* inputs in memory at a time */

typedef struct {
    uint64_t *given;
    uint64_t *got;
    uint64_t count;
    // The most inputs that one run of the program takes.
    uint64_t size;
} Inputs;

typedef struct {
    uint64_t seed;
    uint64_t random_left;
    uint64_t spread_left;
} Draws;

// A NULL list gives no inputs.
Inputs read_inputs(const char *list);
void fill_inputs(Inputs *inputs, Draws *draws, double low, double high);
