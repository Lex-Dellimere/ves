// The error of one path over random inputs.
#pragma once

#include <mpfr.h>
#include <stdint.h>

#include "wide_value.h"

typedef struct {
    const char *name;
    Value (*wide_value)(uint32_t);
    int (*exact)(mpfr_t, const mpfr_t, mpfr_rnd_t);
    // The bits of the least and the largest input.
    uint32_t low;
    uint32_t last;
    int is_signed;
} Path;

// Draws count inputs, moves state on and writes one line.
void measure_path(const Path *path, long count, uint64_t *state);
