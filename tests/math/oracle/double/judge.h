// Judges the f64 results in threads, against MPFR.
#pragma once

#include <stdatomic.h>
#include <stdint.h>

#include "inputs.h"

typedef struct {
    _Atomic uint64_t wrong;
    _Atomic uint64_t judged;
    _Atomic int64_t farthest;
} Tally64;

extern Tally64 tally;

// At most 64 threads.
void judge_inputs(const Inputs *inputs);
