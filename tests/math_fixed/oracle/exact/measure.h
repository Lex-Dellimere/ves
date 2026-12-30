// The errors of one function over its inputs, as parts of its stated error.
#ifndef EXACT_MEASURE_H
#define EXACT_MEASURE_H

#include "exact/exact.h"

typedef struct {
    mpfr_t far;
    mpfr_t bound;
    mpfr_t least;
} ErrorScratch;

typedef struct {
    uint64_t tested;
    uint64_t over;
    mpfr_t most;
    // The two random words of the case with the largest error.
    uint64_t worst[2];
} Measure;

// Counts one result, unless the right one is 2^64 or more in size.
void add_error(
    Measure *measure,
    ErrorScratch *scratch,
    const Stated *stated,
    const mpfr_t got,
    const mpfr_t right,
    const uint64_t words[2]
);

void print_measure(const Measure *measure, const char *name);

#endif
