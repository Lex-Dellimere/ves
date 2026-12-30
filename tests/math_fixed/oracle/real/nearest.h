// Rounds a true value to a whole number, by a fast guess or by MPFR.
#ifndef REAL_NEAREST_H
#define REAL_NEAREST_H

#include "shared/judge.h"
#include <math.h>

// Writes the true value in units of the result to reals.out.
typedef void (*RealFunction)(Worker *worker, const int64_t *values);

// Ties go to even, and the result is kept within low and high.
int64_t find_nearest(
    Worker *worker,
    long double fast,
    long double margin,
    RealFunction exact,
    const int64_t *values,
    int64_t low,
    int64_t high
);

static inline long double margin_of(long double fast) {
    return fabsl(fast) * 0x1p-50L + 0x1p-30L;
}

static inline Verdict give_nearest(
    Worker *worker,
    double fast,
    RealFunction exact,
    const int64_t *values,
    int64_t low,
    int64_t high,
    uint64_t *right
) {
    *right = (uint64_t)find_nearest(worker, fast, margin_of(fast), exact, values, low, high);

    return INSIDE;
}

#endif
