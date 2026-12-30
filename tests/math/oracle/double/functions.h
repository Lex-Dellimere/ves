// The f64 functions that oracle64 knows.
#pragma once

#include <mpfr.h>

typedef struct {
    const char *name;
    int (*exact)(mpfr_t, const mpfr_t, mpfr_rnd_t);
    // The domain.
    double low;
    double high;
    // Where random inputs lie.
    double from;
    double to;
} Function64;

// NULL when no function has the name.
const Function64 *find_function64(const char *name);
