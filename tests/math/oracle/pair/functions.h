// The f32 functions of two arguments.
#pragma once

#include <mpfr.h>

typedef struct {
    const char *name;
    long double (*fast)(long double, long double);
    int (*exact)(mpfr_t, const mpfr_t, const mpfr_t, mpfr_rnd_t);
} PairFunction;

// NULL when no function has the name.
const PairFunction *find_pair_function(const char *name);
int is_length_function(const PairFunction *function);
