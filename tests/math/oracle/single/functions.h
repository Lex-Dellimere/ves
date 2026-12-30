// The f32 functions of one argument that oracle32 knows.
#pragma once

#include <mpfr.h>

typedef int (*exact_function)(mpfr_t, const mpfr_t, mpfr_rnd_t);

typedef struct {
    const char *name;
    long double (*fast)(long double);
    exact_function exact;
    float low;
    float high;
} Function32;

// NULL when no function has the name.
const Function32 *find_function32(const char *name);
void print_function_names32(void);
