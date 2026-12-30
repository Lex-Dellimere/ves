// The vector functions that settle most f32 inputs.
#pragma once

#include <stddef.h>

typedef void (*quick_function)(const double *restrict, double *restrict, size_t);

// NULL when no vector function has the name.
quick_function quick_of(const char *name);
