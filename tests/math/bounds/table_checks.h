// The checks of one width. A program links one of tables32.c and tables64.c for it.
#pragma once

#include <mpfr.h>

// first, second and third are MPFR numbers of 400 bits that the checks may use.
void check_tables(mpfr_t first, mpfr_t second, mpfr_t third);

// Sets result to 2^(index / parts).
void set_power_of_two(mpfr_t result, int index, int parts);
