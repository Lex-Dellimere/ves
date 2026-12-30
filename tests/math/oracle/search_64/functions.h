// The functions of hard64 and the lines that it writes for their inputs.
#pragma once

#include <mpfr.h>
#include <stdint.h>

#include "settings.h"

// NULL when no function has the name.
const HardFunction *find_hard_function(const char *name);

// Draws the number of a power that stays the same for the next block of the calling thread.
void draw_partner(uint64_t *seed);

// f(input), or the power of input and its partner.
void find_result(mpfr_t result, mpfr_t input);

// f(number) in units of the last place of an f64 near scale, its fraction as 128 bits, plus a half.
wide place_of(mpfr_t result, mpfr_t input, double number, long scale);

// Writes the input when its exact result has the least count of equal bits.
void report_input(mpfr_t result, mpfr_t input, double number);

uint64_t count_found(void);
