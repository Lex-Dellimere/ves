// The error of the entries of one table, and the line that says whether it is in bounds.
#pragma once

#include <mpfr.h>
#include <stdint.h>

// The error of one number held in units of 2^-places, in those units. The low word may be 0.
double error_of(uint64_t high, uint64_t low, int is_wide, const mpfr_t exact, int places);

void start_range(void);
void take_error(double error);
void finish_range(const char *name, double low, double high);

// How many ranges left their bounds.
int count_failed_ranges(void);
