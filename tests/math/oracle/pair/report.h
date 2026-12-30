// What oracle_pair writes.
#pragma once

#include <stdint.h>

void print_wrong_pair(uint32_t first, uint32_t second, uint32_t got, uint32_t right);
void print_listed_summary(const char *label, uint64_t pairs, uint64_t wrong);
void print_random_summary(uint64_t pairs, uint64_t wrong, uint64_t by_mpfr);
void print_total_summary(void);
