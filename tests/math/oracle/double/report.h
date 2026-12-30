// What oracle64 writes.
#pragma once

#include <stdint.h>

void print_wrong64(uint64_t given, uint64_t got, double right);
void print_missing_results(uint64_t back, uint64_t count);
void print_summary64(uint64_t listed, uint64_t seed);
