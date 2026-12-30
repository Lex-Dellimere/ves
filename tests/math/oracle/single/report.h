// What oracle32 writes.
#pragma once

#include <stddef.h>
#include <stdint.h>

void print_wrong32(uint32_t raw, float number, uint32_t got, float right);
void write_hard_case(uint32_t raw, float right);
void print_list_summary32(size_t listed, uint64_t seed);
void print_run_summary32(void);
