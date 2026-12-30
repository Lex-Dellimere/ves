#include <stdint.h>
uint32_t limit = 7;
uint32_t scale_zero[600];
uint32_t shared_count;
uint32_t scale(uint32_t value) { shared_count++; scale_zero[value % 600] += value; return scale_zero[value % 600] * 2 + shared_count; }
