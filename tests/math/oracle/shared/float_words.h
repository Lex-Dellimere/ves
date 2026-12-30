// An f32 as its bits, and its place in the order of all f32 values.
#pragma once

#include <stdint.h>
#include <string.h>

static inline float float_from_bits(uint32_t word) {
    float number;
    memcpy(&number, &word, 4);

    return number;
}

static inline uint32_t bits_of_float(float number) {
    uint32_t word;
    memcpy(&word, &number, 4);

    return word;
}

static inline int64_t place_of_float_bits(uint32_t word) {
    return word >> 31 ? -(int64_t)(word & 0x7fffffff) : (int64_t)word;
}
