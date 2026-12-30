// An f64 as its bits, and its place in the order of all f64 values.
#pragma once

#include <stdint.h>
#include <string.h>

static inline double double_from_bits(uint64_t word) {
    double number;
    memcpy(&number, &word, 8);

    return number;
}

static inline uint64_t bits_of_double(double number) {
    uint64_t word;
    memcpy(&word, &number, 8);

    return word;
}

static inline int64_t place_of_double_bits(uint64_t word) {
    return word >> 63 ? -(int64_t)(word << 1 >> 1) : (int64_t)word;
}
