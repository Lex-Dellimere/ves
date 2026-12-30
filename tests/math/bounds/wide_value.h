// The wide values of the kernels, and the word operations that they are made of.
#pragma once

#include <stdint.h>

typedef unsigned __int128 wide;
typedef __int128 wide_signed;

// size * 2^-place is the value before rounding.
typedef struct {
    wide_signed size;
    int place;
} Value;

static inline uint64_t high(uint64_t first, uint64_t second) {
    return (wide)first * second >> 64;
}

static inline int64_t signed_high(wide_signed first, wide_signed second) {
    return first * second >> 64;
}

static inline uint64_t least_of(uint64_t first, uint64_t second) {
    return first < second ? first : second;
}

static const uint64_t top_bit = (uint64_t)1 << 63;

// The fraction of an f32 with its leading one.
static inline uint64_t fraction_of(uint32_t raw) {
    return (raw & 0x7FFFFF) | 0x800000;
}
