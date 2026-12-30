// Quick checks of the bit counts, roots and inverse of 32 bits.
#include "quick/exact.h"

static inline uint64_t square(uint64_t number) {
    return number * number;
}

static inline int is_small(int64_t got) {
    return (uint64_t)got < 1ull << 20;
}

static inline int is_ones(uint32_t word, int64_t number, int64_t got) {
    (void)number;

    return got == __builtin_popcount(word);
}

static inline int is_leading(uint32_t word, int64_t number, int64_t got) {
    (void)number;

    return got == (word ? __builtin_clz(word) : 32);
}

static inline int is_trailing(uint32_t word, int64_t number, int64_t got) {
    (void)number;

    return got == (word ? __builtin_ctz(word) : 32);
}

static inline int is_root(uint32_t word, int64_t number, int64_t got) {
    (void)number;

    return is_small(got) && square(got) <= word && word < square(got + 1);
}

// The nearest root r has r * r - r < word <= r * r + r.
static inline int is_nearest_root(uint32_t word, int64_t number, int64_t got) {
    (void)number;

    return is_small(got)
        && square(got) + (uint64_t)got >= word
        && (got == 0 || square(got) - (uint64_t)got < word);
}

static inline int is_cube_root(uint32_t word, int64_t number, int64_t got) {
    (void)number;

    return is_small(got)
        && square(got) * (uint64_t)got <= word
        && word < square(got + 1) * (uint64_t)(got + 1);
}

// The floor of (2^64 - 1) / word is 2^32 + got.
static inline int is_inverse(uint32_t word, int64_t number, int64_t got) {
    (void)number;

    return !(word >> 31)
        || ((uint64_t)got >> 32 == 0
            && (unsigned __int128)(got + (1ll << 32)) * word < (unsigned __int128)1 << 64
            && (unsigned __int128)(got + (1ll << 32) + 1) * word >= (unsigned __int128)1 << 64);
}

DEFINE_EXACT_QUICK(ones, is_ones)
DEFINE_EXACT_QUICK(leading, is_leading)
DEFINE_EXACT_QUICK(trailing, is_trailing)
DEFINE_EXACT_QUICK(root, is_root)
DEFINE_EXACT_QUICK(nearest_root, is_nearest_root)
DEFINE_EXACT_QUICK(cube_root, is_cube_root)
DEFINE_EXACT_QUICK(inverse_32, is_inverse)
