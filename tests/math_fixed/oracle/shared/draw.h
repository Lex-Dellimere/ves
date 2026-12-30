// Random words that a seed and an index give, the same in the tested program.
#ifndef SHARED_DRAW_H
#define SHARED_DRAW_H

#include <stdint.h>

static inline uint64_t mix_bits(uint64_t word) {
    word = (word ^ (word >> 30)) * 0xBF58476D1CE4E5B9u;
    word = (word ^ (word >> 27)) * 0x94D049BB133111EBu;

    return word ^ (word >> 31);
}

// Mode 1 draws even bits, and any other mode draws numbers of every length.
static inline uint64_t draw_word(uint64_t seed, uint64_t index, int mode) {
    uint64_t word = mix_bits(seed + (index + 1) * 0x9E3779B97F4A7C15u);

    return mode == 1 ? word : word >> (mix_bits(word) & 63);
}

#endif
