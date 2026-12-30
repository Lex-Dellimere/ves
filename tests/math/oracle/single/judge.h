// Decides whether one f32 result is the correctly rounded one.
#pragma once

#include <mpfr.h>
#include <stdatomic.h>
#include <stdint.h>

typedef struct {
    _Atomic uint64_t tested;
    _Atomic uint64_t wrong;
    _Atomic uint64_t by_mpfr;
    _Atomic int64_t farthest;
} Tally32;

extern Tally32 tally;

// input and exact are MPFR numbers of 24 bits that the calling thread owns.
void judge_input(uint32_t raw, uint32_t got, mpfr_t input, mpfr_t exact);
