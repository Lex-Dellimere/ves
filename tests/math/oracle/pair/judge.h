// Decides whether the result for one pair is the correctly rounded one.
#pragma once

#include <mpfr.h>
#include <stdatomic.h>
#include <stdint.h>

typedef struct {
    mpfr_t one;
    mpfr_t two;
    mpfr_t out;
} Workspace;

typedef struct {
    _Atomic uint64_t tested;
    _Atomic uint64_t wrong;
    _Atomic uint64_t by_mpfr;
    _Atomic uint64_t beside;
    _Atomic int64_t farthest;
} PairTally;

extern PairTally tally;

// Sets the MPFR exponent range of f32 for the calling thread.
void open_workspace(Workspace *workspace);

// The first float of the pair is in the low half.
void judge_pair(Workspace *workspace, uint64_t pair, uint32_t got, int must_be_exact);

// Judges the listed pairs, writes one line under the label and empties the list.
void judge_listed(const char *label);
