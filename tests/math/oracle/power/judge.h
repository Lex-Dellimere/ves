// Decides with MPFR whether the results for pairs are the correctly rounded ones.
#pragma once

#include <stdint.h>

#include "pairs.h"

typedef struct {
    uint64_t judged;
    uint64_t wrong;
    uint64_t farthest;
} PowerTally;

extern PowerTally tally;

// Runs the program on the pairs, judges its results and empties the list.
void judge_pairs(Pairs *pairs);
