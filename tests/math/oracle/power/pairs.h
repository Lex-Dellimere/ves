// The pairs that one run of the program under test takes, and its results.
#pragma once

#include <stdint.h>

enum { PAIR_ROOM = 1 << 20 };

typedef struct {
    uint64_t base;
    uint64_t exponent;
} Pair;

typedef struct {
    Pair *given;
    uint64_t *got;
    uint64_t count;
} Pairs;

Pairs make_pairs(void);

// The exponent becomes the nearest whole number where the function takes one.
Pair make_pair(double base, double exponent);
double read_base(Pair pair);
double read_exponent(Pair pair);

// Whether the function takes the pair.
int is_in_domain(Pair pair);

// Drops a pair past PAIR_ROOM.
void add_pair(Pairs *pairs, Pair pair);
