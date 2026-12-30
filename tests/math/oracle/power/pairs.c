// Pairs of numbers as the program under test reads them.
#include <math.h>
#include <stdlib.h>

#include "pairs.h"
#include "settings.h"

Pairs make_pairs(void) {
    return (Pairs){
        .given = malloc(PAIR_ROOM * sizeof(Pair)),
        .got = malloc((PAIR_ROOM + 1) * 8),
    };
}

static uint64_t bits_of_whole(double exponent) {
    double whole = fmax(fmin(nearbyint(exponent), INT32_MAX), INT32_MIN);

    return (uint32_t)(int32_t)whole;
}

Pair make_pair(double base, double exponent) {
    return (Pair){
        .base = bits_of_number(settings.format, base),
        .exponent = settings.is_whole
            ? bits_of_whole(exponent)
            : bits_of_number(settings.format, exponent),
    };
}

double read_base(Pair pair) {
    return number_from_bits(settings.format, pair.base);
}

double read_exponent(Pair pair) {
    if (settings.is_whole) {
        return (int32_t)pair.exponent;
    }

    return number_from_bits(settings.format, pair.exponent);
}

int is_in_domain(Pair pair) {
    double base = read_base(pair);
    double exponent = read_exponent(pair);

    if (!isfinite(base) || !isfinite(exponent)) {
        return 0;
    }

    if (settings.is_whole) {
        return base != 0 || exponent >= 0;
    }

    return base > 0 || (base == 0 && exponent >= 0);
}

void add_pair(Pairs *pairs, Pair pair) {
    if (pairs->count < PAIR_ROOM && is_in_domain(pair)) {
        pairs->given[pairs->count++] = pair;
    }
}
