// The lines that oracle_power writes.
#include <stdio.h>

#include "judge.h"
#include "report.h"
#include "settings.h"

void print_wrong_power(Pair pair, uint64_t got, uint64_t right) {
    printf(
        "  %a %a gives %016lx %a and should give %016lx %a\n",
        read_base(pair),
        read_exponent(pair),
        got,
        number_from_bits(settings.format, got),
        right,
        number_from_bits(settings.format, right)
    );
}

void print_power_summary(uint64_t listed, uint64_t chosen) {
    printf(
        "%s: %lu listed, %lu chosen, %lu random, %lu judged, %lu wrong, farthest %lu places, "
        "seed %lu\n",
        settings.name,
        listed,
        chosen,
        runs.random_count,
        tally.judged,
        tally.wrong,
        tally.farthest,
        runs.seed
    );
}
