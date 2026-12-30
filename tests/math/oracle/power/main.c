// Compares a program's powers with the correctly rounded ones, which MPFR decides.
#include <stdio.h>
#include <stdlib.h>
#include <sys/random.h>

#include "cases.h"
#include "judge.h"
#include "list_lines.h"
#include "random.h"
#include "report.h"
#include "settings.h"

// A line holds the base and the exponent as C writes them.
static int take_pair(const char *line, void *list) {
    char *middle;
    char *end;
    double base = strtod(line, &middle);
    double exponent = strtod(middle, &end);

    if (middle == line || end == middle || !ends_word(end)) {
        return 0;
    }

    add_pair(list, make_pair(base, exponent));

    return 1;
}

static uint64_t judge_listed(Pairs *pairs) {
    if (runs.list) {
        read_list(runs.list, take_pair, pairs);
    }

    judge_pairs(pairs);

    return tally.judged;
}

// The seed says which of the pairs are left, so other runs judge other ones.
static void judge_thinned(Pairs *pairs) {
    uint64_t kept = 0;

    for (uint64_t i = runs.seed % runs.thin; i < pairs->count; i += runs.thin) {
        pairs->given[kept++] = pairs->given[i];
    }

    pairs->count = kept;
    judge_pairs(pairs);
}

static uint64_t judge_chosen(Pairs *pairs) {
    uint64_t before = tally.judged;
    add_edges(pairs);
    judge_thinned(pairs);
    add_exact_results(pairs);
    judge_thinned(pairs);
    add_limits(pairs);
    judge_thinned(pairs);

    return tally.judged - before;
}

static void judge_random(Pairs *pairs) {
    uint64_t state = runs.seed;

    for (uint64_t left = runs.random_count; left > 0; left--) {
        add_pair(pairs, draw_pair(&state));

        if (pairs->count == PAIR_ROOM || left == 1) {
            judge_pairs(pairs);
        }
    }
}

int main(int argument_count, char **arguments) {
    int failure = read_power_settings(argument_count, arguments);

    if (failure) {
        return failure;
    }

    setvbuf(stdout, NULL, _IOLBF, 0);

    if (!runs.seed && getentropy(&runs.seed, 8)) {
        abort();
    }

    Pairs pairs = make_pairs();
    uint64_t listed = judge_listed(&pairs);
    uint64_t chosen = judge_chosen(&pairs);
    judge_random(&pairs);
    print_power_summary(listed, chosen);

    return tally.wrong != 0;
}
