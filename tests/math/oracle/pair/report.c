// The lines that oracle_pair writes.
#include <pthread.h>
#include <stdio.h>

#include "float_words.h"
#include "judge.h"
#include "report.h"
#include "settings.h"

static pthread_mutex_t output_lock = PTHREAD_MUTEX_INITIALIZER;

void print_wrong_pair(uint32_t first, uint32_t second, uint32_t got, uint32_t right) {
    pthread_mutex_lock(&output_lock);
    printf(
        "  %08x %08x (%.9g, %.9g) gives %08x %.9g and should give %08x %.9g\n",
        first,
        second,
        float_from_bits(first),
        float_from_bits(second),
        got,
        float_from_bits(got),
        right,
        float_from_bits(right)
    );
    pthread_mutex_unlock(&output_lock);
}

void print_listed_summary(const char *label, uint64_t pairs, uint64_t wrong) {
    printf(
        "%s, %s: %llu pairs, %llu wrong\n",
        settings.chosen->name,
        label,
        (unsigned long long)pairs,
        (unsigned long long)wrong
    );
}

void print_random_summary(uint64_t pairs, uint64_t wrong, uint64_t by_mpfr) {
    printf(
        "%s, random%s: %llu pairs, %llu wrong, %llu decided by MPFR, seed %llu\n",
        settings.chosen->name,
        settings.pure ? " (MPFR only)" : "",
        (unsigned long long)pairs,
        (unsigned long long)wrong,
        (unsigned long long)by_mpfr,
        (unsigned long long)runs.seed
    );
}

void print_total_summary(void) {
    printf(
        "%s: %llu wrong, farthest %lld places, %llu pairs beside the domain\n",
        settings.chosen->name,
        (unsigned long long)tally.wrong,
        (long long)tally.farthest,
        (unsigned long long)tally.beside
    );
}
