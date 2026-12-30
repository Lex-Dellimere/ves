// The lines that oracle32 writes.
#include <pthread.h>
#include <stdio.h>

#include "float_words.h"
#include "judge.h"
#include "report.h"
#include "settings.h"

static pthread_mutex_t output_lock = PTHREAD_MUTEX_INITIALIZER;

void print_wrong32(uint32_t raw, float number, uint32_t got, float right) {
    pthread_mutex_lock(&output_lock);
    printf(
        "  %08x %.9g gives %08x %.9g and should give %08x %.9g\n",
        raw,
        number,
        got,
        float_from_bits(got),
        bits_of_float(right),
        right
    );
    pthread_mutex_unlock(&output_lock);
}

void write_hard_case(uint32_t raw, float right) {
    pthread_mutex_lock(&output_lock);
    fprintf(judging.hard, "%08x %08x\n", raw, bits_of_float(right));
    pthread_mutex_unlock(&output_lock);
}

void print_list_summary32(size_t listed, uint64_t seed) {
    printf(
        "%s: %zu listed and %llu random inputs, %llu wrong, farthest %lld places, seed %llu\n",
        judging.chosen->name,
        listed,
        (unsigned long long)listing.random_count,
        (unsigned long long)tally.wrong,
        (long long)tally.farthest,
        (unsigned long long)seed
    );
}

void print_run_summary32(void) {
    printf(
        "%s%s%s: %llu inputs, %llu wrong, farthest %lld places, %llu decided by MPFR\n",
        judging.chosen->name,
        judging.pure ? " (MPFR only)" : "",
        running.odd ? " (one MPFR result for x and -x)" : "",
        (unsigned long long)tally.tested,
        (unsigned long long)tally.wrong,
        (long long)tally.farthest,
        (unsigned long long)tally.by_mpfr
    );
}
