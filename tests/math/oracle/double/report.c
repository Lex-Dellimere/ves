// The lines that oracle64 writes.
#include <pthread.h>
#include <stdio.h>

#include "double_words.h"
#include "judge.h"
#include "report.h"
#include "settings.h"

static pthread_mutex_t output_lock = PTHREAD_MUTEX_INITIALIZER;

void print_wrong64(uint64_t given, uint64_t got, double right) {
    pthread_mutex_lock(&output_lock);
    printf(
        "  %016lx %a gives %016lx %a and should give %016lx %a\n",
        given,
        double_from_bits(given),
        got,
        double_from_bits(got),
        bits_of_double(right),
        right
    );
    pthread_mutex_unlock(&output_lock);
}

void print_missing_results(uint64_t back, uint64_t count) {
    printf(
        "%s: %lu results came back for %lu inputs, exit 0\n",
        settings.chosen->name,
        back,
        count
    );
}

void print_summary64(uint64_t listed, uint64_t seed) {
    printf(
        "%s: %lu listed, %lu random, %lu spread, %lu judged, %lu wrong, farthest %ld places, "
        "seed %lu\n",
        settings.chosen->name,
        listed,
        input_settings.random_count,
        input_settings.spread_count,
        (uint64_t)tally.judged,
        (uint64_t)tally.wrong,
        (int64_t)tally.farthest,
        seed
    );
}
