// The threads of oracle64, which take the inputs 4096 at a time.
#include <math.h>
#include <mpfr.h>
#include <pthread.h>
#include <stdlib.h>

#include "double_words.h"
#include "failure.h"
#include "farthest.h"
#include "judge.h"
#include "options.h"
#include "report.h"
#include "settings.h"
#include "subnormal.h"

Tally64 tally;

static _Atomic uint64_t next_block;

static double round_exactly(mpfr_t input, mpfr_t exact, double number) {
    mpfr_set_d(input, number, MPFR_RNDN);
    int direction = settings.chosen->exact(exact, input, MPFR_RNDN);
    round_to_subnormal(exact, direction);

    return mpfr_get_d(exact, MPFR_RNDN);
}

static void judge_result(uint64_t given, uint64_t got, mpfr_t input, mpfr_t exact) {
    double number = double_from_bits(given);

    if (!isfinite(number) || number < settings.chosen->low || number > settings.chosen->high) {
        return;
    }

    double right = round_exactly(input, exact, number);
    tally.judged++;

    if (bits_of_double(right) == got) {
        return;
    }

    int64_t distance = llabs(
        place_of_double_bits(got) - place_of_double_bits(bits_of_double(right))
    );
    raise_farthest(&tally.farthest, distance);

    if (tally.wrong++ < (uint64_t)settings.shown) {
        print_wrong64(given, got, right);
    }
}

static void *work(void *given_inputs) {
    const Inputs *inputs = given_inputs;

    mpfr_set_emin(-1073);
    mpfr_set_emax(1024);

    mpfr_t input;
    mpfr_t exact;
    mpfr_inits2(53, input, exact, NULL);

    for (;;) {
        uint64_t first = next_block++ * 4096;

        if (first >= inputs->count) {
            break;
        }

        uint64_t last = first + 4096 < inputs->count ? first + 4096 : inputs->count;

        for (uint64_t i = first; i < last; i++) {
            judge_result(inputs->given[i], inputs->got[i], input, exact);
        }
    }

    mpfr_clears(input, exact, NULL);
    mpfr_free_cache();

    return NULL;
}

void judge_inputs(const Inputs *inputs) {
    next_block = 0;
    pthread_t threads[MOST_THREADS];

    for (int i = 0; i < settings.threads; i++) {
        start_thread(&threads[i], work, (void *)inputs);
    }

    for (int i = 0; i < settings.threads; i++) {
        pthread_join(threads[i], NULL);
    }
}
