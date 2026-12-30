// Draws blocks of inputs and walks their stretches with forward differences.
#define _GNU_SOURCE
#include <math.h>
#include <mpfr.h>
#include <pthread.h>
#include <stdlib.h>
#include <string.h>
#include <sys/random.h>

#include "double_words.h"
#include "congruence.h"
#include "failure.h"
#include "functions.h"
#include "options.h"
#include "random_words.h"
#include "search.h"
#include "settings.h"

enum { DEGREE = 4, PRECISION = 260 };

typedef struct {
    wide value[DEGREE + 1];
    wide slope[DEGREE + 1];
} Differences;

static time_t end_time;
static uint64_t blocks;

static double draw_part(uint64_t *seed) {
    return (double)(next_random(seed) >> 11) * 0x1p-53;
}

// Half of the inputs lie evenly in the domain and half evenly in their exponents.
static double draw_input(uint64_t *seed) {
    double low = settings.chosen->low;
    double high = settings.chosen->high;
    uint64_t choice = next_random(seed);

    if (choice & 1) {
        return low + (high - low) * draw_part(seed);
    }

    double top = log2(fmin(fabs(high), 0x1p1022));
    double bottom = log2(settings.small);
    double number = exp2(bottom + (top - bottom) * draw_part(seed));

    if (low < 0 && choice & 2) {
        number = -number;
    }

    return number;
}

// Returns whether all results of the block have one exponent, which scale then holds.
static int find_scale(mpfr_t result, mpfr_t input, uint64_t start_bits, long *scale) {
    double first = double_from_bits(start_bits);
    double last = double_from_bits(start_bits + STEP * (uint64_t)STRETCHES);

    mpfr_set_d(input, first, MPFR_RNDN);
    find_result(result, input);

    if (!mpfr_regular_p(result)) {
        return 0;
    }

    *scale = mpfr_get_exp(result);

    mpfr_set_d(input, last, MPFR_RNDN);
    find_result(result, input);

    return mpfr_regular_p(result) && mpfr_get_exp(result) == *scale && *scale >= -1021;
}

static void take_samples(
    mpfr_t result,
    mpfr_t input,
    uint64_t start_bits,
    long scale,
    Differences *differences
) {
    for (int i = 0; i <= DEGREE; i++) {
        uint64_t place = start_bits + (uint64_t)i * STEP;
        double number = double_from_bits(place);
        differences->value[i] = place_of(result, input, number, scale);
        double neighbour = double_from_bits(place + 1);
        differences->slope[i] = place_of(result, input, neighbour, scale) - differences->value[i];
    }
}

static void take_differences(Differences *differences) {
    for (int k = 1; k <= DEGREE; k++) {
        for (int i = DEGREE; i >= k; i--) {
            differences->value[i] -= differences->value[i - 1];
            differences->slope[i] -= differences->slope[i - 1];
        }
    }
}

static void step_differences(Differences *differences) {
    for (int k = 0; k < DEGREE; k++) {
        differences->value[k] += differences->value[k + 1];
        differences->slope[k] += differences->slope[k + 1];
    }
}

// Reports each input of the stretch whose line comes within room of a tie.
static void search_stretch(
    mpfr_t result,
    mpfr_t input,
    uint64_t stretch_bits,
    const Differences *differences
) {
    const uint64_t room = (uint64_t)1 << (64 - 26);
    uint64_t value = (uint64_t)(differences->value[0] >> 64);
    uint64_t slope = (uint64_t)(differences->slope[0] >> 64);
    uint64_t target = -(value + room);

    for (uint64_t from = 0; from < STEP;) {
        uint64_t low = target - slope * from;
        wide offset = low + 2 * room < low
            ? 0
            : least_solution(slope, (wide)1 << 64, low, (wide)low + 2 * room, 0);

        if (offset + from >= STEP) {
            break;
        }

        uint64_t place = stretch_bits + from + (uint64_t)offset;
        report_input(result, input, double_from_bits(place));
        from += (uint64_t)offset + 1;
    }
}

static void search_block(mpfr_t result, mpfr_t input, uint64_t start_bits, long scale) {
    Differences differences;
    take_samples(result, input, start_bits, scale, &differences);
    take_differences(&differences);

    for (int j = 0; j < STRETCHES; j++) {
        search_stretch(result, input, start_bits + (uint64_t)j * STEP, &differences);
        step_differences(&differences);
    }
}

static void *work(void *given) {
    uint64_t seed = (uint64_t)(uintptr_t)given;
    mpfr_t result;
    mpfr_t input;
    mpfr_inits2(PRECISION, result, input, NULL);

    while (time(NULL) < end_time) {
        double number = draw_input(&seed);
        draw_partner(&seed);

        if (!(number > settings.chosen->low && number < settings.chosen->high) || number == 0) {
            continue;
        }

        uint64_t start_bits = bits_of_double(number);
        start_bits &= ~(uint64_t)(STEP * (uint64_t)STRETCHES - 1);
        long scale;

        if (!find_scale(result, input, start_bits, &scale)) {
            continue;
        }

        search_block(result, input, start_bits, scale);
        __atomic_add_fetch(&blocks, 1, __ATOMIC_RELAXED);
    }

    mpfr_clears(result, input, NULL);
    mpfr_free_cache();

    return NULL;
}

void search_until(time_t end) {
    end_time = end;
    pthread_t threads[MOST_THREADS];

    for (long i = 0; i < settings.threads; i++) {
        uint64_t seed;

        if (getentropy(&seed, 8)) {
            abort();
        }

        start_thread(&threads[i], work, (void *)(uintptr_t)seed);
    }

    for (int i = 0; i < settings.threads; i++) {
        pthread_join(threads[i], NULL);
    }
}

uint64_t count_blocks(void) {
    return blocks;
}
