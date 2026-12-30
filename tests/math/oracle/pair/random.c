// Random pairs and the threads that judge them, each with its own copy of the program.
#include <mpfr.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdlib.h>
#include <sys/random.h>

#include "child.h"
#include "failure.h"
#include "judge.h"
#include "options.h"
#include "random.h"
#include "random_words.h"
#include "report.h"
#include "settings.h"

// Moves the exponent of second near to that of first, so that the quotient is near a chosen power.
static uint32_t choose_second_exponent(uint32_t first, uint32_t second, uint64_t choice) {
    int wide = choice & 8 ? 4 : 15;
    int exponent = (int)(first >> 23 & 255);
    int distance = (int)(choice >> 8 & 0xffff) % (2 * wide + 1) - wide;
    int field = exponent + distance;

    if (field < 0 || field > 254) {
        field = 254 - (field & 127);
    }

    return (second & 0x807fffff) | (uint32_t)field << 23;
}

// Near exponents, any bits, small numbers, short fractions, or a quotient near a chosen exponent.
uint64_t draw_pair(uint64_t *state) {
    uint64_t words = next_random(state);
    uint64_t choice = next_random(state);
    uint32_t first = (uint32_t)words;
    uint32_t second = (uint32_t)(words >> 32);

    switch (choice & 15) {
        case 0:
        case 1:
        case 2:
            break;

        case 3:
            first &= 0x87ffffff;
            second &= 0x87ffffff;
            break;

        case 4:
            first &= 0x80ffffff;
            second &= 0x80ffffff;
            break;

        case 5:
            first &= 0xffffffffu << (choice >> 8 & 15) << 8;
            second &= 0xffffffffu << (choice >> 12 & 15) << 8;
            break;

        default:
            second = choose_second_exponent(first, second, choice);
            break;
    }

    return first | (uint64_t)second << 32;
}

static _Atomic uint64_t next_block;

// Each block has its own stream, so that the pairs do not depend on the number of threads.
static void draw_block(uint64_t number, uint64_t *pairs) {
    uint64_t state = runs.seed ^ (number * 0xD1342543DE82EF95u);
    next_random(&state);

    for (int i = 0; i < BLOCK_SIZE; i++) {
        pairs[i] = draw_pair(&state);
    }
}

static void *work(void *unused) {
    Workspace workspace;
    open_workspace(&workspace);
    Child child = start_child();
    uint64_t *pairs = malloc(BLOCK_SIZE * 8);
    uint32_t *got = malloc(BLOCK_SIZE * 4);
    uint64_t blocks = (runs.random_count + BLOCK_SIZE - 1) / BLOCK_SIZE;
    uint64_t number;

    while ((number = next_block++) < blocks) {
        draw_block(number, pairs);
        ask_child(&child, pairs, got);

        for (int i = 0; i < BLOCK_SIZE; i++) {
            judge_pair(&workspace, pairs[i], got[i], 0);
        }
    }

    stop_child(&child);
    mpfr_free_cache();

    return unused;
}

static void run_threads(void) {
    pthread_t threads[MOST_THREADS];

    for (int i = 0; i < runs.threads; i++) {
        start_thread(&threads[i], work, NULL);
    }

    for (int i = 0; i < runs.threads; i++) {
        pthread_join(threads[i], NULL);
    }
}

void judge_random_pairs(void) {
    if (!runs.seed && getentropy(&runs.seed, 8)) {
        abort();
    }

    uint64_t tested = tally.tested;
    uint64_t wrong = tally.wrong;
    uint64_t by_mpfr = tally.by_mpfr;

    run_threads();
    print_random_summary(tally.tested - tested, tally.wrong - wrong, tally.by_mpfr - by_mpfr);
}
