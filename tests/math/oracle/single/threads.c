// The threads of oracle32, which take chunks of the range in turn.
#include <mpfr.h>
#include <pthread.h>
#include <stdatomic.h>

#include "blocks.h"
#include "failure.h"
#include "options.h"
#include "judge.h"
#include "settings.h"
#include "threads.h"

enum { BLOCKS_PER_CHUNK = 256 };

static _Atomic uint64_t next_chunk;

static uint64_t count_blocks(uint64_t start) {
    uint64_t blocks = (running.last - start + BLOCK_SIZE - 1) / BLOCK_SIZE;

    return blocks > BLOCKS_PER_CHUNK ? BLOCKS_PER_CHUNK : blocks;
}

static void judge_chunks(mpfr_t input, mpfr_t exact) {
    for (;;) {
        uint64_t start = running.first + next_chunk++ * BLOCK_SIZE * BLOCKS_PER_CHUNK;

        if (start >= running.last || (running.odd && start >= 1ull << 31)) {
            break;
        }

        uint64_t blocks = count_blocks(start);

        if (judging.search) {
            judge_search_blocks(start, blocks, input, exact);
        } else if (running.odd) {
            judge_odd_blocks(start, blocks, input, exact);
        } else {
            judge_program_blocks(start, blocks, input, exact);
        }
    }
}

static void *work(void *unused) {
    mpfr_set_emin(-148);
    mpfr_set_emax(128);

    mpfr_t input;
    mpfr_t exact;
    mpfr_inits2(24, input, exact, NULL);

    judge_chunks(input, exact);

    mpfr_clears(input, exact, NULL);
    mpfr_free_cache();

    return NULL;
}

void run_threads32(void) {
    pthread_t threads[MOST_THREADS];

    for (int i = 0; i < running.threads; i++) {
        start_thread(&threads[i], work, NULL);
    }

    for (int i = 0; i < running.threads; i++) {
        pthread_join(threads[i], NULL);
    }
}
