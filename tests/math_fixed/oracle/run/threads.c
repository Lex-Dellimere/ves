// Gives each thread its scratch and lets it take chunks until none is left.
#include "run/threads.h"
#include "run/chunk.h"
#include "shared/fail.h"
#include <stdlib.h>
#include <string.h>

static void prepare_scratch(Worker *worker) {
    mpfr_inits2(160, worker->reals.out, worker->reals.first, worker->reals.second, NULL);
    mpz_inits(
        worker->wholes.first,
        worker->wholes.second,
        worker->wholes.spare,
        worker->wholes.result,
        NULL
    );
}

static void prepare_bench(Bench *bench, const Run *run) {
    bench->worker.by_mpfr = 0;
    prepare_scratch(&bench->worker);

    if (run->source.mode == MODE_EVERY && !pure) {
        bench->quick = find_quick(run->chosen->name);
    } else {
        bench->quick = NULL;
    }

    bench->got = malloc(BLOCK * 8);
    bench->request = malloc((4 + (size_t)CHUNK * 3) * 8);
}

static void *take_chunks(void *argument) {
    const Job *job = argument;
    const Source *source = &job->run->source;
    Bench bench;
    prepare_bench(&bench, job->run);

    for (;;) {
        uint64_t index = job->shared->next_chunk++;

        if (source->first + index * CHUNK >= source->last) {
            break;
        }

        Chunk chunk = make_chunk(source, index);
        run_chunk(job, &bench, &chunk);
    }

    job->shared->tally.by_mpfr += bench.worker.by_mpfr;

    return NULL;
}

void run_threads(const Run *run, Shared *shared) {
    Job job = { run, shared };
    pthread_t threads[MOST_THREADS];

    for (int i = 0; i < run->threads; i++) {
        int error = pthread_create(&threads[i], NULL, take_chunks, &job);

        if (error) {
            fail("pthread_create failed: %s", strerror(error));
        }
    }

    for (int i = 0; i < run->threads; i++) {
        pthread_join(threads[i], NULL);
    }
}
