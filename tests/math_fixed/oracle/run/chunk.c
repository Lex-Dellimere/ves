// Asks the program for a chunk of results and judges them block by block.
#include "run/chunk.h"
#include "run/judge_result.h"
#include "shared/draw.h"
#include "shared/fail.h"
#include "shared/program.h"
#include <string.h>

Chunk make_chunk(const Source *source, uint64_t index) {
    Chunk chunk;
    chunk.begin = source->first + index * CHUNK;

    uint64_t left = source->last - chunk.begin;
    chunk.count = left < CHUNK ? left : CHUNK;
    chunk.rounded = (chunk.count + BLOCK - 1) / BLOCK * BLOCK;

    if (source->mode == MODE_EVERY) {
        chunk.from = chunk.begin;
    } else {
        chunk.from = mix_bits(source->seed + index);
    }

    return chunk;
}

// Returns how many words of the request are filled.
static size_t fill_request(const Run *run, const Chunk *chunk, uint64_t *request) {
    int input_count = run->chosen->input_count;
    size_t words = 4;

    request[0] = run->chosen->number;
    request[1] = run->source.mode;
    request[2] = chunk->from;
    request[3] = chunk->rounded;

    if (run->source.mode == MODE_LIST) {
        const uint64_t *cases = run->source.listed + chunk->begin * input_count;
        memset(request + 4, 0, chunk->rounded * input_count * 8);
        memcpy(request + 4, cases, chunk->count * input_count * 8);
        words += chunk->rounded * input_count;
    }

    return words;
}

static void fill_inputs(
    const Run *run,
    const Chunk *chunk,
    const uint64_t *request,
    uint64_t index,
    uint64_t *inputs
) {
    int mode = run->source.mode;
    int input_count = run->chosen->input_count;

    for (int k = 0; k < input_count; k++) {
        uint64_t word = index * input_count + k;

        if (mode == MODE_EVERY) {
            inputs[k] = chunk->begin + index;
        } else if (mode == MODE_LIST) {
            inputs[k] = request[4 + word];
        } else {
            inputs[k] = draw_word(chunk->from, word, mode);
        }
    }
}

static void judge_block(const Job *job, Bench *bench, const Chunk *chunk, uint64_t block) {
    uint64_t end = chunk->count < block + BLOCK ? chunk->count : block + BLOCK;
    const uint8_t *open = NULL;

    if (bench->quick) {
        bench->quick(chunk->begin + block, BLOCK, (const int64_t *)bench->got, bench->open);
        open = bench->open;
    }

    for (uint64_t i = block; i < end; i++) {
        if (open && !open[i - block]) {
            continue;
        }

        uint64_t inputs[3] = { 0, 0, 0 };
        fill_inputs(job->run, chunk, bench->request, i, inputs);
        judge_result(job, &bench->worker, inputs, bench->got[i - block]);
    }
}

// The lock keeps the pipes of one thread's program out of another thread's program.
static FILE *start_chunk(const Job *job, const uint64_t *request, size_t words, pid_t *child) {
    pthread_mutex_lock(&job->shared->lock);
    FILE *results = start_program(job->run->program, request, words, child);
    pthread_mutex_unlock(&job->shared->lock);

    return results;
}

void run_chunk(const Job *job, Bench *bench, const Chunk *chunk) {
    size_t words = fill_request(job->run, chunk, bench->request);
    pid_t child;
    FILE *results = start_chunk(job, bench->request, words, &child);

    for (uint64_t block = 0; block < chunk->rounded; block += BLOCK) {
        if (fread(bench->got, 8, BLOCK, results) != BLOCK) {
            // An exit code other than 0 is the better name for what went wrong.
            finish_program(results, child);
            fail("the program stopped early at %llx", (unsigned long long)(chunk->begin + block));
        }

        judge_block(job, bench, chunk, block);
    }

    job->shared->tally.tested += chunk->count;
    finish_program(results, child);
}
