// One run of the program over a stretch of cases.
#ifndef RUN_CHUNK_H
#define RUN_CHUNK_H

#include "quick/quick.h"
#include "run/run.h"

enum { BLOCK = 4096, CHUNK = 1 << 22 };

typedef struct {
    uint64_t begin;
    uint64_t count;
    // The count rounded up to whole blocks, which the program is asked for.
    uint64_t rounded;
    // The first input, or the seed of the random words.
    uint64_t from;
} Chunk;

typedef struct {
    Worker worker;
    QuickFunction quick;
    uint64_t *got;
    uint64_t *request;
    uint8_t open[BLOCK];
} Bench;

Chunk make_chunk(const Source *source, uint64_t index);

void run_chunk(const Job *job, Bench *bench, const Chunk *chunk);

#endif
