// What one run of the oracle was asked to do, and what its threads share.
#ifndef RUN_RUN_H
#define RUN_RUN_H

#include "shared/judge.h"
#include <pthread.h>
#include <stdatomic.h>
#include <stdio.h>

// Every input in turn, random words, words of every length, or the cases of a file.
enum { MODE_UNSET = -1, MODE_EVERY = 0, MODE_RANDOM = 1, MODE_SIZES = 2, MODE_LIST = 3 };

enum { MOST_THREADS = 64 };

typedef struct {
    int mode;
    uint64_t first;
    uint64_t last;
    int has_last;
    uint64_t seed;
    uint64_t *listed;
    uint64_t listed_count;
} Source;

typedef struct {
    int shown;
    // Takes the cases that MPFR had to decide, or is NULL.
    FILE *hard;
} Output;

typedef struct {
    const Entry *chosen;
    const char *program;
    int threads;
    Source source;
    Output output;
} Run;

typedef struct {
    _Atomic uint64_t tested;
    _Atomic uint64_t wrong;
    _Atomic uint64_t by_mpfr;
    _Atomic uint64_t farthest;
} Tally;

typedef struct {
    pthread_mutex_t lock;
    _Atomic uint64_t next_chunk;
    Tally tally;
} Shared;

typedef struct {
    const Run *run;
    Shared *shared;
} Job;

#endif
