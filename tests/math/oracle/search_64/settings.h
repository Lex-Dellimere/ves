// What the files of hard64 share.
#pragma once

#include <mpfr.h>
#include <stdint.h>
#include <time.h>

typedef unsigned __int128 wide;

// Which number of a power the search moves. The other one stays the same for a block of inputs.
typedef enum { NO_POWER, BASE_MOVES, BASE_MOVES_WHOLE, EXPONENT_MOVES } PowerKind;

typedef struct {
    const char *name;
    int (*exact)(mpfr_t, const mpfr_t, mpfr_rnd_t);
    double low;
    double high;
    PowerKind kind;
} HardFunction;

typedef struct {
    const HardFunction *chosen;
    // The least count of equal bits that an input needs to be written.
    int least;
    int threads;
    double seconds;
    double small;
} HardSettings;

enum { STEP = 1 << 13, STRETCHES = 1 << 10 };

extern HardSettings settings;

