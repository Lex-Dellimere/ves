// Judges of the square and cube roots, by GMP.
#include "whole/judges.h"
#include "whole/width.h"
#include <math.h>

// A guess for the cube root is taken only when whole numbers of 128 bits prove it.
static int is_cube_root(uint64_t guess, uint64_t value) {
    unsigned __int128 low = (unsigned __int128)guess * guess * guess;
    unsigned __int128 next = guess + 1;

    return low <= value && value < next * next * next;
}

static inline Verdict judge_root(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    mpz_set_ui(worker->wholes.first, low_bits(inputs[0], width));
    mpz_sqrt(worker->wholes.second, worker->wholes.first);
    *right = mpz_get_ui(worker->wholes.second);

    return INSIDE;
}

static inline Verdict judge_nearest_root(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    WholeScratch *wholes = &worker->wholes;

    mpz_set_ui(wholes->first, low_bits(inputs[0], width));
    mpz_mul_2exp(wholes->first, wholes->first, 2);
    mpz_sqrt(wholes->second, wholes->first);
    mpz_add_ui(wholes->second, wholes->second, 1);
    mpz_fdiv_q_2exp(wholes->second, wholes->second, 1);
    *right = mpz_get_ui(wholes->second);

    return INSIDE;
}

static inline Verdict judge_cube_root(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    uint64_t value = low_bits(inputs[0], width);
    uint64_t guess = (uint64_t)cbrt((double)value);

    if (!pure && is_cube_root(guess, value)) {
        *right = guess;

        return INSIDE;
    }

    mpz_set_ui(worker->wholes.first, value);
    mpz_root(worker->wholes.second, worker->wholes.first, 3);
    *right = mpz_get_ui(worker->wholes.second);

    return INSIDE;
}

DEFINE_EVERY_WIDTH(root)
DEFINE_EVERY_WIDTH(nearest_root)
DEFINE_EVERY_WIDTH(cube_root)
