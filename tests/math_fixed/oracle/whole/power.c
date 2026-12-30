// Judges of the power and of whether it fits.
#include "whole/judges.h"
#include "whole/width.h"

static Verdict raise_power(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    uint64_t base = low_bits(inputs[0], width);
    uint32_t power = (uint32_t)inputs[1];

    if (base > 1 && power > 64) {
        return OUTSIDE;
    }

    mpz_set_ui(worker->wholes.first, base);

    if (base > 1) {
        mpz_pow_ui(worker->wholes.result, worker->wholes.first, power);
    } else {
        mpz_set_ui(worker->wholes.result, base || !power);
    }

    return take_within(worker, width, right);
}

// A power that does not fit is 0.
static inline Verdict judge_power(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    *right = 0;
    raise_power(worker, inputs, width, right);

    return INSIDE;
}

static inline Verdict judge_fits(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    uint64_t unused;
    *right = raise_power(worker, inputs, width, &unused) == INSIDE;

    return INSIDE;
}

DEFINE_WIDTH_JUDGE(power, 32)
DEFINE_WIDTH_JUDGE(power, 64)
DEFINE_WIDTH_JUDGE(fits, 32)
DEFINE_WIDTH_JUDGE(fits, 64)
