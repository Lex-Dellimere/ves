// Judges of the length of a pair and the sum with a product, in 16 bits.
#include "real/judges.h"
#include "real/nearest.h"

static void exact_length_16(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0] * values[0] + values[1] * values[1], MPFR_RNDN);
    mpfr_sqrt(*out, *out, MPFR_RNDN);
}

static void exact_sum_16(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0] * 32768 + values[1] * values[2], MPFR_RNDN);
    mpfr_div_2ui(*out, *out, 15, MPFR_RNDN);
}

Verdict judge_length_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[2] = { (int16_t)inputs[0], (int16_t)(inputs[0] >> 16) };
    double fast = sqrt((double)(values[0] * values[0] + values[1] * values[1]));

    return give_nearest(worker, fast, exact_length_16, values, -32768, 32767, right);
}

Verdict judge_sum_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[3] = { (int16_t)inputs[0], (int16_t)inputs[1], (int16_t)inputs[2] };
    double fast = values[0] + values[1] * values[2] / 32768.0;

    return give_nearest(worker, fast, exact_sum_16, values, -32768, 32767, right);
}
