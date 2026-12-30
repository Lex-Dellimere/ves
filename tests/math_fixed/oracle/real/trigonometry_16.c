// Judges of the sines and angles of 16 bits. A pair comes as two halves of one word.
#include "real/judges.h"
#include "real/nearest.h"
#include "real/ranges.h"

static void exact_sine_16(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_sinu(*out, *out, 65536, MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 15, MPFR_RNDN);
}

static void exact_angle_16(Worker *worker, const int64_t *values) {
    RealScratch *reals = &worker->reals;

    mpfr_set_si(reals->first, values[0], MPFR_RNDN);
    mpfr_set_si(reals->second, values[1], MPFR_RNDN);
    mpfr_atan2u(reals->out, reals->first, reals->second, 65536, MPFR_RNDN);
}

static int64_t find_sine_16(Worker *worker, uint64_t angle) {
    int64_t value = (int16_t)angle;
    double fast = 32768 * sin((double)value * (M_PI / 32768));

    return find_nearest(worker, fast, 0x1p-32, exact_sine_16, &value, -32768, 32767);
}

Verdict judge_sine_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    *right = find_sine_16(worker, inputs[0]);

    return INSIDE;
}

Verdict judge_cosine_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    *right = find_sine_16(worker, inputs[0] + 16384);

    return INSIDE;
}

Verdict judge_both_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t sine = find_sine_16(worker, inputs[0]);
    int64_t cosine = find_sine_16(worker, inputs[0] + 16384);
    *right = (sine & 0xFFFF) | (cosine & 0xFFFF) << 16;

    return INSIDE;
}

Verdict judge_angle_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[2] = { (int16_t)inputs[0], (int16_t)(inputs[0] >> 16) };

    if (!values[0] && !values[1]) {
        *right = 0;

        return INSIDE;
    }

    double fast = atan2(values[0], values[1]) * (32768 / M_PI);
    long double margin = margin_of(fast);
    *right = find_nearest(worker, fast, margin, exact_angle_16, values, -FAR, FAR) & 0xFFFF;

    return INSIDE;
}
