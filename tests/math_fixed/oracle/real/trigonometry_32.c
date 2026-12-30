// Judges of the sines, tangent and angle of 32 bits, in units of 2^-31 and 2^-16.
#include "real/judges.h"
#include "real/nearest.h"
#include "real/ranges.h"
#include <stdlib.h>

static void exact_sine(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_sinu(*out, *out, 1ul << 32, MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, values[1], MPFR_RNDN);
}

static void exact_angle(Worker *worker, const int64_t *values) {
    RealScratch *reals = &worker->reals;

    mpfr_set_si(reals->first, values[0], MPFR_RNDN);
    mpfr_set_si(reals->second, values[1], MPFR_RNDN);
    mpfr_atan2u(reals->out, reals->first, reals->second, 1ul << 32, MPFR_RNDN);
}

static void exact_tangent(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_tanu(*out, *out, 1ul << 32, MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 16, MPFR_RNDN);
}

static int64_t find_sine(Worker *worker, uint64_t angle, int bits) {
    int64_t values[2] = { (int32_t)angle, bits };
    double fast = ldexp(sin((double)values[0] * 0x1p-31 * M_PI), bits);

    // The angle itself is off by up to 2^-50, which counts in full where the sine is small.
    return find_nearest(worker, fast, ldexp(1, bits - 47), exact_sine, values, BOTTOM, TOP);
}

// The sine stands in the low half and the cosine in the high half.
static uint64_t find_both(Worker *worker, uint64_t angle, int bits) {
    uint32_t sine = (uint32_t)find_sine(worker, angle, bits);
    uint32_t cosine = (uint32_t)find_sine(worker, angle + (1u << 30), bits);

    return sine | (uint64_t)cosine << 32;
}

Verdict judge_sine_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    *right = find_sine(worker, inputs[0], 31);

    return INSIDE;
}

Verdict judge_cosine_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    *right = find_sine(worker, inputs[0] + (1u << 30), 31);

    return INSIDE;
}

Verdict judge_both_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    *right = find_both(worker, inputs[0], 31);

    return INSIDE;
}

Verdict judge_fixed_sine(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    *right = find_sine(worker, inputs[0], 16);

    return INSIDE;
}

Verdict judge_fixed_cosine(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    *right = find_sine(worker, inputs[0] + (1u << 30), 16);

    return INSIDE;
}

Verdict judge_fixed_both(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    *right = find_both(worker, inputs[0], 16);

    return INSIDE;
}

Verdict judge_angle_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[2] = { (int32_t)inputs[0], (int32_t)inputs[1] };

    if (!values[0] && !values[1]) {
        *right = 0;

        return INSIDE;
    }

    long double fast = atan2l(values[0], values[1]) * (0x1p31L / PI);
    int64_t angle = find_nearest(worker, fast, 0x1p-28L, exact_angle, values, -FAR, FAR);
    *right = angle & 0xFFFFFFFF;

    return INSIDE;
}

static double guess_tangent(int64_t angle) {
    // The half angle lies within a quarter of 0 or of the half turn.
    int64_t half = (int32_t)((uint32_t)angle << 1) / 2;
    int64_t rest = half > 0 ? (1 << 30) - half : (1 << 30) + half;
    double size;

    if (llabs(half) < 1 << 29) {
        size = tan(half * 0x1p-31 * M_PI);
    } else {
        size = 1 / tan(rest * 0x1p-31 * M_PI);
    }

    return ldexp(half < 0 ? -fabs(size) : fabs(size), 16);
}

Verdict judge_fixed_tangent(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];

    if (value == 1 << 30 || value == -(1 << 30)) {
        return OUTSIDE;
    }

    double fast = guess_tangent(value);

    return give_nearest(worker, fast, exact_tangent, &value, BOTTOM, TOP, right);
}
