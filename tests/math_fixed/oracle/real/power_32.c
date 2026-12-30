// Judges of the powers and logarithms of 32 bits.
#include "real/judges.h"
#include "real/nearest.h"
#include "real/ranges.h"

static void exact_power_two(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_div_2ui(*out, *out, values[1], MPFR_RNDN);
    mpfr_exp2(*out, *out, MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, values[1], MPFR_RNDN);
}

static void exact_exponential(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_div_2ui(*out, *out, 16, MPFR_RNDN);
    mpfr_exp(*out, *out, MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 16, MPFR_RNDN);
}

static void exact_logarithm_two(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_div_2ui(*out, *out, values[1], MPFR_RNDN);
    mpfr_log2(*out, *out, MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 16, MPFR_RNDN);
}

static void exact_logarithm(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_div_2ui(*out, *out, 16, MPFR_RNDN);
    mpfr_log(*out, *out, MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 16, MPFR_RNDN);
}

static void exact_power(Worker *worker, const int64_t *values) {
    RealScratch *reals = &worker->reals;

    mpfr_set_si(reals->first, values[0], MPFR_RNDN);
    mpfr_div_2ui(reals->first, reals->first, 16, MPFR_RNDN);
    mpfr_set_si(reals->second, values[1], MPFR_RNDN);
    mpfr_div_2ui(reals->second, reals->second, 16, MPFR_RNDN);
    mpfr_pow(reals->out, reals->first, reals->second, MPFR_RNDN);
    mpfr_mul_2ui(reals->out, reals->out, 16, MPFR_RNDN);
}

Verdict judge_power_two_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[2] = { (int32_t)inputs[0], 31 };

    if (values[0] > 0) {
        return OUTSIDE;
    }

    double fast = ldexp(exp2(values[0] * 0x1p-31), 31);

    return give_nearest(worker, fast, exact_power_two, values, BOTTOM, TOP, right);
}

Verdict judge_fixed_power_two(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[2] = { (int32_t)inputs[0], 16 };
    double fast = ldexp(exp2(fmin(values[0] * 0x1p-16, 20)), 16);

    if (fast > 0x1p32) {
        *right = TOP;

        return INSIDE;
    }

    return give_nearest(worker, fast, exact_power_two, values, BOTTOM, TOP, right);
}

Verdict judge_fixed_exponential(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];
    double fast = ldexp(exp(fmin(value * 0x1p-16, 20)), 16);

    if (fast > 0x1p32) {
        *right = TOP;

        return INSIDE;
    }

    return give_nearest(worker, fast, exact_exponential, &value, BOTTOM, TOP, right);
}

Verdict judge_logarithm_two_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[2] = { (int32_t)inputs[0], 31 };

    if (values[0] <= 0) {
        return OUTSIDE;
    }

    double fast = 65536 * log2(values[0] * 0x1p-31);

    return give_nearest(worker, fast, exact_logarithm_two, values, BOTTOM, TOP, right);
}

Verdict judge_fixed_logarithm_two(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[2] = { (int32_t)inputs[0], 16 };

    if (values[0] <= 0) {
        return OUTSIDE;
    }

    double fast = 65536 * log2(values[0] * 0x1p-16);

    return give_nearest(worker, fast, exact_logarithm_two, values, BOTTOM, TOP, right);
}

Verdict judge_fixed_logarithm(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];

    if (value <= 0) {
        return OUTSIDE;
    }

    double fast = 65536 * log(value * 0x1p-16);

    return give_nearest(worker, fast, exact_logarithm, &value, BOTTOM, TOP, right);
}

Verdict judge_fixed_power(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[2] = { (int32_t)inputs[0], (int32_t)inputs[1] };

    if (values[0] <= 0) {
        return OUTSIDE;
    }

    double fast = ldexp(pow(values[0] * 0x1p-16, values[1] * 0x1p-16), 16);

    if (fast > 0x1p32) {
        *right = TOP;

        return INSIDE;
    }

    if (fast < 0x1p-3) {
        *right = 0;

        return INSIDE;
    }

    return give_nearest(worker, fast, exact_power, values, BOTTOM, TOP, right);
}
