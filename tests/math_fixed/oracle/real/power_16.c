// Judges of the powers, logarithms and roots of 16 bits.
#include "real/judges.h"
#include "real/nearest.h"
#include "real/ranges.h"

static void exact_power_16(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_div_2ui(*out, *out, 15, MPFR_RNDN);
    mpfr_exp2(*out, *out, MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 15, MPFR_RNDN);
}

static void exact_logarithm_16(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_div_2ui(*out, *out, 15, MPFR_RNDN);
    mpfr_log2(*out, *out, MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 16, MPFR_RNDN);
}

static void exact_root_16(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 15, MPFR_RNDN);
    mpfr_sqrt(*out, *out, MPFR_RNDN);
}

// values[1] is a power of two and values[2] says whether to take another root of 2.
static void exact_inverse_root_16(Worker *worker, const int64_t *values) {
    RealScratch *reals = &worker->reals;

    mpfr_set_si(reals->out, values[0], MPFR_RNDN);
    mpfr_rec_sqrt(reals->out, reals->out, MPFR_RNDN);
    mpfr_mul_2si(reals->out, reals->out, values[1], MPFR_RNDN);

    if (values[2]) {
        mpfr_sqrt_ui(reals->first, 2, MPFR_RNDN);
        mpfr_mul(reals->out, reals->out, reals->first, MPFR_RNDN);
    }
}

Verdict judge_power_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int16_t)inputs[0];

    if (value > 0) {
        return OUTSIDE;
    }

    double fast = 32768 * exp2(value / 32768.0);

    return give_nearest(worker, fast, exact_power_16, &value, -32768, 32767, right);
}

Verdict judge_logarithm_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int16_t)inputs[0];

    if (value <= 0) {
        return OUTSIDE;
    }

    double fast = 65536 * log2(value / 32768.0);

    return give_nearest(worker, fast, exact_logarithm_16, &value, -FAR, FAR, right);
}

Verdict judge_fraction_root_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int16_t)inputs[0];

    if (value < 0) {
        return OUTSIDE;
    }

    double fast = sqrt(value * 32768.0);

    return give_nearest(worker, fast, exact_root_16, &value, -32768, 32767, right);
}

// The part from 1/2 up to 1 stands in the low half and the power in the high half.
Verdict judge_inverse_root_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[3] = { (int16_t)inputs[0], 0, 0 };

    if (values[0] <= 0) {
        return OUTSIDE;
    }

    for (int power = 0; power < 20; power++) {
        // 2^15 * 2^-power / root (value / 2^15) is 2^(22 - power) * root 2 / root value.
        double fast = 32768 / sqrt(values[0] / 32768.0) * exp2(-power);
        values[1] = 22 - power;
        values[2] = 1;
        int64_t part = find_nearest(
            worker,
            fast,
            margin_of(fast),
            exact_inverse_root_16,
            values,
            -FAR,
            FAR
        );

        if (part < 32768) {
            *right = (uint64_t)part | (uint64_t)power << 16;

            return INSIDE;
        }
    }

    return OUTSIDE;
}
