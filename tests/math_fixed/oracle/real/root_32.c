// Judges of the roots and inverse roots of 32 bits.
#include "real/judges.h"
#include "real/nearest.h"
#include "real/ranges.h"

static void exact_root(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, values[1], MPFR_RNDN);
    mpfr_sqrt(*out, *out, MPFR_RNDN);
}

static void exact_inverse_root(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 1, MPFR_RNDN);
    mpfr_rec_sqrt(*out, *out, MPFR_RNDN);
    mpfr_mul_2si(*out, *out, values[1], MPFR_RNDN);
}

static Verdict judge_root_of(
    Worker *worker,
    const uint64_t *inputs,
    int bits,
    uint64_t *right
) {
    int64_t values[2] = { (int32_t)inputs[0], bits };

    if (values[0] < 0) {
        return OUTSIDE;
    }

    double fast = sqrt(ldexp((double)values[0], bits));

    return give_nearest(worker, fast, exact_root, values, BOTTOM, TOP, right);
}

Verdict judge_fraction_root_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    return judge_root_of(worker, inputs, 31, right);
}

Verdict judge_fixed_root(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    return judge_root_of(worker, inputs, 16, right);
}

// 2^16 / root (value / 2^16) is 2^24 / root value. MPFR takes a whole power of two.
Verdict judge_fixed_inverse_root(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];

    if (value <= 0) {
        return OUTSIDE;
    }

    double fast = 0x1p24 / sqrt((double)value);

    if (!pure && rint(fast - 0x1p-20) == rint(fast + 0x1p-20)) {
        *right = (int64_t)rint(fast);

        return INSIDE;
    }

    // 2^24 / root value is 2^25 / root 4 value, and the exact function takes root 2 * (2 value).
    int64_t twice[2] = { 2 * value, 25 };
    *right = find_nearest(worker, NAN, 0, exact_inverse_root, twice, BOTTOM, TOP);

    return INSIDE;
}

// The part from 1/2 up to 1 stands in the low half and the power in the high half.
Verdict judge_inverse_root_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];

    if (value <= 0) {
        return OUTSIDE;
    }

    for (int power = 0; power < 20; power++) {
        // 2^31 * 2^-power / root (value / 2^31) is 2^(47 - power) / root 2 value.
        int64_t twice[2] = { value, 47 - power };
        double fast = ldexp(1, 47 - power) / sqrt(2.0 * value);
        int64_t part = find_nearest(
            worker,
            fast,
            margin_of(fast),
            exact_inverse_root,
            twice,
            -FAR,
            FAR
        );

        if (part < 1ll << 31) {
            *right = (uint64_t)part | (uint64_t)power << 32;

            return INSIDE;
        }
    }

    return OUTSIDE;
}
