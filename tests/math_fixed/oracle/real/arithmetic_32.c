// Judges of the length, the sum with a product and the quotients of 32 bits.
#include "real/judges.h"
#include "real/nearest.h"
#include "real/ranges.h"

static void exact_length(Worker *worker, const int64_t *values) {
    WholeScratch *wholes = &worker->wholes;
    mpfr_t *out = &worker->reals.out;

    mpz_set_si(wholes->first, values[0]);
    mpz_mul(wholes->first, wholes->first, wholes->first);
    mpz_set_si(wholes->second, values[1]);
    mpz_addmul(wholes->first, wholes->second, wholes->second);
    mpfr_set_z(*out, wholes->first, MPFR_RNDN);
    mpfr_sqrt(*out, *out, MPFR_RNDN);
}

static void exact_sum(Worker *worker, const int64_t *values) {
    WholeScratch *wholes = &worker->wholes;
    mpfr_t *out = &worker->reals.out;

    mpz_set_si(wholes->first, values[0]);
    mpz_mul_2exp(wholes->first, wholes->first, values[3]);
    mpz_set_si(wholes->second, values[1]);
    mpz_set_si(wholes->spare, values[2]);
    mpz_addmul(wholes->first, wholes->second, wholes->spare);
    mpfr_set_z(*out, wholes->first, MPFR_RNDN);
    mpfr_div_2ui(*out, *out, values[3], MPFR_RNDN);
}

static void exact_quotient(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_mul_2ui(*out, *out, 16, MPFR_RNDN);
    mpfr_div_si(*out, *out, values[1], MPFR_RNDN);
}

Verdict judge_length_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t values[2] = { (int32_t)inputs[0], (int32_t)inputs[1] };
    double fast = hypot((double)values[0], (double)values[1]);

    return give_nearest(worker, fast, exact_length, values, BOTTOM, TOP, right);
}

static Verdict judge_sum_of(
    Worker *worker,
    const uint64_t *inputs,
    int bits,
    uint64_t *right
) {
    int64_t values[4] = { (int32_t)inputs[0], (int32_t)inputs[1], (int32_t)inputs[2], bits };
    long double fast = (long double)values[0] + ldexpl((long double)values[1] * values[2], -bits);
    long double margin = fabsl(fast) * 0x1p-60L + 0x1p-20L;
    *right = find_nearest(worker, fast, margin, exact_sum, values, BOTTOM, TOP);

    return INSIDE;
}

Verdict judge_sum_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    return judge_sum_of(worker, inputs, 31, right);
}

Verdict judge_fixed_sum(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    return judge_sum_of(worker, inputs, 16, right);
}

static Verdict judge_fraction(
    Worker *worker,
    int64_t top,
    int64_t bottom,
    uint64_t *right
) {
    int64_t values[2] = { top, bottom };

    if (!bottom) {
        return OUTSIDE;
    }

    double fast = top * 65536.0 / bottom;

    return give_nearest(worker, fast, exact_quotient, values, BOTTOM, TOP, right);
}

Verdict judge_fixed_reciprocal(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    return judge_fraction(worker, 65536, (int32_t)inputs[0], right);
}

Verdict judge_fixed_quotient(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    return judge_fraction(worker, (int32_t)inputs[0], (int32_t)inputs[1], right);
}
