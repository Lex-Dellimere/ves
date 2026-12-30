// Judges of the changes between degrees, radians, turns and shorter numbers.
#include "real/judges.h"
#include "real/nearest.h"
#include "real/ranges.h"

static void exact_from_degrees(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_mul_ui(*out, *out, 8192, MPFR_RNDN);
    mpfr_div_ui(*out, *out, 45, MPFR_RNDN);
}

static void exact_from_degrees_16(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_div_ui(*out, *out, 360, MPFR_RNDN);
}

static void exact_to_degrees(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_mul_ui(*out, *out, 45, MPFR_RNDN);
    mpfr_div_ui(*out, *out, 8192, MPFR_RNDN);
}

static void exact_from_radians(Worker *worker, const int64_t *values) {
    RealScratch *reals = &worker->reals;

    mpfr_const_pi(reals->first, MPFR_RNDN);
    mpfr_set_si(reals->out, values[0], MPFR_RNDN);
    mpfr_mul_2si(reals->out, reals->out, 15, MPFR_RNDN);
    mpfr_div(reals->out, reals->out, reals->first, MPFR_RNDN);
}

static void exact_from_radians_16(Worker *worker, const int64_t *values) {
    exact_from_radians(worker, values);
    mpfr_div_2ui(worker->reals.out, worker->reals.out, 16, MPFR_RNDN);
}

static void exact_to_radians(Worker *worker, const int64_t *values) {
    RealScratch *reals = &worker->reals;

    mpfr_const_pi(reals->first, MPFR_RNDN);
    mpfr_mul_si(reals->out, reals->first, values[0], MPFR_RNDN);
    mpfr_div_2ui(reals->out, reals->out, 15, MPFR_RNDN);
}

static void exact_shorter(Worker *worker, const int64_t *values) {
    mpfr_t *out = &worker->reals.out;

    mpfr_set_si(*out, values[0], MPFR_RNDN);
    mpfr_div_2ui(*out, *out, 16, MPFR_RNDN);
}

static Verdict judge_scaled(
    Worker *worker,
    int64_t value,
    long double scale,
    RealFunction exact,
    uint64_t mask,
    uint64_t *right
) {
    long double fast = (long double)value * scale;
    long double margin = fabsl(fast) * 0x1p-60L;
    *right = find_nearest(worker, fast, margin, exact, &value, -FAR, FAR) & mask;

    return INSIDE;
}

Verdict judge_from_degrees_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];
    long double scale = 8192 / 45.0L;

    return judge_scaled(worker, value, scale, exact_from_degrees, 0xFFFFFFFF, right);
}

Verdict judge_from_degrees_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];
    long double scale = 1 / 360.0L;

    return judge_scaled(worker, value, scale, exact_from_degrees_16, 0xFFFF, right);
}

Verdict judge_to_degrees_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];
    long double scale = 45 / 8192.0L;

    return judge_scaled(worker, value, scale, exact_to_degrees, ~0ull, right);
}

Verdict judge_from_radians_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];
    long double scale = 32768 / PI;

    return judge_scaled(worker, value, scale, exact_from_radians, 0xFFFFFFFF, right);
}

Verdict judge_from_radians_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];
    long double scale = 0.5L / PI;

    return judge_scaled(worker, value, scale, exact_from_radians_16, 0xFFFF, right);
}

Verdict judge_to_radians_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (int32_t)inputs[0];
    long double scale = PI / 32768;

    return judge_scaled(worker, value, scale, exact_to_radians, ~0ull, right);
}

Verdict judge_shorter_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int64_t value = (uint32_t)inputs[0];
    long double scale = 0x1p-16L;

    return judge_scaled(worker, value, scale, exact_shorter, 0xFFFF, right);
}

Verdict judge_to_degrees_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    (void)worker;
    *right = (int64_t)(int16_t)inputs[0] * 360;

    return INSIDE;
}

Verdict judge_to_radians_16(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    int32_t shifted = (int32_t)((uint32_t)(uint16_t)inputs[0] << 16);
    uint64_t widened = (uint64_t)(int64_t)shifted;

    return judge_to_radians_32(worker, &widened, right);
}
