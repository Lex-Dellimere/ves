// Quick checks of the functions of one signed word of 32 bits.
#include "quick/confirm.h"
#include "quick/quick.h"

static inline int is_any(int32_t raw) {
    (void)raw;

    return 1;
}

static inline int is_not_above_zero(int32_t raw) {
    return raw <= 0;
}

static inline int is_above_zero(int32_t raw) {
    return raw > 0;
}

static inline int is_not_below_zero(int32_t raw) {
    return raw >= 0;
}

static inline int is_not_zero(int32_t raw) {
    return raw != 0;
}

static inline int has_tangent(int32_t raw) {
    return (raw & 0x7FFFFFFF) != 1 << 30;
}

static inline double value_sine_32(int32_t raw) {
    return 0x1p31 * sin((double)raw * (QUICK_PI * 0x1p-31));
}

static inline double value_cosine_32(int32_t raw) {
    return 0x1p31 * cos((double)raw * (QUICK_PI * 0x1p-31));
}

static inline double value_fixed_sine(int32_t raw) {
    return 0x1p16 * sin((double)raw * (QUICK_PI * 0x1p-31));
}

static inline double value_fixed_cosine(int32_t raw) {
    return 0x1p16 * cos((double)raw * (QUICK_PI * 0x1p-31));
}

static inline double value_power_32(int32_t raw) {
    return 0x1p31 * exp2((double)raw * 0x1p-31);
}

static inline double value_fixed_power(int32_t raw) {
    double exponent = (double)raw * 0x1p-16;
    exponent = exponent > 17 ? 17 : exponent < -40 ? -40 : exponent;

    return 0x1p16 * exp2(exponent);
}

static inline double value_fixed_exponential(int32_t raw) {
    double exponent = (double)raw * 0x1p-16;
    exponent = exponent > 12 ? 12 : exponent < -30 ? -30 : exponent;

    return 0x1p16 * exp(exponent);
}

static inline double value_logarithm_two_32(int32_t raw) {
    double part = raw > 0 ? (double)raw * 0x1p-31 : 1;

    return 0x1p16 * log2(part);
}

static inline double value_fixed_logarithm_two(int32_t raw) {
    double part = raw > 0 ? (double)raw * 0x1p-16 : 1;

    return 0x1p16 * log2(part);
}

static inline double value_fixed_logarithm(int32_t raw) {
    double part = raw > 0 ? (double)raw * 0x1p-16 : 1;

    return 0x1p16 * log(part);
}

static inline double value_root_32(int32_t raw) {
    double part = raw >= 0 ? (double)raw : 0;

    return sqrt(part * 0x1p31);
}

static inline double value_fixed_root(int32_t raw) {
    double part = raw >= 0 ? (double)raw : 0;

    return sqrt(part * 0x1p16);
}

static inline double value_fixed_inverse_root(int32_t raw) {
    double part = raw > 0 ? (double)raw : 1;

    return 0x1p24 / sqrt(part);
}

static inline double value_fixed_reciprocal(int32_t raw) {
    double part = raw ? (double)raw : 1;

    return 0x1p32 / part;
}

static inline double value_fixed_tangent(int32_t raw) {
    int32_t half = (int32_t)((uint32_t)raw << 1) / 2;
    int32_t size = half < 0 ? -half : half;
    int32_t folded = size < 1 << 29 ? size : (1 << 30) - size;
    folded = folded ? folded : 1;

    double tangent = tan(folded * (QUICK_PI * 0x1p-31));
    tangent = size < 1 << 29 ? tangent : 1 / tangent;
    tangent = size ? tangent : 0;
    tangent = half < 0 ? -tangent : tangent;

    return 0x1p16 * tangent;
}

#define DEFINE_QUICK(name, is_owed, value_of, apart)                                        \
    void quick_##name(                                                                      \
        uint64_t start,                                                                     \
        int count,                                                                          \
        const int64_t *restrict got,                                                        \
        uint8_t *restrict open                                                              \
    ) {                                                                                     \
        for (int i = 0; i < count; i++) {                                                   \
            int32_t raw = (int32_t)(uint32_t)(start + i);                                   \
            double value = value_of(raw);                                                   \
            open[i] = is_owed(raw)                                                          \
                && !is_confirmed(value, apart, QUICK_BOTTOM, QUICK_TOP, got[i]);            \
        }                                                                                   \
    }

DEFINE_QUICK(sine_32, is_any, value_sine_32, 0x1p-17)
DEFINE_QUICK(cosine_32, is_any, value_cosine_32, 0x1p-17)
DEFINE_QUICK(fixed_sine, is_any, value_fixed_sine, 0x1p-30)
DEFINE_QUICK(fixed_cosine, is_any, value_fixed_cosine, 0x1p-30)
DEFINE_QUICK(power_32, is_not_above_zero, value_power_32, 0x1p-18)
DEFINE_QUICK(fixed_power, is_any, value_fixed_power, 0x1p-30)
DEFINE_QUICK(fixed_exponential, is_any, value_fixed_exponential, 0x1p-30)
DEFINE_QUICK(logarithm_two_32, is_above_zero, value_logarithm_two_32, 0x1p-28)
DEFINE_QUICK(fixed_logarithm_two, is_above_zero, value_fixed_logarithm_two, 0x1p-28)
DEFINE_QUICK(fixed_logarithm, is_above_zero, value_fixed_logarithm, 0x1p-28)
DEFINE_QUICK(root_32, is_not_below_zero, value_root_32, 0x1p-19)
DEFINE_QUICK(fixed_root, is_not_below_zero, value_fixed_root, 0x1p-26)
DEFINE_QUICK(fixed_inverse_root, is_above_zero, value_fixed_inverse_root, 0x1p-26)
DEFINE_QUICK(fixed_reciprocal, is_not_zero, value_fixed_reciprocal, 0x1p-26)
DEFINE_QUICK(fixed_tangent, has_tangent, value_fixed_tangent, 0x1p-28)
