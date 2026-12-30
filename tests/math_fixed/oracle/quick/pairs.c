// Quick checks of pairs: two halves of one input word, or a sine and cosine in one result.
#include "quick/confirm.h"
#include "quick/quick.h"

void quick_length_16(
    uint64_t start,
    int count,
    const int64_t *restrict got,
    uint8_t *restrict open
) {
    for (int i = 0; i < count; i++) {
        int32_t raw = (int32_t)(uint32_t)(start + i);
        double first = (double)(int16_t)raw;
        double second = (double)(int16_t)(raw >> 16);
        double value = sqrt(first * first + second * second);
        open[i] = !is_confirmed(value, 0x1p-34, -32768.0, 32767.0, got[i]);
    }
}

void quick_angle_16(
    uint64_t start,
    int count,
    const int64_t *restrict got,
    uint8_t *restrict open
) {
    for (int i = 0; i < count; i++) {
        uint32_t raw = (uint32_t)(start + i);
        double first = (double)(int16_t)raw;
        double second = (double)(int16_t)(raw >> 16);
        double value = raw ? atan2(first, raw ? second : 1) * (32768 / QUICK_PI) : 0;
        double far = 0x1p-32;
        double under = rint(value - far);
        double over = rint(value + far);
        open[i] = !(under == over
            && ((int32_t)under & 0xFFFF) == (int32_t)got[i]
            && got[i] >> 16 == 0);
    }
}

static void check_halves(
    QuickFunction check_low,
    QuickFunction check_high,
    uint64_t start,
    int count,
    const int64_t *restrict got,
    uint8_t *restrict open
) {
    int64_t low[4096] = { 0 };
    int64_t high[4096] = { 0 };
    uint8_t high_open[4096] = { 0 };

    for (int i = 0; i < count; i++) {
        low[i] = (int32_t)got[i];
        high[i] = got[i] >> 32;
    }

    check_low(start, count, low, open);
    check_high(start, count, high, high_open);

    for (int i = 0; i < count; i++) {
        open[i] |= high_open[i];
    }
}

void quick_both_32(
    uint64_t start,
    int count,
    const int64_t *restrict got,
    uint8_t *restrict open
) {
    check_halves(quick_sine_32, quick_cosine_32, start, count, got, open);
}

void quick_fixed_both(
    uint64_t start,
    int count,
    const int64_t *restrict got,
    uint8_t *restrict open
) {
    check_halves(quick_fixed_sine, quick_fixed_cosine, start, count, got, open);
}
