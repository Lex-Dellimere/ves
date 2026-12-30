// Quick check of the inverse square root of 32 bits, with its power in the high half.
#include "quick/confirm.h"
#include "quick/quick.h"

void quick_inverse_root_32(
    uint64_t start,
    int count,
    const int64_t *restrict got,
    uint8_t *restrict open
) {
    for (int i = 0; i < count; i++) {
        int32_t raw = (int32_t)(uint32_t)(start + i);
        int power = (int)(got[i] >> 32) & 31;
        double value = (double)(1ll << (47 - power)) / sqrt(2.0 * (raw > 0 ? raw : 1));
        double far = value * 0x1p-49;
        double under = rint(value - far);
        double over = rint(value + far);
        open[i] = raw > 0 && !(under == over
            && under == (double)(uint32_t)got[i]
            && under >= 0x1p30
            && under < 0x1p31
            && got[i] >> 37 == 0);
    }
}
