// Checks of whole blocks of consecutive inputs, so that a full run takes minutes.
#ifndef QUICK_QUICK_H
#define QUICK_QUICK_H

#include <stdint.h>

// Looks at count results, 4096 at most, and sets open[i] where the judge has to decide.
typedef void (*QuickFunction)(
    uint64_t start,
    int count,
    const int64_t *restrict got,
    uint8_t *restrict open
);

// Returns NULL for a function that has no quick check.
QuickFunction find_quick(const char *name);

#define DECLARE_QUICK(name)             \
    void quick_##name(                  \
        uint64_t start,                 \
        int count,                      \
        const int64_t *restrict got,    \
        uint8_t *restrict open          \
    )

DECLARE_QUICK(sine_32);
DECLARE_QUICK(cosine_32);
DECLARE_QUICK(both_32);
DECLARE_QUICK(fixed_sine);
DECLARE_QUICK(fixed_cosine);
DECLARE_QUICK(fixed_both);
DECLARE_QUICK(power_32);
DECLARE_QUICK(fixed_power);
DECLARE_QUICK(fixed_exponential);
DECLARE_QUICK(logarithm_two_32);
DECLARE_QUICK(fixed_logarithm_two);
DECLARE_QUICK(fixed_logarithm);
DECLARE_QUICK(root_32);
DECLARE_QUICK(fixed_root);
DECLARE_QUICK(fixed_inverse_root);
DECLARE_QUICK(fixed_reciprocal);
DECLARE_QUICK(fixed_tangent);
DECLARE_QUICK(length_16);
DECLARE_QUICK(angle_16);
DECLARE_QUICK(inverse_root_32);
DECLARE_QUICK(ones);
DECLARE_QUICK(leading);
DECLARE_QUICK(trailing);
DECLARE_QUICK(root);
DECLARE_QUICK(nearest_root);
DECLARE_QUICK(cube_root);
DECLARE_QUICK(inverse_32);
DECLARE_QUICK(from_degrees_32);
DECLARE_QUICK(from_degrees_16);
DECLARE_QUICK(to_degrees_32);
DECLARE_QUICK(shorter_32);
DECLARE_QUICK(from_radians_32);
DECLARE_QUICK(from_radians_16);
DECLARE_QUICK(to_radians_32);

#endif
