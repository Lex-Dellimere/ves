// Rounds an MPFR result the way a format with subnormal numbers holds it.
#pragma once

#include <mpfr.h>

// The exponent range of the format must be set in MPFR, and direction is what MPFR returned.
static inline void round_to_subnormal(mpfr_t result, int direction) {
    direction = mpfr_check_range(result, direction, MPFR_RNDN);
    mpfr_subnormalize(result, direction, MPFR_RNDN);
}
