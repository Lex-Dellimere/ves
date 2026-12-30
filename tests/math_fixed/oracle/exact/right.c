// The right result of each function of Math::Exact, by MPFR.
#include "exact/exact.h"

void compute_right(
    int number,
    mpfr_t right,
    const mpfr_t first,
    const mpfr_t second,
    uint64_t divisor_word
) {
    switch (number) {
        case 200:
            mpfr_mul(right, first, second, MPFR_RNDN);
            break;

        case 201:
            mpfr_div_ui(
                right,
                first,
                (uint32_t)divisor_word ? (uint32_t)divisor_word : 1,
                MPFR_RNDN
            );
            break;

        case 202:
            mpfr_sub(right, first, second, MPFR_RNDN);
            break;

        case 203:
            mpfr_div(right, first, second, MPFR_RNDN);
            break;

        case 204:
            mpfr_sqrt(right, first, MPFR_RNDN);
            break;

        case 205:
            mpfr_exp2(right, first, MPFR_RNDN);
            break;

        case 206:
            mpfr_exp(right, first, MPFR_RNDN);
            break;

        case 207:
            mpfr_log(right, first, MPFR_RNDN);
            break;

        case 208:
            mpfr_log2(right, first, MPFR_RNDN);
            break;

        case 209:
            mpfr_sinu(right, first, 1, MPFR_RNDN);
            break;

        case 210:
            mpfr_cosu(right, first, 1, MPFR_RNDN);
            break;

        case 211:
            mpfr_sin(right, first, MPFR_RNDN);
            break;

        case 212:
            mpfr_cos(right, first, MPFR_RNDN);
            break;

        case 213:
            mpfr_atan(right, first, MPFR_RNDN);
            break;

        case 214:
            mpfr_const_pi(right, MPFR_RNDN);
            break;

        case 215:
            mpfr_const_log2(right, MPFR_RNDN);
            break;
    }
}
