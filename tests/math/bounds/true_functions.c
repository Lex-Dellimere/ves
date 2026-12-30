// 2^x - 1 and 10^x - 1 from the natural function, with 260 bits.
#include "true_functions.h"

int exact_two_less_one(mpfr_t result, const mpfr_t input, mpfr_rnd_t mode) {
    mpfr_t factor;
    mpfr_init2(factor, 260);
    mpfr_const_log2(factor, MPFR_RNDN);
    mpfr_mul(factor, factor, input, MPFR_RNDN);
    int code = mpfr_expm1(result, factor, mode);
    mpfr_clear(factor);

    return code;
}

int exact_ten_less_one(mpfr_t result, const mpfr_t input, mpfr_rnd_t mode) {
    mpfr_t factor;
    mpfr_init2(factor, 260);
    mpfr_log_ui(factor, 10, MPFR_RNDN);
    mpfr_mul(factor, factor, input, MPFR_RNDN);
    int code = mpfr_expm1(result, factor, mode);
    mpfr_clear(factor);

    return code;
}
