/* Prints the table of Random::Kernel::Logarithm: -ln(R / 2^63) in units of 2^-63 for each
 * reciprocal R. */
#include <gmp.h>
#include <mpfr.h>
#include <stdio.h>

int main(void) {
    mpfr_t value;
    mpz_t whole;
    mpfr_init2(value, 200);
    mpz_init(whole);
    for (int i = 0; i < 64; i++) {
        mpz_ui_pow_ui(whole, 2, 69);
        mpz_cdiv_q_ui(whole, whole, 64 + i);
        mpfr_set_z_2exp(value, whole, -63, MPFR_RNDN);
        mpfr_log(value, value, MPFR_RNDN);
        mpfr_neg(value, value, MPFR_RNDN);
        mpfr_mul_2ui(value, value, 63, MPFR_RNDN);
        mpfr_get_z(whole, value, MPFR_RNDN);
        unsigned long bits = mpz_get_ui(whole);
        printf(
            "%s0x%04lX_%04lX_%04lX_%04lX,%s", i % 4 ? "" : "        ", bits >> 48,
            bits >> 32 & 0xFFFF, bits >> 16 & 0xFFFF, bits & 0xFFFF, i % 4 == 3 ? "\n" : " "
        );
    }

    return 0;
}
