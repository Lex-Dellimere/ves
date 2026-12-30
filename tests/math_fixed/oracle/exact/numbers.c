// Turns words into MPFR numbers, the same way as the tested program.
#include "exact/exact.h"

void set_operand(mpfr_t number, uint64_t first_word, uint64_t second_word, int above_zero) {
    mpfr_set_ui(number, first_word * 0x9E3779B97F4A7C15u, MPFR_RNDN);
    mpfr_div_2ui(number, number, 64, MPFR_RNDN);
    mpfr_add_ui(number, number, second_word, MPFR_RNDN);
    mpfr_div_2ui(number, number, 64, MPFR_RNDN);
    mpfr_add_ui(number, number, (first_word >> 58) & 31, MPFR_RNDN);

    if (above_zero) {
        mpfr_add_d(number, number, 0x1p-60, MPFR_RNDN);
    } else if (first_word & 1) {
        mpfr_neg(number, number, MPFR_RNDN);
    }
}

void set_result(mpfr_t number, const uint64_t words[4]) {
    mpfr_set_ui(number, words[2], MPFR_RNDN);
    mpfr_div_2ui(number, number, 64, MPFR_RNDN);
    mpfr_add_ui(number, number, words[1], MPFR_RNDN);
    mpfr_div_2ui(number, number, 64, MPFR_RNDN);
    mpfr_add_ui(number, number, words[0], MPFR_RNDN);

    if (words[3]) {
        mpfr_neg(number, number, MPFR_RNDN);
    }
}
