// The checks of the f64 tables and constants, which check.lisp writes into tables64.h.
#include <mpfr.h>
#include <stdint.h>

#include "table_checks.h"
#include "table_error.h"
#include "tables64.h"

static void check_coarse_tables(mpfr_t power) {
    start_range();

    for (int i = 0; i < 64; i++) {
        set_power_of_two(power, i, 64);
        take_error(error_of(coarse_high[i], 0, 0, power, 63));
    }

    finish_range("coarse_high, 2^(i/64)", -1, 0);
    start_range();

    for (int i = 0; i < 64; i++) {
        set_power_of_two(power, i, 64);
        take_error(error_of(coarse_high[i], coarse_low[i], 1, power, 127));
    }

    finish_range("coarse_high and coarse_low", -1, 0);
}

static void check_fine_table(mpfr_t power) {
    start_range();

    for (int i = 0; i < 128; i++) {
        set_power_of_two(power, i, 8192);
        mpfr_sub_ui(power, power, 1, MPFR_RNDN);
        take_error(error_of(fine[i], 0, 0, power, 64));
    }

    finish_range("fine, 2^(i/8192) - 1", -1, 1);
}

// The terms are ln(2)^n / n!, each 6 places further down than the one before.
static void check_series_terms(mpfr_t logarithm, mpfr_t term, mpfr_t scaled) {
    start_range();
    mpfr_set_ui(term, 1, MPFR_RNDN);

    for (int order = 1; order <= 13; order++) {
        mpfr_const_log2(logarithm, MPFR_RNDN);
        mpfr_mul(term, term, logarithm, MPFR_RNDN);
        mpfr_div_ui(term, term, order, MPFR_RNDN);
        mpfr_div_2ui(scaled, term, 6 * (order - 1), MPFR_RNDN);
        take_error(error_of(terms_high[order - 1], terms_low[order - 1], 1, scaled, 128));
    }

    finish_range("terms_high and terms_low", -1, 0);
}

static void check_constant(
    const char *name,
    uint64_t high,
    uint64_t low,
    const mpfr_t exact,
    int places
) {
    start_range();
    take_error(error_of(high, low, 1, exact, places));
    finish_range(name, -1, 0);
}

// The part of number that lies below 2^-places.
static void take_tail(mpfr_t tail, const mpfr_t number, int places) {
    mpfr_mul_2ui(tail, number, places, MPFR_RNDN);
    mpfr_frac(tail, tail, MPFR_RNDN);
}

static void check_logarithm_constants(mpfr_t logarithm, mpfr_t quotient, mpfr_t tail) {
    mpfr_const_log2(logarithm, MPFR_RNDN);
    mpfr_ui_div(quotient, 1, logarithm, MPFR_RNDN);
    check_constant("1 / ln 2, 128 bits", natural_one, natural_two, quotient, 127);

    take_tail(tail, quotient, 63);
    check_constant("1 / ln 2, words two and three", natural_two, natural_three, tail, 128);

    mpfr_log_ui(tail, 10, MPFR_RNDN);
    mpfr_div(quotient, tail, logarithm, MPFR_RNDN);
    check_constant("ln 10 / ln 2, 128 bits", ten_one, ten_two, quotient, 126);

    take_tail(tail, quotient, 62);
    check_constant("ln 10 / ln 2, words two and three", ten_two, ten_three, tail, 128);
}

void check_tables(mpfr_t first, mpfr_t second, mpfr_t third) {
    check_coarse_tables(first);
    check_fine_table(first);
    check_series_terms(first, second, third);
    check_logarithm_constants(first, second, third);
}
