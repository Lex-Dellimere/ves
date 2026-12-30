// Holds each error against the stated one and prints the line of a function.
#include "exact/measure.h"
#include <stdio.h>

static void set_bound(ErrorScratch *scratch, const Stated *stated, const mpfr_t right) {
    mpfr_abs(scratch->bound, right, MPFR_RNDN);
    mpfr_mul_2si(scratch->bound, scratch->bound, stated->part, MPFR_RNDN);
    mpfr_set_ui_2exp(scratch->least, 1, stated->least, MPFR_RNDN);
    mpfr_max(scratch->bound, scratch->bound, scratch->least, MPFR_RNDN);
}

void add_error(
    Measure *measure,
    ErrorScratch *scratch,
    const Stated *stated,
    const mpfr_t got,
    const mpfr_t right,
    const uint64_t words[2]
) {
    if (mpfr_cmp_d(right, 0x1p64) >= 0 || mpfr_cmp_d(right, -0x1p64) <= 0) {
        return;
    }

    measure->tested++;
    mpfr_sub(scratch->far, got, right, MPFR_RNDN);
    mpfr_abs(scratch->far, scratch->far, MPFR_RNDN);
    set_bound(scratch, stated, right);
    measure->over += mpfr_cmp(scratch->far, scratch->bound) > 0;
    mpfr_div(scratch->far, scratch->far, scratch->bound, MPFR_RNDN);

    if (mpfr_cmp(scratch->far, measure->most) > 0) {
        mpfr_set(measure->most, scratch->far, MPFR_RNDN);
        measure->worst[0] = words[0];
        measure->worst[1] = words[1];
    }
}

void print_measure(const Measure *measure, const char *name) {
    mpfr_printf(
        "%-18s %llu inputs, %llu over the stated error, largest %.3Rf of it (%llx %llx)\n",
        name,
        (unsigned long long)measure->tested,
        (unsigned long long)measure->over,
        measure->most,
        (unsigned long long)measure->worst[0],
        (unsigned long long)measure->worst[1]
    );
}
