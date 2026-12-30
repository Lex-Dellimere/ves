// Measures table entries against MPFR and keeps the range of their errors.
#include <stdio.h>

#include "table_error.h"

static double least;
static double most;
static int failed;

double error_of(uint64_t high, uint64_t low, int is_wide, const mpfr_t exact, int places) {
    mpfr_t held;
    mpfr_t right;
    mpfr_inits2(400, held, right, (mpfr_ptr)0);
    mpfr_set_ui(held, high, MPFR_RNDN);

    if (is_wide) {
        mpfr_mul_2ui(held, held, 64, MPFR_RNDN);
        mpfr_add_ui(held, held, low, MPFR_RNDN);
    }

    mpfr_mul_2ui(right, exact, places, MPFR_RNDN);
    mpfr_sub(held, held, right, MPFR_RNDN);
    double error = mpfr_get_d(held, MPFR_RNDA);
    mpfr_clears(held, right, (mpfr_ptr)0);

    return error;
}

void start_range(void) {
    least = 1e300;
    most = -1e300;
}

void take_error(double error) {
    if (error < least) {
        least = error;
    }

    if (error > most) {
        most = error;
    }
}

void finish_range(const char *name, double low, double high) {
    int right = least >= low && most <= high;
    printf(
        "%-46s error from %+.4f to %+.4f units%s\n",
        name,
        least,
        most,
        right ? "" : "  WRONG"
    );
    failed += !right;
}

int count_failed_ranges(void) {
    return failed;
}
