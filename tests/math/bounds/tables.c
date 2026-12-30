// Checks every table and constant of the exponential kernels against MPFR.
#include <mpfr.h>
#include <stdio.h>

#include "table_checks.h"
#include "table_error.h"

void set_power_of_two(mpfr_t result, int index, int parts) {
    mpfr_set_si(result, index, MPFR_RNDN);
    mpfr_div_ui(result, result, parts, MPFR_RNDN);
    mpfr_exp2(result, result, MPFR_RNDN);
}

int main(void) {
    mpfr_t first;
    mpfr_t second;
    mpfr_t third;
    mpfr_inits2(400, first, second, third, (mpfr_ptr)0);

    check_tables(first, second, third);

    mpfr_clears(first, second, third, (mpfr_ptr)0);
    int failed = count_failed_ranges();
    puts(failed ? "WRONG" : "all right");

    return failed != 0;
}
