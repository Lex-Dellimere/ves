// The checks of the f32 tables, which check.lisp writes into tables32.h.
#include <mpfr.h>
#include <stdint.h>

#include "table_checks.h"
#include "table_error.h"
#include "tables32.h"

void check_tables(mpfr_t first, mpfr_t second, mpfr_t third) {
    start_range();

    for (int i = 0; i < 64; i++) {
        set_power_of_two(first, i, 64);
        take_error(error_of(coarse_powers[i], 0, 0, first, 62));
    }

    finish_range("coarse_powers, 2^(i/64)", -1, 1);
    start_range();

    for (int i = 0; i < 32; i++) {
        set_power_of_two(first, i, 2048);
        mpfr_sub_ui(first, first, 1, MPFR_RNDN);
        take_error(error_of(fine_powers[i], 0, 0, first, 64));
    }

    finish_range("fine_powers, 2^(i/2048) - 1", -1, 1);
}
