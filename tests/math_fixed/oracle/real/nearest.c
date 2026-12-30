// Takes more bits from MPFR until a true value is clear of the middle between whole numbers.
#include "real/nearest.h"

static int64_t clamp_whole(int64_t whole, int64_t low, int64_t high) {
    return whole < low ? low : whole > high ? high : whole;
}

static void set_precision(RealScratch *reals, mpfr_prec_t bits) {
    mpfr_set_prec(reals->out, bits);
    mpfr_set_prec(reals->first, bits);
    mpfr_set_prec(reals->second, bits);
}

static int is_clear_of_middle(RealScratch *reals, mpfr_prec_t bits) {
    mpfr_sub(reals->second, reals->out, reals->first, MPFR_RNDN);
    mpfr_abs(reals->second, reals->second, MPFR_RNDN);
    mpfr_ui_sub(reals->second, 1, reals->second, MPFR_RNDN);
    mpfr_sub_d(reals->second, reals->second, 0.5, MPFR_RNDN);
    mpfr_abs(reals->second, reals->second, MPFR_RNDN);

    return mpfr_cmp_ui_2exp(reals->second, 1, -(long)bits + 80) > 0;
}

static int64_t find_by_mpfr(
    Worker *worker,
    RealFunction exact,
    const int64_t *values,
    int64_t low,
    int64_t high
) {
    RealScratch *reals = &worker->reals;
    int64_t whole = 0;

    for (mpfr_prec_t bits = 160; bits <= 2560; bits *= 4) {
        set_precision(reals, bits);
        exact(worker, values);

        if (mpfr_cmp_si(reals->out, low) <= 0) {
            return low;
        }

        if (mpfr_cmp_si(reals->out, high) >= 0) {
            return high;
        }

        mpfr_roundeven(reals->first, reals->out);
        whole = mpfr_get_si(reals->first, MPFR_RNDN);

        if (is_clear_of_middle(reals, bits)) {
            break;
        }
    }

    return clamp_whole(whole, low, high);
}

int64_t find_nearest(
    Worker *worker,
    long double fast,
    long double margin,
    RealFunction exact,
    const int64_t *values,
    int64_t low,
    int64_t high
) {
    if (!pure) {
        long double under = rintl(fast - margin);
        long double over = rintl(fast + margin);

        if (under == over) {
            return under < low ? low : under > high ? high : (int64_t)under;
        }
    }

    worker->by_mpfr++;

    return find_by_mpfr(worker, exact, values, low, high);
}
