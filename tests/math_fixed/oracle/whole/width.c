// Keeps a whole result that fits its width.
#include "whole/width.h"

static Verdict take_signed(Worker *worker, int width, uint64_t *right) {
    WholeScratch *wholes = &worker->wholes;

    mpz_set_si(wholes->spare, 1);
    mpz_mul_2exp(wholes->spare, wholes->spare, -width - 1);

    if (mpz_cmp(wholes->result, wholes->spare) >= 0) {
        return OUTSIDE;
    }

    mpz_neg(wholes->spare, wholes->spare);

    if (mpz_cmp(wholes->result, wholes->spare) < 0) {
        return OUTSIDE;
    }

    *right = (uint64_t)mpz_get_si(wholes->result);

    return INSIDE;
}

Verdict take_within(Worker *worker, int width, uint64_t *right) {
    mpz_t *result = &worker->wholes.result;

    if (width > 0 && (mpz_sgn(*result) < 0 || mpz_sizeinbase(*result, 2) > (size_t)width)) {
        return OUTSIDE;
    }

    if (width < 0) {
        return take_signed(worker, width, right);
    }

    *right = mpz_get_ui(*result);

    return INSIDE;
}
