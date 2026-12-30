// Judges of a product divided by a third number.
#include "whole/divide.h"
#include "whole/judges.h"
#include "whole/width.h"

static Verdict judge_product_of(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    Rounding rounding,
    uint64_t *right
) {
    WholeScratch *wholes = &worker->wholes;

    mpz_set_ui(wholes->first, low_bits(inputs[0], width));
    mpz_set_ui(wholes->second, low_bits(inputs[1], width));
    mpz_mul(wholes->first, wholes->first, wholes->second);
    mpz_set_ui(wholes->second, low_bits(inputs[2], width));

    if (!mpz_sgn(wholes->second)) {
        return OUTSIDE;
    }

    // Nothing is owed when the quotient rounded down does not fit.
    mpz_fdiv_q(wholes->result, wholes->first, wholes->second);
    uint64_t unused;

    if (take_within(worker, width, &unused) == OUTSIDE) {
        return OUTSIDE;
    }

    divide_scratch(worker, rounding);

    if (mpz_sizeinbase(wholes->result, 2) > (size_t)width) {
        mpz_sub_ui(wholes->result, wholes->result, 1);
    }

    return take_within(worker, width, right);
}

#define DEFINE_PRODUCT(name, width, rounding)                                       \
    Verdict judge_##name(Worker *worker, const uint64_t *inputs, uint64_t *right) { \
        return judge_product_of(worker, inputs, width, rounding, right);            \
    }

DEFINE_PRODUCT(product_divided_32, 32, DOWN)
DEFINE_PRODUCT(product_divided_64, 64, DOWN)
DEFINE_PRODUCT(product_divided_near_32, 32, NEAREST)
DEFINE_PRODUCT(product_divided_near_64, 64, NEAREST)
