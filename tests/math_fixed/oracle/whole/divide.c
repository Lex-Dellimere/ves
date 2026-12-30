// Rounded division by GMP, and its judges.
#include "whole/divide.h"
#include "whole/judges.h"
#include "whole/width.h"

void divide_scratch(Worker *worker, Rounding rounding) {
    WholeScratch *wholes = &worker->wholes;

    if (rounding == UP) {
        mpz_cdiv_q(wholes->result, wholes->first, wholes->second);

        return;
    }

    mpz_fdiv_qr(wholes->result, wholes->spare, wholes->first, wholes->second);

    if (rounding == DOWN) {
        return;
    }

    mpz_mul_2exp(wholes->spare, wholes->spare, 1);
    int side = mpz_cmpabs(wholes->spare, wholes->second);

    if (side > 0 || (side == 0 && mpz_odd_p(wholes->result))) {
        mpz_add_ui(wholes->result, wholes->result, 1);
    }
}

static void set_operands(Worker *worker, const uint64_t *inputs, int width) {
    WholeScratch *wholes = &worker->wholes;

    if (width > 0) {
        mpz_set_ui(wholes->first, low_bits(inputs[0], width));
        mpz_set_ui(wholes->second, low_bits(inputs[1], width));
    } else if (width == -32) {
        mpz_set_si(wholes->first, (int32_t)inputs[0]);
        mpz_set_si(wholes->second, (int32_t)inputs[1]);
    } else {
        mpz_set_si(wholes->first, (int64_t)inputs[0]);
        mpz_set_si(wholes->second, (int64_t)inputs[1]);
    }
}

static Verdict judge_quotient_of(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    Rounding rounding,
    uint64_t *right
) {
    set_operands(worker, inputs, width);

    if (mpz_sgn(worker->wholes.second) <= 0) {
        return OUTSIDE;
    }

    divide_scratch(worker, rounding);

    return take_within(worker, width, right);
}

#define DEFINE_DIVIDED(name, width, rounding)                                        \
    Verdict judge_##name(Worker *worker, const uint64_t *inputs, uint64_t *right) {  \
        return judge_quotient_of(worker, inputs, width, rounding, right);            \
    }

DEFINE_DIVIDED(down_32, 32, DOWN)
DEFINE_DIVIDED(up_32, 32, UP)
DEFINE_DIVIDED(near_32, 32, NEAREST)
DEFINE_DIVIDED(down_64, 64, DOWN)
DEFINE_DIVIDED(up_64, 64, UP)
DEFINE_DIVIDED(near_64, 64, NEAREST)
DEFINE_DIVIDED(down_signed_32, -32, DOWN)
DEFINE_DIVIDED(up_signed_32, -32, UP)
DEFINE_DIVIDED(near_signed_32, -32, NEAREST)
DEFINE_DIVIDED(down_signed_64, -64, DOWN)
DEFINE_DIVIDED(up_signed_64, -64, UP)
DEFINE_DIVIDED(near_signed_64, -64, NEAREST)
