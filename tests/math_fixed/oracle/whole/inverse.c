// Judges of the inverse of a divisor that has its top bit set.
#include "whole/judges.h"
#include "whole/width.h"

static Verdict invert(
    Worker *worker,
    uint64_t large,
    int width,
    uint64_t *right
) {
    WholeScratch *wholes = &worker->wholes;

    if (!(large >> (width - 1))) {
        return OUTSIDE;
    }

    mpz_set_ui(wholes->first, 1);
    mpz_mul_2exp(wholes->first, wholes->first, 2 * width);
    mpz_sub_ui(wholes->first, wholes->first, 1);
    mpz_fdiv_q_ui(wholes->result, wholes->first, large);
    mpz_clrbit(wholes->result, width);

    return take_within(worker, width, right);
}

Verdict judge_inverse_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    return invert(worker, low_bits(inputs[0], 32), 32, right);
}

Verdict judge_inverse_64(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    return invert(worker, inputs[0], 64, right);
}
