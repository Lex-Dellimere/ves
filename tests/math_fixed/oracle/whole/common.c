// Judges of the greatest common divisor.
#include "whole/judges.h"
#include "whole/width.h"

static Verdict judge_common(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    WholeScratch *wholes = &worker->wholes;

    mpz_set_ui(wholes->first, low_bits(inputs[0], width));
    mpz_set_ui(wholes->second, low_bits(inputs[1], width));
    mpz_gcd(wholes->result, wholes->first, wholes->second);

    return take_within(worker, width, right);
}

DEFINE_WIDTH_JUDGE(common, 32)
DEFINE_WIDTH_JUDGE(common, 64)
