// Judges of the rest of a division.
#include "whole/judges.h"
#include "whole/width.h"

Verdict judge_rest_32(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    if (!low_bits(inputs[1], 32)) {
        return OUTSIDE;
    }

    mpz_set_ui(worker->wholes.first, low_bits(inputs[0], 32));
    *right = mpz_fdiv_ui(worker->wholes.first, low_bits(inputs[1], 32));

    return INSIDE;
}

Verdict judge_rest_64(Worker *worker, const uint64_t *inputs, uint64_t *right) {
    if (!inputs[1]) {
        return OUTSIDE;
    }

    mpz_set_ui(worker->wholes.first, inputs[0]);
    *right = mpz_fdiv_ui(worker->wholes.first, inputs[1]);

    return INSIDE;
}
