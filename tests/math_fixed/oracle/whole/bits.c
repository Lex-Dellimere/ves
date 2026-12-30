// Judges that count, reverse and turn bits, by GMP.
#include "whole/judges.h"
#include "whole/width.h"

static uint8_t mirror_byte(Worker *worker, uint8_t byte) {
    mpz_set_ui(worker->wholes.first, byte);
    mpz_set_ui(worker->wholes.second, 0);

    for (int i = 0; i < 8; i++) {
        if (mpz_tstbit(worker->wholes.first, i)) {
            mpz_setbit(worker->wholes.second, 7 - i);
        }
    }

    return mpz_get_ui(worker->wholes.second);
}

// GMP finds the mirrored form of each byte once in each thread.
static uint8_t recall_mirrored_byte(Worker *worker, uint8_t byte) {
    static _Thread_local uint8_t known[256];
    static _Thread_local uint8_t table[256];

    if (!known[byte]) {
        table[byte] = mirror_byte(worker, byte);
        known[byte] = 1;
    }

    return table[byte];
}

static inline Verdict judge_ones(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    mpz_set_ui(worker->wholes.first, low_bits(inputs[0], width));
    *right = mpz_popcount(worker->wholes.first);

    return INSIDE;
}

static inline Verdict judge_leading(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    mpz_set_ui(worker->wholes.first, low_bits(inputs[0], width));

    if (mpz_sgn(worker->wholes.first)) {
        *right = width - mpz_sizeinbase(worker->wholes.first, 2);
    } else {
        *right = width;
    }

    return INSIDE;
}

static inline Verdict judge_trailing(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    mpz_set_ui(worker->wholes.first, low_bits(inputs[0], width));

    if (mpz_sgn(worker->wholes.first)) {
        *right = mpz_scan1(worker->wholes.first, 0);
    } else {
        *right = width;
    }

    return INSIDE;
}

static inline Verdict judge_reversed(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    uint64_t mirrored = 0;

    for (int i = 0; i < width; i += 8) {
        uint8_t byte = inputs[0] >> i & 255;
        mirrored |= (uint64_t)recall_mirrored_byte(worker, byte) << (width - 8 - i);
    }

    *right = mirrored;

    return INSIDE;
}

static inline Verdict judge_rotated_left(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    WholeScratch *wholes = &worker->wholes;

    mpz_set_ui(wholes->first, low_bits(inputs[0], width));
    mpz_mul_2exp(wholes->first, wholes->first, (inputs[1] & 0xFFFFFFFF) % width);
    mpz_fdiv_q_2exp(wholes->second, wholes->first, width);
    mpz_fdiv_r_2exp(wholes->first, wholes->first, width);
    mpz_add(wholes->first, wholes->first, wholes->second);
    *right = mpz_get_ui(wholes->first);

    return INSIDE;
}

static inline Verdict judge_rotated_right(
    Worker *worker,
    const uint64_t *inputs,
    int width,
    uint64_t *right
) {
    uint64_t turned[2] = { inputs[0], width - (inputs[1] & 0xFFFFFFFF) % width };

    return judge_rotated_left(worker, turned, width, right);
}

DEFINE_EVERY_WIDTH(ones)
DEFINE_EVERY_WIDTH(leading)
DEFINE_EVERY_WIDTH(trailing)
DEFINE_EVERY_WIDTH(reversed)
DEFINE_EVERY_WIDTH(rotated_left)
DEFINE_EVERY_WIDTH(rotated_right)
