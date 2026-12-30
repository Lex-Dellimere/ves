/* Decides the facts that Random::Xoshiro rests on, from the matrix of one step over two elements:
   the two jump polynomials and the full period 2^256 - 1. GMP holds the exponents. */
#include <gmp.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

typedef struct {
    uint64_t row[256][4];
} matrix;

static void step(uint64_t s[4]) {
    uint64_t t = s[1] << 17;
    s[2] ^= s[0];
    s[3] ^= s[1];
    s[1] ^= s[2];
    s[0] ^= s[3];
    s[2] ^= t;
    s[3] = s[3] << 45 | s[3] >> 19;
}

/* Row i holds the image of bit i, so a state times the matrix is the sum of the rows of its set
 * bits. */
static void apply(uint64_t out[4], const uint64_t in[4], const matrix *m) {
    uint64_t sum[4] = {0};
    for (int i = 0; i < 256; i++) {
        if (in[i / 64] >> (i % 64) & 1) {
            for (int j = 0; j < 4; j++) {
                sum[j] ^= m->row[i][j];
            }
        }
    }

    memcpy(out, sum, sizeof sum);
}

static void product(matrix *out, const matrix *a, const matrix *b) {
    static matrix made;
    for (int i = 0; i < 256; i++) {
        apply(made.row[i], a->row[i], b);
    }

    *out = made;
}

static void unit(matrix *m) {
    memset(m, 0, sizeof *m);
    for (int i = 0; i < 256; i++) {
        m->row[i][i / 64] = 1ull << (i % 64);
    }
}

static void power(matrix *out, const matrix *base, const mpz_t exponent) {
    static matrix total;
    unit(&total);
    for (long bit = (long)mpz_sizeinbase(exponent, 2) - 1; bit >= 0; bit--) {
        product(&total, &total, &total);
        if (mpz_tstbit(exponent, bit)) {
            product(&total, &total, base);
        }
    }

    *out = total;
}

static void jumped(uint64_t s[4], const uint64_t polynomial[4]) {
    uint64_t total[4] = {0};
    for (int bit = 0; bit < 256; bit++) {
        if (polynomial[bit / 64] >> (bit % 64) & 1) {
            for (int i = 0; i < 4; i++) {
                total[i] ^= s[i];
            }
        }

        step(s);
    }

    memcpy(s, total, sizeof total);
}

int main(void) {
    static const uint64_t jump[2][4] = {
        {0x180ec6d33cfd0aba, 0xd5a61266f0c9392c, 0xa9582618e03fc9aa, 0x39abdc4529b1661c},
        {0x76e15d3efefdcbbf, 0xc5004e441c522fb3, 0x77710069854ee241, 0x39109bb02acbe635},
    };
    static const char *factors[] = {
        "3",
        "5",
        "17",
        "257",
        "641",
        "65537",
        "274177",
        "6700417",
        "67280421310721",
        "59649589127497217",
        "5704689200685129054721",
    };
    static matrix one, moved, whole;
    for (int i = 0; i < 256; i++) {
        uint64_t s[4] = {0};
        s[i / 64] = 1ull << (i % 64);
        step(s);
        memcpy(one.row[i], s, sizeof s);
    }

    int failed = 0;
    mpz_t exponent, period, rest, factor;
    mpz_inits(exponent, period, rest, factor, NULL);
    for (int kind = 0; kind < 2; kind++) {
        mpz_ui_pow_ui(exponent, 2, kind ? 192 : 128);
        power(&moved, &one, exponent);
        int same = 1;
        for (int i = 0; i < 256; i++) {
            uint64_t s[4] = {0};
            s[i / 64] = 1ull << (i % 64);
            jumped(s, jump[kind]);
            same &= !memcmp(s, moved.row[i], sizeof s);
        }

        printf("polynomial for 2^%d steps right: %d\n", kind ? 192 : 128, same);
        failed |= !same;
    }

    unit(&whole);
    mpz_ui_pow_ui(period, 2, 256);
    mpz_sub_ui(period, period, 1);
    mpz_set(rest, period);
    power(&moved, &one, period);
    int full = !memcmp(&moved, &whole, sizeof whole);
    for (int i = 0; i < 11; i++) {
        mpz_set_str(factor, factors[i], 10);
        full &= mpz_probab_prime_p(factor, 40) > 0 && mpz_divisible_p(rest, factor);
        mpz_divexact(rest, rest, factor);
        mpz_divexact(exponent, period, factor);
        power(&moved, &one, exponent);
        full &= memcmp(&moved, &whole, sizeof whole) != 0;
    }

    full &= mpz_cmp_ui(rest, 1) == 0;
    printf("period 2^256 - 1: %d\n", full);
    return failed || !full;
}
