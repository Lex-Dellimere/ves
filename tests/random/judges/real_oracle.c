/* Judges Random::Real with MPFR.
   real_oracle cases SEED COUNT > cases      real_oracle judge SEED COUNT < answers
   A case is 34 random words, which stand for a number from 0 to 1 whose further bits are unknown.
 */
#include <gmp.h>
#include <mpfr.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define WORDS 34
#define BITS (32 * WORDS)

static gmp_randstate_t source;

static uint64_t next_random(void) {
    static mpz_t held;
    static int is_ready;
    if (!is_ready) {
        mpz_init(held);
        is_ready = 1;
    }

    mpz_urandomb(held, source, 64);
    return mpz_get_ui(held);
}

/* The highest set bit stands anywhere, and the bits after it are random, all 0, all 1 or a mix. */
static void next_case(uint32_t words[WORDS], uint64_t *kind, long number) {
    unsigned char bits[BITS];
    *kind = number % 13;
    int reach = *kind < 3 ? 170 : *kind < 6 ? BITS : *kind < 10 ? 8 : 66;
    int edge = *kind < 3 ? 126 + 23 * (next_random() % 2) : 1022 + 52 * (next_random() % 2);
    int zeros = next_random() % (reach + 1);
    if (next_random() % 4 == 0) {
        zeros = next_random() % 4;
    } else if (*kind < 6 && next_random() % 3 == 0) {
        zeros = edge - 3 + next_random() % 6;
    }

    int style = next_random() % 5;
    int change = zeros + next_random() % 80;
    for (int i = 0; i < BITS; i++) {
        int random_bit = next_random() >> 63;
        int bit = style == 0   ? 0
                  : style == 1 ? 1
                  : style == 2 ? i >= change
                  : style == 3 ? i < change
                               : random_bit;
        bits[i] = i < zeros ? 0 : i == zeros ? 1 : bit;
    }

    for (int i = 0; i < WORDS; i++) {
        words[i] = 0;
        for (int j = 0; j < 32; j++) {
            words[i] = words[i] << 1 | bits[i * 32 + j];
        }
    }
}

static uint64_t bits_of_float(float value) {
    uint32_t raw;
    memcpy(&raw, &value, 4);
    return raw;
}

static uint64_t bits_of_double(double value) {
    uint64_t raw;
    memcpy(&raw, &value, 8);
    return raw;
}

/* The unknown bits make the number a little larger than the words say. */
static uint64_t wanted(const uint32_t words[WORDS], uint64_t kind) {
    mpfr_t exact;
    mpz_t whole;
    mpz_init(whole);
    for (int i = 0; i < WORDS; i++) {
        mpz_mul_2exp(whole, whole, 32);
        mpz_add_ui(whole, whole, words[i]);
    }

    mpz_mul_2exp(whole, whole, 1);
    mpz_add_ui(whole, whole, 1);
    mpfr_init2(exact, BITS + 8);
    mpfr_set_z_2exp(exact, whole, -(BITS + 1), MPFR_RNDN);
    uint64_t result = 0;
    static const mpfr_rnd_t ways[] = {MPFR_RNDD, MPFR_RNDU, MPFR_RNDN};
    if (kind < 3) {
        result = bits_of_float(mpfr_get_flt(exact, ways[kind]));
    } else if (kind < 6) {
        result = bits_of_double(mpfr_get_d(exact, ways[kind - 3]));
    } else if (kind >= 10) {
        /* The first 53 bits, or 24 bits of one of the two words, with nothing after them. */
        mpz_set_ui(whole, words[kind == 12]);
        if (kind == 10) {
            mpz_mul_2exp(whole, whole, 32);
            mpz_add_ui(whole, whole, words[1]);
        }

        mpz_fdiv_q_2exp(whole, whole, kind == 10 ? 11 : 8);
        mpfr_set_z_2exp(exact, whole, kind == 10 ? -53 : -24, MPFR_RNDN);
        double even = mpfr_get_d(exact, MPFR_RNDN);
        result = kind == 10 ? bits_of_double(even) : bits_of_float((float)even);
    } else {
        /* A fraction from 0 is floor(u * 2^n). From -1 it is floor(u * 2^n), with its top half
         * below 0. */
        static const int shifts[] = {15, 16, 31, 32};
        mpfr_mul_2ui(exact, exact, shifts[kind - 6], MPFR_RNDD);
        mpfr_get_z(whole, exact, MPFR_RNDD);
        result = mpz_get_ui(whole);
    }

    mpfr_clear(exact);
    mpz_clear(whole);
    return result;
}

int main(int given, char **arguments) {
    if (given != 4) {
        return 2;
    }

    unsigned long seed = strtoul(arguments[2], 0, 10);
    long count = strtol(arguments[3], 0, 10);
    gmp_randinit_mt(source);
    gmp_randseed_ui(source, seed);
    int judging = !strcmp(arguments[1], "judge");
    long wrong = 0;
    long answered = 0;
    for (long number = 0; number < count; number++) {
        uint32_t words[WORDS];
        uint64_t kind;
        next_case(words, &kind, number);
        if (!judging) {
            uint64_t block[32] = {0};
            memcpy(block, words, sizeof words);
            block[17] = kind;
            fwrite(block, 8, 32, stdout);
            continue;
        }

        uint64_t have;
        if (fread(&have, 8, 1, stdin) != 1) {
            break;
        }

        answered++;
        uint64_t want = wanted(words, kind);
        if (have != want && wrong++ < 5) {
            printf("wrong: case %ld kind %lu have %lx want %lx\n", number, kind, have, want);
        }
    }

    if (judging) {
        printf("seed %lu: %ld of %ld answered, %ld wrong\n", seed, answered, count, wrong);
        return wrong > 0 || answered != count;
    }

    return 0;
}
