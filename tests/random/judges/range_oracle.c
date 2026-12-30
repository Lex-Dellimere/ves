/* Judges Range::below, which takes the low 64 bits of the noise, and Range::below_strict with GMP.
   range_oracle cases SEED PAIRS > cases       writes pairs of words on both sides of the edges
   range_oracle judge SEED PAIRS < answers     decides every answer with exact whole numbers */
#include <gmp.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static const uint32_t counts[] = {1,   2,     3,     6,     10,          255,        256,
                                  257, 65535, 65536, 65537, 0x80000000u, 0xFFFFFFFFu};
#define COUNTS (sizeof counts / sizeof counts[0])

static gmp_randstate_t source;
static mpz_t full;

static uint32_t any_count(void) {
    if (gmp_urandomb_ui(source, 1)) {
        return counts[gmp_urandomm_ui(source, COUNTS)];
    }

    uint32_t count = gmp_urandomb_ui(source, 1 + gmp_urandomm_ui(source, 32));
    return count ? count : 1;
}

/* The least noise that gives value: value * 2^96 / count, rounded up. */
static void edge_of(mpz_t noise, uint32_t count, uint32_t value) {
    mpz_mul_ui(noise, full, value);
    mpz_cdiv_q_ui(noise, noise, count);
}

static uint32_t next_case(mpz_t noise, long number) {
    long fixed = (long)COUNTS * 8;
    uint32_t count;
    if (number < fixed) {
        count = counts[number / 8];
        switch (number % 8) {
        case 0: mpz_set_ui(noise, 0); break;
        case 1: mpz_set_ui(noise, 1); break;
        case 2: mpz_sub_ui(noise, full, 1); break;
        case 3: mpz_sub_ui(noise, full, 2); break;
        case 4: edge_of(noise, count, count - 1); break;
        case 5: edge_of(noise, count, count / 2); break;
        case 6: mpz_set_ui(noise, 0xFFFFFFFFul); break;
        default: mpz_set_ui(noise, 0xFFFFFFFFFFFFFFFFul); break;
        }

        return count;
    }

    count = any_count();
    int kind = number % 3;
    if (kind == 2) {
        mpz_urandomb(noise, source, 96);
        return count;
    }

    edge_of(noise, count, gmp_urandomm_ui(source, count));
    if (number % 2) {
        /* The edge of the 64 bit form, with random bits above it. */
        uint32_t value = gmp_urandomm_ui(source, count);
        mpz_set_ui(noise, value);
        mpz_mul_2exp(noise, noise, 64);
        mpz_cdiv_q_ui(noise, noise, count);
    }

    if (kind == 1 && mpz_sgn(noise) > 0) {
        mpz_sub_ui(noise, noise, 1);
    }

    return count;
}

int main(int given, char **words) {
    if (given != 4) {
        return 2;
    }

    unsigned long seed = strtoul(words[2], 0, 10);
    long pairs = strtol(words[3], 0, 10);
    gmp_randinit_mt(source);
    gmp_randseed_ui(source, seed);
    mpz_init(full);
    mpz_ui_pow_ui(full, 2, 96);
    mpz_t noise;
    mpz_t part;
    mpz_inits(noise, part, NULL);
    long wrong = 0;
    long answered = 0;
    for (long number = 0; number < pairs; number++) {
        uint32_t count = next_case(noise, number);
        mpz_tdiv_q_2exp(part, noise, 64);
        uint64_t second = mpz_get_ui(part) | (uint64_t)count << 32;
        mpz_tdiv_r_2exp(part, noise, 64);
        uint64_t pair[2] = {mpz_get_ui(part), second};
        if (!strcmp(words[1], "cases")) {
            fwrite(pair, 8, 2, stdout);
            continue;
        }

        uint64_t have[2];
        if (fread(have, 8, 2, stdin) != 2) {
            break;
        }

        answered++;
        mpz_mul_ui(part, noise, count);
        mpz_tdiv_q_2exp(part, part, 96);
        uint64_t want = mpz_get_ui(part) << 32;
        mpz_tdiv_r_2exp(part, noise, 64);
        mpz_mul_ui(part, part, count);
        mpz_tdiv_q_2exp(part, part, 64);
        want |= mpz_get_ui(part);
        if (have[0] != want || have[1] != want) {
            if (wrong++ < 5) {
                gmp_printf(
                    "wrong: noise %Zd count %u have %lu %lu want %lu\n", noise, count, have[0],
                    have[1], want
                );
            }
        }
    }

    if (!strcmp(words[1], "judge")) {
        printf("seed %lu: %ld of %ld answered, %ld wrong\n", seed, answered, pairs, wrong);
        return wrong > 0 || answered != pairs;
    }

    return 0;
}
