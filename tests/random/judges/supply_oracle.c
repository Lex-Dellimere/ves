/* Judges Random::Supply with GMP.
   supply_oracle cases SEED COUNT > cases      supply_oracle judge SEED COUNT < answers
   A case is a block of 128 bits and 14 counts. Each draw is the whole number of part * count, and
   the rest is the next part. A block serves counts that hold 2^64 results together, with each count
   rounded up to a power of two. */
#include <gmp.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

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

static uint32_t next_count(int style) {
    static const uint32_t edges[] = {1,   2,     3,     6,     52,          255,        256,
                                     257, 65535, 65536, 65537, 0x80000000u, 0xFFFFFFFFu};
    if (style == 0) {
        return 6;
    }

    if (style == 1) {
        return edges[next_random() % 13];
    }

    uint32_t count = next_random() >> (32 + next_random() % 32);
    return count ? count : 1;
}

/* Random bits, or a part just below or just above a step of the first count. */
static void next_case(uint64_t block[16], long number) {
    int style = number % 3;
    for (int i = 2; i < 16; i++) {
        block[i] = next_count(style);
    }

    block[0] = next_random();
    block[1] = next_random();
    if (next_random() % 2) {
        mpz_t part;
        mpz_init_set_ui(part, 1);
        mpz_mul_2exp(part, part, 128);
        uint64_t count = next_random() % 2 ? 6 : block[2];
        mpz_mul_ui(part, part, next_random() % count);
        mpz_cdiv_q_ui(part, part, count);
        if (next_random() % 2 && mpz_sgn(part)) {
            mpz_sub_ui(part, part, 1);
        }

        block[1] = mpz_get_ui(part);
        mpz_tdiv_q_2exp(part, part, 64);
        block[0] = mpz_get_ui(part);
        mpz_clear(part);
    }
}

static void set_part(mpz_t part, const uint64_t block[16]) {
    mpz_set_ui(part, block[0]);
    mpz_mul_2exp(part, part, 64);
    mpz_add_ui(part, part, block[1]);
}

static uint32_t draw(mpz_t part, uint32_t count) {
    static mpz_t whole;
    static int is_ready;
    if (!is_ready) {
        mpz_init(whole);
        is_ready = 1;
    }

    mpz_mul_ui(part, part, count);
    mpz_tdiv_q_2exp(whole, part, 128);
    mpz_tdiv_r_2exp(part, part, 128);
    return mpz_get_ui(whole);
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
    mpz_t part;
    mpz_init(part);
    for (long number = 0; number < count; number++) {
        uint64_t block[16];
        next_case(block, number);
        if (!judging) {
            fwrite(block, 8, 16, stdout);
            continue;
        }

        uint64_t have[16];
        if (fread(have, 8, 16, stdin) != 16) {
            break;
        }

        answered++;
        set_part(part, block);
        int bad = have[0] != draw(part, 6);
        int left = 0;
        for (int i = 2; i < 16; i++) {
            int needed = 0;
            while (needed < 32 && 1ull << needed < block[i]) {
                needed++;
            }

            if (left < needed) {
                set_part(part, block);
                left = 64;
            } else if (i == 2) {
                mpz_set_ui(part, 0);
            }

            bad += have[i] != draw(part, block[i]);
            left -= needed;
        }

        bad += have[1] != (uint64_t)left;
        if (bad && wrong++ < 5) {
            printf("wrong: case %ld with %d bad draws\n", number, bad);
        }
    }

    if (judging) {
        printf("seed %lu: %ld of %ld answered, %ld wrong\n", seed, answered, count, wrong);
        return wrong > 0 || answered != count;
    }

    return 0;
}
