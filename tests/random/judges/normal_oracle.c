/* Judges Random::Normal with MPFR.
   normal_oracle cases SEED COUNT > cases      normal_oracle judge SEED COUNT < answers
   The two kernel values must lie near the exact ones, and each result must be a kernel value
   rounded once. An error of the radius r grows as 1 / r, so the limit is 2^-52, or 2^-55 / r for a
   small r. */
#include <gmp.h>
#include <math.h>
#include <mpfr.h>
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

/* Even noise, many leading zeros or ones, and both sides of every eighth of a turn. */
static uint64_t next_case(int kind) {
    uint64_t any = next_random();
    switch (kind) {
    case 0: return any;
    case 1: return any >> (next_random() % 64);
    case 2: return ~(any >> (next_random() % 64));
    case 3: return (next_random() << 61) + next_random() % 16 - 8;
    default: return (next_random() << 61) + (any >> (3 + next_random() % 60));
    }
}

static mpfr_t kernel;

static int judged(uint64_t raw, uint64_t single, uint64_t wide, uint64_t fixed) {
    int64_t value = (int64_t)raw;
    mpfr_set_si_2exp(kernel, value, -59, MPFR_RNDN);
    mpfr_mul_2ui(kernel, kernel, 16, MPFR_RNDN);
    mpfr_rint(kernel, kernel, MPFR_RNDNA);
    long nearest = mpfr_get_si(kernel, MPFR_RNDN);
    int is_tie = (raw & 0x7FFFFFFFFFFull) == 0x40000000000ull;
    if ((int32_t)(uint32_t)fixed != nearest && !is_tie) {
        return 0;
    }

    uint64_t size = value < 0 ? -(uint64_t)value : (uint64_t)value;
    mpfr_set_ui_2exp(kernel, size | 1, -59, MPFR_RNDN);
    float narrow = mpfr_get_flt(kernel, MPFR_RNDN);
    double full = mpfr_get_d(kernel, MPFR_RNDN);
    uint32_t have_narrow;
    uint64_t have_full;
    memcpy(&have_narrow, &narrow, 4);
    memcpy(&have_full, &full, 8);
    int signs = size == 0 || ((single >> 31) == (raw >> 63) && (wide >> 63) == (raw >> 63));
    return signs && have_narrow == (single & 0x7FFFFFFF) &&
           have_full == (wide & 0x7FFFFFFFFFFFFFFFull);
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
    double worst = 0;
    double worst_small = 0;
    mpfr_t radius, angle, sine, cosine;
    mpfr_inits2(200, radius, angle, sine, cosine, kernel, NULL);
    for (long number = 0; number < count; number++) {
        uint64_t noise = next_case(number % 3);
        uint64_t turn = next_case(number / 3 % 5);
        if (!judging) {
            uint64_t block[8] = {noise, turn};
            fwrite(block, 8, 8, stdout);
            continue;
        }

        uint64_t have[8];
        if (fread(have, 8, 8, stdin) != 8) {
            break;
        }

        answered++;
        mpfr_set_ui_2exp(radius, noise | 1, -64, MPFR_RNDN);
        mpfr_log(radius, radius, MPFR_RNDN);
        mpfr_mul_si(radius, radius, -2, MPFR_RNDN);
        mpfr_sqrt(radius, radius, MPFR_RNDN);
        mpfr_const_pi(angle, MPFR_RNDN);
        mpfr_mul_ui(angle, angle, 2, MPFR_RNDN);
        mpfr_set_ui_2exp(sine, turn, -64, MPFR_RNDN);
        mpfr_set_ui_2exp(cosine, 1, -65, MPFR_RNDN);
        mpfr_add(sine, sine, cosine, MPFR_RNDN);
        mpfr_mul(angle, angle, sine, MPFR_RNDN);
        mpfr_sin_cos(sine, cosine, angle, MPFR_RNDN);
        mpfr_mul(cosine, cosine, radius, MPFR_RNDN);
        mpfr_mul(sine, sine, radius, MPFR_RNDN);
        double off = 0;
        for (int side = 0; side < 2; side++) {
            mpfr_set_si_2exp(kernel, (int64_t)have[side], -59, MPFR_RNDN);
            mpfr_sub(kernel, kernel, side ? sine : cosine, MPFR_RNDN);
            double now = fabs(mpfr_get_d(kernel, MPFR_RNDN));
            off = now > off ? now : off;
        }

        double r = mpfr_get_d(radius, MPFR_RNDN);
        if (r >= 0.0625) {
            worst = off > worst ? off : worst;
        } else {
            worst_small = off * r > worst_small ? off * r : worst_small;
        }

        int is_near = off <= (r >= 0.0625 ? 0x1p-52 : 0x1p-55 / r);
        if (!is_near || !judged(have[0], have[2] & 0xFFFFFFFF, have[3], have[5] & 0xFFFFFFFF) ||
            !judged(have[1], have[2] >> 32, have[4], have[5] >> 32)) {
            if (wrong++ < 5) {
                printf(
                    "wrong: noise %lx turn %lx off %g r %g near %d\n", noise, turn, off, r, is_near
                );
            }
        }
    }

    if (judging) {
        printf(
            "seed %lu: %ld of %ld answered, %ld wrong, greatest error 2^%.2f, times r below 1/16 "
            "2^%.2f\n",
            seed, answered, count, wrong, log2(worst), log2(worst_small)
        );
        return wrong > 0 || answered != count;
    }

    return 0;
}
