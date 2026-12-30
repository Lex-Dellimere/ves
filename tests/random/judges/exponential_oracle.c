/* Judges Random::Exponential with MPFR.
   exponential_oracle cases SEED COUNT > cases      exponential_oracle judge SEED COUNT < answers
   The kernel must lie within 2^-56 of -ln(u), and each result must be the kernel's value rounded
   once. */
#include <gmp.h>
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

/* Even noise, noise with many leading zeros, noise next to 1, and both sides of every table step.
 */
static uint64_t next_case(long number) {
    uint64_t any = next_random();
    switch (number % 5) {
    case 0: return any;
    case 1: return any >> (next_random() % 64);
    case 2: return ~(any >> (next_random() % 64));
    case 3:
        return ((1ull << 63) + ((next_random() % 64) << 57) - 8 + next_random() % 16) >>
               (next_random() % 58);
    default: return number < 200 ? (uint64_t)(number / 5) : ~(uint64_t)(next_random() % 64);
    }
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
    mpfr_t exact, error, kernel;
    mpfr_inits2(200, exact, error, kernel, NULL);
    for (long number = 0; number < count; number++) {
        uint64_t noise = next_case(number);
        if (!judging) {
            uint64_t block[4] = {noise};
            fwrite(block, 8, 4, stdout);
            continue;
        }

        uint64_t have[4];
        if (fread(have, 8, 4, stdin) != 4) {
            break;
        }

        answered++;
        mpfr_set_ui_2exp(exact, noise | 1, -64, MPFR_RNDN);
        mpfr_log(exact, exact, MPFR_RNDN);
        mpfr_neg(exact, exact, MPFR_RNDN);
        mpfr_set_ui_2exp(kernel, have[0], -58, MPFR_RNDN);
        mpfr_sub(error, kernel, exact, MPFR_RNDN);
        mpfr_mul_2ui(error, error, 58, MPFR_RNDN);
        double off = mpfr_get_d(error, MPFR_RNDN);
        off = off < 0 ? -off : off;
        worst = off > worst ? off : worst;
        mpfr_set_ui_2exp(kernel, have[0] | 1, -58, MPFR_RNDN);
        float single = mpfr_get_flt(kernel, MPFR_RNDN);
        double twice = mpfr_get_d(kernel, MPFR_RNDN);
        mpfr_set_ui_2exp(kernel, have[0], -42, MPFR_RNDN);
        mpfr_rint(kernel, kernel, MPFR_RNDNA);
        uint32_t raw;
        uint64_t wide;
        memcpy(&raw, &single, 4);
        memcpy(&wide, &twice, 8);
        if (off > 4 || have[1] != raw || have[2] != wide ||
            have[3] != mpfr_get_ui(kernel, MPFR_RNDN)) {
            if (wrong++ < 5) {
                printf(
                    "wrong: noise %lx kernel %lx off %g single %lx want %x double %lx want %lx "
                    "fixed %lx\n",
                    noise, have[0], off, have[1], raw, have[2], wide, have[3]
                );
            }
        }
    }

    if (judging) {
        printf(
            "seed %lu: %ld of %ld answered, %ld wrong, greatest error %.3f * 2^-58\n", seed,
            answered, count, wrong, worst
        );
        return wrong > 0 || answered != count;
    }

    return 0;
}
