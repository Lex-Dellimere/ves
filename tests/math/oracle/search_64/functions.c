// The functions that hard64 searches, and how close their exact results lie to a tie.
#include <math.h>
#include <pthread.h>
#include <stdio.h>
#include <string.h>

#include "functions.h"
#include "random_words.h"

static const HardFunction functions[] = {
    { "exponential", mpfr_exp, -745, 709.7 },
    { "exponential_two", mpfr_exp2, -1022, 1023.9 },
    { "exponential_ten", mpfr_exp10, -307, 308.2 },
    { "exponential_less_one", mpfr_expm1, -37, 709 },
    { "logarithm", mpfr_log, 0x1p-1022, 0x1p1023 },
    { "logarithm_two", mpfr_log2, 0x1p-1022, 0x1p1023 },
    { "logarithm_ten", mpfr_log10, 0x1p-1022, 0x1p1023 },
    { "logarithm_plus_one", mpfr_log1p, -0.999, 0x1p1023 },
    { "sine", mpfr_sin, -1e9, 1e9 },
    { "cosine", mpfr_cos, -1e9, 1e9 },
    { "tangent", mpfr_tan, -1e9, 1e9 },
    { "sine_of_half_turns", mpfr_sinpi, -1e9, 1e9 },
    { "cosine_of_half_turns", mpfr_cospi, -1e9, 1e9 },
    { "arc_sine", mpfr_asin, -1, 1 },
    { "arc_cosine", mpfr_acos, -1, 1 },
    { "arc_tangent", mpfr_atan, -1e17, 1e17 },
    { "hyperbolic_sine", mpfr_sinh, -710, 710 },
    { "hyperbolic_cosine", mpfr_cosh, -710, 710 },
    { "hyperbolic_tangent", mpfr_tanh, -19, 19 },
    { "cube_root", mpfr_cbrt, -0x1p1023, 0x1p1023 },
    { "error_function", mpfr_erf, -5.9, 5.9 },
    { "power", NULL, 0x1p-30, 0x1p30, BASE_MOVES },
    { "power_whole", NULL, 0x1p-20, 0x1p20, BASE_MOVES_WHOLE },
    { "power_exponent", NULL, -16, 16, EXPONENT_MOVES },
};

const HardFunction *find_hard_function(const char *name) {
    const HardFunction *found = NULL;

    for (size_t i = 0; i < sizeof functions / sizeof *functions; i++) {
        if (!strcmp(functions[i].name, name)) {
            found = &functions[i];
        }
    }

    return found;
}

static _Thread_local double partner;

static double draw_part(uint64_t *seed) {
    return (double)(next_random(seed) >> 11) * 0x1p-53;
}

void draw_partner(uint64_t *seed) {
    switch (settings.chosen->kind) {
        case BASE_MOVES:
            partner = 32 * draw_part(seed) - 16;
            break;

        case BASE_MOVES_WHOLE:
            partner = (double)(next_random(seed) % 25) - 12;
            partner += partner >= 0 ? 2 : 0;
            break;

        case EXPONENT_MOVES:
            partner = exp2(60 * draw_part(seed) - 30);
            break;

        default:
            break;
    }
}

void find_result(mpfr_t result, mpfr_t input) {
    if (settings.chosen->kind == NO_POWER) {
        settings.chosen->exact(result, input, MPFR_RNDN);

        return;
    }

    mpfr_t other;
    mpfr_init2(other, 53);
    mpfr_set_d(other, partner, MPFR_RNDN);

    if (settings.chosen->kind == EXPONENT_MOVES) {
        mpfr_pow(result, other, input, MPFR_RNDN);
    } else {
        mpfr_pow(result, input, other, MPFR_RNDN);
    }

    mpfr_clear(other);
}

static void print_input(double number) {
    if (settings.chosen->kind == NO_POWER) {
        printf("%a", number);
    } else if (settings.chosen->kind == EXPONENT_MOVES) {
        printf("%a %a", partner, number);
    } else {
        printf("%a %a", number, partner);
    }
}

static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static uint64_t found;

wide place_of(mpfr_t result, mpfr_t input, double number, long scale) {
    mpfr_set_d(input, number, MPFR_RNDN);
    find_result(result, input);
    mpfr_mul_2si(result, result, 53 - scale, MPFR_RNDN);
    mpfr_add_d(result, result, 0.5, MPFR_RNDN);
    mpfr_frac(result, result, MPFR_RNDN);

    if (mpfr_sgn(result) < 0) {
        mpfr_add_ui(result, result, 1, MPFR_RNDN);
    }

    wide fraction = 0;

    for (int i = 0; i < 4; i++) {
        mpfr_mul_2ui(result, result, 32, MPFR_RNDN);
        unsigned long part = mpfr_get_ui(result, MPFR_RNDZ);
        fraction = fraction << 32 | (uint32_t)part;
        mpfr_frac(result, result, MPFR_RNDZ);
    }

    return fraction;
}

static int count_leading_zeros(wide side) {
    int zeros = 0;

    while (zeros < 127 && !(side >> (127 - zeros) & 1)) {
        zeros++;
    }

    return zeros;
}

void report_input(mpfr_t result, mpfr_t input, double number) {
    mpfr_set_d(input, number, MPFR_RNDN);
    find_result(result, input);
    long scale = mpfr_get_exp(result);
    wide fraction = place_of(result, input, number, scale);
    wide side = fraction >> 127 ? ~fraction : fraction;
    int near = count_leading_zeros(side);

    // The leading zeros count one more than the equal bits that the line names.
    if (near - 1 < settings.least) {
        return;
    }

    pthread_mutex_lock(&lock);
    print_input(number);
    printf(" # %d equal bits\n", near - 1);
    found++;
    pthread_mutex_unlock(&lock);
}

uint64_t count_found(void) {
    return found;
}
