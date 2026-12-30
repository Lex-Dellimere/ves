// The table of the f32 functions of one argument.
#define _GNU_SOURCE
#define __STDC_WANT_IEC_60559_FUNCS_EXT_C23__ 1
#include <gmp.h>
#include <math.h>
#include <mpfr.h>
#include <stdio.h>
#include <string.h>

#include "functions.h"

static int exact_inverse_root(mpfr_t result, const mpfr_t input, mpfr_rnd_t mode) {
    return mpfr_rec_sqrt(result, input, mode);
}

static long double fast_inverse_root(long double input) {
    return 1 / sqrtl(input);
}

static const Function32 functions[] = {
    { "square_root", sqrtl, mpfr_sqrt, 0, INFINITY },
    { "inverse_square_root", fast_inverse_root, exact_inverse_root, 0x1p-149f, INFINITY },
    { "cube_root", cbrtl, mpfr_cbrt, -INFINITY, INFINITY },
    { "exponential", expl, mpfr_exp, -INFINITY, 0x1.62e42ep+6f },
    { "exponential_two", exp2l, mpfr_exp2, -INFINITY, 0x1.fffffep+6f },
    { "exponential_ten", exp10l, mpfr_exp10, -INFINITY, 0x1.344134p+5f },
    { "exponential_less_one", expm1l, mpfr_expm1, -INFINITY, 0x1.62e42ep+6f },
    { "exponential_two_less_one", exp2m1l, mpfr_exp2m1, -INFINITY, 0x1.fffffep+6f },
    { "exponential_ten_less_one", exp10m1l, mpfr_exp10m1, -INFINITY, 0x1.344134p+5f },
    { "arc_hyperbolic_sine", asinhl, mpfr_asinh, -INFINITY, INFINITY },
    { "arc_hyperbolic_cosine", acoshl, mpfr_acosh, 1, INFINITY },
    { "arc_hyperbolic_tangent", atanhl, mpfr_atanh, -0x1.fffffep-1f, 0x1.fffffep-1f },
    { "logarithm", logl, mpfr_log, 0x1p-149f, INFINITY },
    { "logarithm_two", log2l, mpfr_log2, 0x1p-149f, INFINITY },
    { "logarithm_ten", log10l, mpfr_log10, 0x1p-149f, INFINITY },
    { "logarithm_plus_one", log1pl, mpfr_log1p, -0x1.fffffep-1f, INFINITY },
    { "sine", sinl, mpfr_sin, -INFINITY, INFINITY },
    { "cosine", cosl, mpfr_cos, -INFINITY, INFINITY },
    { "tangent", tanl, mpfr_tan, -INFINITY, INFINITY },
    { "sine_of_half_turns", sinpil, mpfr_sinpi, -INFINITY, INFINITY },
    { "cosine_of_half_turns", cospil, mpfr_cospi, -INFINITY, INFINITY },
    { "tangent_of_half_turns", tanpil, mpfr_tanpi, -INFINITY, INFINITY },
    { "arc_sine", asinl, mpfr_asin, -1, 1 },
    { "arc_cosine", acosl, mpfr_acos, -1, 1 },
    { "arc_tangent", atanl, mpfr_atan, -INFINITY, INFINITY },
    { "hyperbolic_sine", sinhl, mpfr_sinh, -0x1.65a9f8p+6f, 0x1.65a9f8p+6f },
    { "hyperbolic_cosine", coshl, mpfr_cosh, -0x1.65a9f8p+6f, 0x1.65a9f8p+6f },
    { "hyperbolic_tangent", tanhl, mpfr_tanh, -INFINITY, INFINITY },
    { "error_function", erfl, mpfr_erf, -INFINITY, INFINITY },
    { "one_minus_error", erfcl, mpfr_erfc, -INFINITY, INFINITY },
};

const Function32 *find_function32(const char *name) {
    const Function32 *found = NULL;

    for (size_t i = 0; i < sizeof functions / sizeof *functions; i++) {
        if (!strcmp(functions[i].name, name)) {
            found = &functions[i];
        }
    }

    return found;
}

void print_function_names32(void) {
    for (size_t i = 0; i < sizeof functions / sizeof *functions; i++) {
        puts(functions[i].name);
    }
}
