// The table of the f64 functions.
#include <math.h>
#include <string.h>

#include "functions.h"

static const Function64 functions[] = {
    { "square_root", mpfr_sqrt, 0, INFINITY, 0, 1000 },
    { "inverse_square_root", mpfr_rec_sqrt, 0x1p-1074, INFINITY, 0, 1000 },
    { "cube_root", mpfr_cbrt, -INFINITY, INFINITY, -1000, 1000 },
    { "exponential", mpfr_exp, -INFINITY, 0x1.62e42fefa39efp+9, -746, 709.78 },
    { "exponential_two", mpfr_exp2, -INFINITY, 0x1.fffffffffffffp+9, -1076, 1023.9 },
    { "exponential_ten", mpfr_exp10, -INFINITY, 0x1.34413509f79fep+8, -324, 308.2 },
    { "exponential_less_one", mpfr_expm1, -INFINITY, 0x1.62e42fefa39efp+9, -40, 709 },
    { "logarithm", mpfr_log, 0x1p-1074, INFINITY, 0, 1000 },
    { "logarithm_two", mpfr_log2, 0x1p-1074, INFINITY, 0, 1000 },
    { "logarithm_ten", mpfr_log10, 0x1p-1074, INFINITY, 0, 1000 },
    { "logarithm_plus_one", mpfr_log1p, -0x1.fffffffffffffp-1, INFINITY, -1, 10 },
    { "sine", mpfr_sin, -INFINITY, INFINITY, -10, 10 },
    { "cosine", mpfr_cos, -INFINITY, INFINITY, -10, 10 },
    { "tangent", mpfr_tan, -INFINITY, INFINITY, -10, 10 },
    { "sine_of_half_turns", mpfr_sinpi, -INFINITY, INFINITY, -4, 4 },
    { "cosine_of_half_turns", mpfr_cospi, -INFINITY, INFINITY, -4, 4 },
    { "arc_sine", mpfr_asin, -1, 1, -1, 1 },
    { "arc_cosine", mpfr_acos, -1, 1, -1, 1 },
    { "arc_tangent", mpfr_atan, -INFINITY, INFINITY, -20, 20 },
    { "hyperbolic_sine", mpfr_sinh, -710.4, 710.4, -30, 30 },
    { "hyperbolic_cosine", mpfr_cosh, -710.4, 710.4, -30, 30 },
    { "hyperbolic_tangent", mpfr_tanh, -INFINITY, INFINITY, -20, 20 },
    { "error_function", mpfr_erf, -INFINITY, INFINITY, -6, 6 },
};

const Function64 *find_function64(const char *name) {
    const Function64 *found = NULL;

    for (size_t i = 0; i < sizeof functions / sizeof *functions; i++) {
        if (!strcmp(functions[i].name, name)) {
            found = &functions[i];
        }
    }

    return found;
}
