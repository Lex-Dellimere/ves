// Whole blocks of f64 values through glibc's vector functions, which err by a few units at most.
#include <math.h>
#include <stddef.h>
#include <string.h>

#include "quick.h"

#define QUICK(name, call)                        \
    static void quick_##name(                    \
        const double *restrict input,            \
        double *restrict output,                 \
        size_t count                             \
    ) {                                          \
        for (size_t i = 0; i < count; i++) {     \
            output[i] = call;                    \
        }                                        \
    }

QUICK(square_root, sqrt(input[i]))
QUICK(cube_root, cbrt(input[i]))
QUICK(exponential, exp(input[i]))
QUICK(exponential_two, exp2(input[i]))
QUICK(exponential_less_one, expm1(input[i]))
QUICK(logarithm, log(input[i]))
QUICK(logarithm_two, log2(input[i]))
QUICK(logarithm_ten, log10(input[i]))
QUICK(logarithm_plus_one, log1p(input[i]))
QUICK(sine, sin(input[i]))
QUICK(cosine, cos(input[i]))
QUICK(tangent, tan(input[i]))
QUICK(arc_sine, asin(input[i]))
QUICK(arc_cosine, acos(input[i]))
QUICK(arc_tangent, atan(input[i]))
QUICK(hyperbolic_sine, sinh(input[i]))
QUICK(hyperbolic_cosine, cosh(input[i]))
QUICK(hyperbolic_tangent, tanh(input[i]))
QUICK(arc_hyperbolic_sine, asinh(input[i]))
QUICK(arc_hyperbolic_cosine, acosh(input[i]))
QUICK(arc_hyperbolic_tangent, atanh(input[i]))
QUICK(error_function, erf(input[i]))
QUICK(one_minus_error, erfc(input[i]))
QUICK(inverse_square_root, 1 / sqrt(input[i]))

static double pi = 3.14159265358979323846;

// The parts of a half turn are exact, because an f32 leaves room in an f64.
static void quick_sine_of_half_turns(
    const double *restrict input,
    double *restrict output,
    size_t count
) {
    double half_turn = pi;

    for (size_t i = 0; i < count; i++) {
        double turned = input[i] - 2 * rint(input[i] * 0.5);
        double size = fabs(turned);
        double folded = size > 0.5 ? 1 - size : size;
        output[i] = copysign(sin(half_turn * folded), turned);
    }
}

static void quick_cosine_of_half_turns(
    const double *restrict input,
    double *restrict output,
    size_t count
) {
    double half_turn = pi;

    for (size_t i = 0; i < count; i++) {
        double size = fabs(input[i] - 2 * rint(input[i] * 0.5));
        output[i] = sin(half_turn * (0.5 - size));
    }
}

static void quick_tangent_of_half_turns(
    const double *restrict input,
    double *restrict output,
    size_t count
) {
    double half_turn = pi;

    for (size_t i = 0; i < count; i++) {
        double turned = input[i] - rint(input[i]);
        double size = fabs(turned);
        double folded = size > 0.25 ? 0.5 - size : size;
        double slope = tan(half_turn * folded);
        output[i] = copysign(size > 0.25 ? 1 / slope : slope, turned);
    }
}

typedef struct {
    const char *name;
    quick_function run;
} QuickEntry;

static const QuickEntry entries[] = {
    { "square_root", quick_square_root },
    { "cube_root", quick_cube_root },
    { "exponential", quick_exponential },
    { "exponential_two", quick_exponential_two },
    { "exponential_less_one", quick_exponential_less_one },
    { "logarithm", quick_logarithm },
    { "logarithm_two", quick_logarithm_two },
    { "logarithm_ten", quick_logarithm_ten },
    { "logarithm_plus_one", quick_logarithm_plus_one },
    { "sine", quick_sine },
    { "cosine", quick_cosine },
    { "tangent", quick_tangent },
    { "arc_sine", quick_arc_sine },
    { "arc_cosine", quick_arc_cosine },
    { "arc_tangent", quick_arc_tangent },
    { "hyperbolic_sine", quick_hyperbolic_sine },
    { "hyperbolic_cosine", quick_hyperbolic_cosine },
    { "hyperbolic_tangent", quick_hyperbolic_tangent },
    { "arc_hyperbolic_sine", quick_arc_hyperbolic_sine },
    { "arc_hyperbolic_cosine", quick_arc_hyperbolic_cosine },
    { "one_minus_error", quick_one_minus_error },
    { "inverse_square_root", quick_inverse_square_root },
    { "sine_of_half_turns", quick_sine_of_half_turns },
    { "cosine_of_half_turns", quick_cosine_of_half_turns },
    { "tangent_of_half_turns", quick_tangent_of_half_turns },
    { "arc_hyperbolic_tangent", quick_arc_hyperbolic_tangent },
    { "error_function", quick_error_function },
};

quick_function quick_of(const char *name) {
    for (size_t i = 0; i < sizeof entries / sizeof *entries; i++) {
        if (!strcmp(entries[i].name, name)) {
            return entries[i].run;
        }
    }

    return NULL;
}
