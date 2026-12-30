// Measures the error of the wide value before rounding, for each path of the functions less one and
// the hyperbolic functions. MPFR gives the true value. Usage: less_one_and_hyperbolic COUNT [SEED]
#include <stdio.h>
#include <stdlib.h>
#include <sys/random.h>

#include "hyperbolic_kernel.h"
#include "less_one_kernel.h"
#include "measure_path.h"
#include "true_functions.h"

static const Path paths[] = {
    { "e^x - 1, |x| from 2^-7", natural_less_one, mpfr_expm1, 0x3C000000, 0x42B17217, 1 },
    { "e^x - 1, |x| below 2^-7", natural_less_one, mpfr_expm1, 0x00800000, 0x3BFFFFFF, 1 },
    { "2^x - 1, |x| from 2^-6", base_two_less_one, exact_two_less_one, 0x3C800000, 0x42FFFFFF, 1 },
    { "2^x - 1, |x| below 2^-6", base_two_less_one, exact_two_less_one, 0x01000000, 0x3C7FFFFF, 1 },
    { "10^x - 1, |x| from 2^-8", base_ten_less_one, exact_ten_less_one, 0x3B800000, 0x421A209A, 1 },
    { "10^x - 1, |x| below 2^-8", base_ten_less_one, exact_ten_less_one, 0x01000000,
        0x3B7FFFFF, 1 },
    { "sinh, |x| from 2^-5", wide_sine, mpfr_sinh, 0x3D000000, 0x42B2D4FC, 0 },
    { "sinh, |x| below 2^-5", wide_sine, mpfr_sinh, 0x00800000, 0x3CFFFFFF, 0 },
    { "cosh, |x| from 2^-8", wide_cosine, mpfr_cosh, 0x3B800000, 0x42B2D4FC, 0 },
    { "cosh, |x| below 2^-8", wide_cosine, mpfr_cosh, 0x00800000, 0x3B7FFFFF, 0 },
    { "tanh, |x| from 1/4 to 8", wide_tangent, mpfr_tanh, 0x3E800000, 0x40FFFFFF, 0 },
    { "tanh, |x| below 1/4", wide_tangent, mpfr_tanh, 0x00800000, 0x3E7FFFFF, 0 },
};

int main(int argument_count, char **arguments) {
    long count = argument_count > 1 ? atol(arguments[1]) : 100000;
    uint64_t state = 0;

    if (argument_count > 2) {
        state = strtoull(arguments[2], 0, 10);
    } else if (getrandom(&state, sizeof state, 0) != sizeof state) {
        return 2;
    }

    printf("%ld inputs for each path, seed %lu\n", count, state);

    for (size_t i = 0; i < sizeof paths / sizeof *paths; i++) {
        measure_path(&paths[i], count, &state);
    }

    return 0;
}
