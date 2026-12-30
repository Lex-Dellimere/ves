// The stated errors of the functions of Math::Exact.
#include "exact/exact.h"

const Stated stated_errors[] = {
    { 200, "multiply", -999, -128 },
    { 201, "divide_by", -999, -128 },
    { 202, "subtract", -999, -999 },
    { 203, "divide", -124, -126 },
    { 204, "square_root", -123, -126 },
    { 205, "exponential_two", -121, -126 },
    { 206, "exponential", -116, -126 },
    { 207, "logarithm", -999, -119 },
    { 208, "logarithm_two", -999, -120 },
    { 209, "sine_of_turn", -999, -121 },
    { 210, "cosine_of_turn", -999, -121 },
    { 211, "sine", -999, -117 },
    { 212, "cosine", -999, -117 },
    { 213, "arc_tangent", -999, -120 },
    { 214, "pi", -999, -124 },
    { 215, "logarithm_of_two", -999, -124 },
};

const size_t stated_count = sizeof stated_errors / sizeof *stated_errors;
