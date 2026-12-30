// The paths of tanh, as the library computes them.
#include "hyperbolic_kernel.h"
#include "less_one.h"
#include "hyperbolic.h"

static Value near_tangent(uint32_t raw, int exponent) {
    uint64_t half = fraction_of(raw) << 39;
    uint64_t shift = least_of(252 > 2 * exponent ? 252 - 2 * exponent : 0, 63);
    int64_t square = (uint64_t)((wide)half * half >> 62) >> shift;
    int64_t fourth = signed_high(square, square);
    int64_t first = tangent_slopes[0] + signed_high(square, tangent_slopes[1]);
    int64_t second = tangent_slopes[2] + signed_high(square, tangent_slopes[3]);
    int64_t third = tangent_slopes[4] + signed_high(square, tangent_slopes[5]);
    int64_t last = third + signed_high(fourth, tangent_slopes[6]);
    int64_t slope = first + signed_high(fourth, second + signed_high(fourth, last));
    int64_t size = (int64_t)half + signed_high((wide_signed)half, signed_high(square, slope));

    return (Value){ (wide_signed)size + 1, 189 - exponent };
}

// A polynomial of degree 15 around the place of the row.
static Value placed_tangent(uint32_t raw) {
    int part = raw >> 22;
    int row = part - 250;
    int base = part >> 1 < 127 ? part >> 1 : 127;
    int64_t step = (int64_t)(raw & 0x3FFFFF) - 0x200000;
    int64_t moved = step * ((int64_t)1 << 42);
    int64_t scale = 0x400000;
    int64_t square = signed_high(moved, moved);
    int64_t fourth = signed_high(square, square);
    int64_t last = place_fourteen[row] * scale + step * place_fifteen[row];
    int64_t twelfth = place_twelve[row] * scale + step * place_thirteen[row];
    int64_t tenth = place_ten[row] * scale + step * place_eleven[row];
    int64_t eighth = place_eight[row] * scale + step * place_nine[row];
    int64_t sixth = place_six[row] + signed_high(moved, place_seven[row]);
    int64_t fifth = place_four[row] + signed_high(moved, place_five[row]);
    int64_t third = place_two[row] + signed_high(moved, place_three[row]);
    int64_t first = place_zero[row] + signed_high(moved, place_one[row]);
    int64_t ending = twelfth + signed_high(square, last);
    int64_t middle = eighth + signed_high(square, tenth);
    int64_t top = middle + signed_high(fourth, ending);
    int64_t upper = signed_high(signed_high(fourth, fourth), top);
    int64_t rest = signed_high(fourth, fifth + signed_high(square, sixth));
    int64_t start = first + 2 + signed_high(square, third);

    return (Value){ (wide_signed)start + rest + upper, 189 - base };
}

Value wide_tangent(uint32_t raw) {
    int exponent = raw >> 23 & 255;
    raw &= 0x7FFFFFFF;

    if (exponent < 125) {
        return near_tangent(raw, exponent);
    }

    return placed_tangent(raw);
}
