// The paths of sinh and cosh, as the library computes them.
#include "hyperbolic_kernel.h"
#include "less_one.h"
#include "hyperbolic.h"

// e^x and e^-x from the coarse table, joined to sinh or cosh.
static Value far_pair(uint32_t raw, int is_sine) {
    int exponent = raw >> 23 & 255;
    uint64_t size = high(fraction_of(raw) << 40, inverse_logarithm);
    int64_t middle = (size << (exponent - 118)) ^ top_bit;
    uint64_t square = signed_high(middle, middle);
    uint64_t inner = (square >> 18) + odd_shift;
    int64_t lead = signed_high(middle, odd_lead << is_sine);
    uint64_t slope = even_slope + high(square, even_bend);
    int64_t odd = signed_high(lead, (wide_signed)high(inner, inner) + odd_base);
    uint64_t even = even_end + high(square, slope);
    uint64_t row = size >> (182 - exponent);
    uint64_t power = row >> 6;
    uint64_t up = coarse_powers[row & 63];
    uint64_t down = coarse_powers[(row & 63) ^ 63] >> least_of(2 * power + 1, 63);
    int64_t total = is_sine
        ? (int64_t)high(up - down, even) + signed_high((int64_t)((up + down) >> 1), odd)
        : (int64_t)high(up + down, even) + signed_high((int64_t)(up - down), odd);

    return (Value){ (wide_signed)total + 1, 62 - (int)power };
}

Value wide_cosine(uint32_t raw) {
    int exponent = raw >> 23 & 255;

    if (exponent >= 119) {
        return far_pair(raw, 0);
    }

    uint64_t fraction = fraction_of(raw) << 40;
    uint64_t square = high(fraction, fraction) >> least_of(252 - 2 * exponent, 63);
    uint64_t fourth = high(square, square);

    return (Value){ ((wide_signed)1 << 64) + (square >> 1) + high(fourth, twenty_fourth), 64 };
}

Value wide_sine(uint32_t raw) {
    int exponent = raw >> 23 & 255;

    if (exponent >= 122) {
        return far_pair(raw, 1);
    }

    uint64_t half = fraction_of(raw) << 39;
    uint64_t shift = least_of(252 > 2 * exponent ? 252 - 2 * exponent : 0, 63);
    uint64_t square = (uint64_t)((wide)half * half >> 62) >> shift;
    uint64_t slope = sine_slope + high(square, sine_bend + high(square, sine_end));

    return (Value){ half + high(half, high(square, slope)), 189 - exponent };
}
