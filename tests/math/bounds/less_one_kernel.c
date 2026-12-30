// The paths of the functions less one, as the library computes them.
#include "less_one_kernel.h"
#include "less_one.h"

static Value power_far(uint32_t raw, uint64_t size, int exponent) {
    int64_t flip = -(int64_t)(raw >> 31);
    uint64_t below = flip;
    uint64_t rest = (size ^ below) << (exponent - 118);
    uint64_t square = high(rest, rest);
    uint64_t first = (square >> 17) + first_end + high(rest, first_slope);
    uint64_t lead = high(rest, lead_scale);
    uint64_t second = (square >> 18) + second_end - high(rest, second_slope);
    uint64_t bend = high(first, second);
    uint64_t row = size >> (182 - exponent);
    uint64_t power = row >> 6;
    uint64_t near_power = least_of(power, 62);
    uint64_t down = (near_power + 1) & below;
    uint64_t above = ~below;
    int64_t coarse = (int64_t)(coarse_powers[(row ^ below) & 63] >> down) ^ flip;
    int64_t gain = signed_high(signed_high(coarse, lead), bend);
    int64_t start = coarse + ((less_one ^ flip) >> (near_power & above)) + 2;

    return (Value){ start + gain, 62 - (int)(power & above) };
}

static Value power_near(uint32_t raw, uint64_t size, int exponent) {
    int64_t flip = -(int64_t)(raw >> 31);
    int64_t turned = (int64_t)size ^ flip;
    uint64_t shift = least_of(exponent < 119 ? 119 - exponent : 0, 63);
    uint64_t place = (uint64_t)(turned >> shift) + top_bit;
    uint64_t square = high(place, place);
    uint64_t end = slopes[0] + high(place, slopes[1]);
    uint64_t middle = slopes[2] + high(place, slopes[3]);
    uint64_t top = slopes[4] + high(place, slopes[5]);
    uint64_t slope = end + high(square, middle + high(square, top));

    return (Value){ high(size, slope), 188 - exponent };
}

static Value power_less_one(uint32_t raw, uint64_t size, int exponent) {
    return exponent >= 120 ? power_far(raw, size, exponent) : power_near(raw, size, exponent);
}

Value natural_less_one(uint32_t raw) {
    return power_less_one(
        raw,
        high(fraction_of(raw) << 40, inverse_logarithm),
        raw >> 23 & 255
    );
}

Value base_two_less_one(uint32_t raw) {
    return power_less_one(raw, fraction_of(raw) << 39, (raw >> 23 & 255) - 1);
}

Value base_ten_less_one(uint32_t raw) {
    return power_less_one(
        raw,
        high(fraction_of(raw) << 40, ten_in_twos),
        (raw >> 23 & 255) + 1
    );
}
