// Draws pairs whose results mostly lie in the range of the format.
#include <math.h>

#include "random.h"
#include "random_words.h"
#include "settings.h"

static double draw_part(uint64_t *state) {
    return (double)(next_random(state) >> 11) * 0x1p-53;
}

static double draw_between(uint64_t *state, double low, double high) {
    return low + (high - low) * draw_part(state);
}

// A positive number whose exponent lies evenly between two.
static double draw_number(uint64_t *state, int low, int high) {
    int power = low + (int)(next_random(state) % (uint64_t)(high - low + 1));

    return ldexp(1 + draw_part(state), power);
}

static double draw_near_one(uint64_t *state) {
    double distance = draw_number(state, 2 - settings.format->precision, -2);

    return next_random(state) & 1 ? 1 + distance : 1 - distance;
}

// The exponent that brings the logarithm of the result between low and high.
static Pair aim_result(uint64_t *state, double base, double low, double high) {
    double rounded = number_from_bits(settings.format, bits_of_number(settings.format, base));
    double exponent = draw_between(state, low, high) / log2(rounded);

    return make_pair(rounded, isfinite(exponent) ? exponent : 1);
}

static Pair draw_any_bits(uint64_t *state) {
    uint64_t base = next_random(state);
    uint64_t exponent = next_random(state);

    if (settings.format->width == 32) {
        base >>= 32;
    }

    if (settings.format->width == 32 || settings.is_whole) {
        exponent >>= 32;
    }

    return (Pair){ base, exponent };
}

// Both numbers hold few bits, as those that people write do.
static Pair draw_short(uint64_t *state) {
    double base = (double)(1 + next_random(state) % 5000) / (double)(1 << next_random(state) % 11);
    double exponent = (double)(next_random(state) % 2000) / (double)(1 << next_random(state) % 9);

    return make_pair(base, exponent / 4 - 60);
}

Pair draw_pair(uint64_t *state) {
    const Format *format = settings.format;
    int low = format->least_exponent - format->precision - 2;
    int high = format->end_exponent + 2;
    uint64_t kind = next_random(state) % 16;
    double sign = settings.is_whole && next_random(state) & 1 ? -1 : 1;
    double base;
    Pair pair;

    switch (kind) {
        case 0:
            return draw_any_bits(state);

        case 1:
        case 2:
        case 3:
            pair = aim_result(state, draw_near_one(state), low, high);
            break;

        case 4:
            base = draw_number(state, low, high - 3);
            pair = aim_result(state, base, low, format->least_exponent + 1);
            break;

        case 5:
            pair = make_pair(draw_number(state, -10, 10), draw_number(state, low / 16, 0));
            break;

        case 6:
            return draw_short(state);

        case 7:
        case 8:
        case 9:
        case 10:
            pair = make_pair(draw_number(state, -10, 10), draw_between(state, -10, 10));
            break;

        case 11:
            pair = make_pair(draw_number(state, -3, 3), draw_between(state, -300, 300));
            break;

        default:
            pair = aim_result(state, draw_number(state, low, high - 3), low, high);
            break;
    }

    pair.base = bits_of_number(format, sign * read_base(pair));

    return pair;
}
