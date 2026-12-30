// Pairs whose angle lies beside a tie, and quotients among the subnormal numbers.
#include <math.h>

#include "float_words.h"
#include "cases.h"
#include "random_words.h"

typedef struct {
    long double top;
    long double bottom;
} Fraction;

// The fraction between two convergents that still has both parts below 2^24.
static void add_last_fraction(Fraction before, Fraction last, long double whole) {
    long double most = 1e30L;

    if (last.top > 0) {
        most = floorl((0x1p24L - 1 - before.top) / last.top);
    }

    if (last.bottom > 0) {
        most = fminl(most, floorl((0x1p24L - 1 - before.bottom) / last.bottom));
    }

    if (most >= 1 && most < whole) {
        add_pair(
            bits_of_float((float)(most * last.top + before.top)),
            bits_of_float((float)(most * last.bottom + before.bottom))
        );
    }
}

// The last convergent of the continued fraction of slope with both parts below 2^24.
static Fraction find_best_fraction(long double slope) {
    long double rest = slope;
    Fraction before = { 0, 1 };
    Fraction last = { 1, 0 };

    for (int step = 0; step < 60; step++) {
        long double whole = floorl(rest);
        Fraction next = { whole * last.top + before.top, whole * last.bottom + before.bottom };

        if (next.top >= 0x1p24L || next.bottom >= 0x1p24L) {
            add_last_fraction(before, last, whole);
            break;
        }

        before = last;
        last = next;

        if (rest == whole) {
            break;
        }

        rest = 1 / (rest - whole);
    }

    return last;
}

static void add_turned_pairs(Fraction fraction) {
    float top = (float)fraction.top;
    float bottom = (float)fraction.bottom;
    add_pair(bits_of_float(top), bits_of_float(bottom));
    add_pair(bits_of_float(-top), bits_of_float(bottom));
    add_pair(bits_of_float(top), bits_of_float(-bottom));
    add_pair(bits_of_float(bottom), bits_of_float(top));
    add_pair(bits_of_float(bottom), bits_of_float(-top));
}

// Quotients beside the tangent of a tie, from the best fractions of its continued fraction.
void add_angle_near_ties(int amount) {
    uint64_t state = 54321;

    for (int i = 0; i < amount; i++) {
        uint64_t word = next_random(&state);
        int exponent = (int)(word % 27) - 25;
        long double tie = ldexpl(
            (long double)((word >> 32 & 0x7fffff) | 0x800000) + 0.5L,
            exponent - 23
        );

        if (tie > 1.5707963L) {
            continue;
        }

        Fraction best = find_best_fraction(tanl(tie));

        if (best.top > 0 && best.bottom > 0) {
            add_turned_pairs(best);
        }
    }
}

// Quotients that are ties among the numbers below 2^-126, and their neighbours.
void add_small_quotients(void) {
    uint64_t state = 999;

    for (int i = 0; i < 400000; i++) {
        uint64_t word = next_random(&state);
        uint32_t odd = (uint32_t)(word & ((2u << (word >> 40 & 15)) - 1)) | 1;
        int exponent = (int)(word >> 48 & 63);
        float top = ldexpf((float)odd, exponent - 149);
        float bottom = ldexpf(1, exponent + 1);

        for (int distance = -1; distance <= 1; distance++) {
            add_pair(bits_of_float(top), bits_of_float(bottom) + (uint32_t)distance);
            add_pair(bits_of_float(-top) + (uint32_t)distance, bits_of_float(bottom));
        }

        uint32_t factor = (uint32_t)(word >> 20 & 0xff) | 1;
        add_pair(
            bits_of_float(ldexpf((float)odd * (float)factor, exponent - 149)),
            bits_of_float(ldexpf((float)factor, exponent + 1))
        );
    }
}
