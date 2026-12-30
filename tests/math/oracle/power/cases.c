// The chosen pairs of oracle_power.
#include <math.h>
#include <stddef.h>

#include "cases.h"
#include "settings.h"

static double step_number(double number, int steps) {
    uint64_t word = bits_of_number(settings.format, number);

    return number_from_bits(settings.format, word + (uint64_t)(int64_t)steps);
}

// The pair and its neighbours.
static void add_with_neighbours(Pairs *pairs, double base, double exponent) {
    add_pair(pairs, make_pair(base, exponent));

    if (settings.is_whole) {
        add_pair(pairs, make_pair(-base, exponent));
        add_pair(pairs, make_pair(base, exponent + 1));
        add_pair(pairs, make_pair(-base, exponent - 1));

        return;
    }

    for (int steps = -1; steps <= 1; steps += 2) {
        add_pair(pairs, make_pair(step_number(base, steps), exponent));
        add_pair(pairs, make_pair(base, step_number(exponent, steps)));
    }
}

static const double plain_numbers[] = {
    0, 0.1, 0.25, 0.3, 0.5, 0.7, 0.75, 0.9, 0.99, 1, 1.01, 1.1, 1.25, 1.5, 2, 2.2, 2.5, 3, 4, 5, 7,
    8, 9, 10, 15, 16, 17, 25, 31, 32, 33, 64, 100, 127, 128, 255, 256, 1000, 1023, 1024, 1025, 1074,
    1075, 1076, 4097, 65535, 65536, 1e6, 1e9, 2147483647, 2147483648, 1e15,
};

enum { PLAIN_COUNT = sizeof plain_numbers / sizeof *plain_numbers, EDGE_COUNT = 22 };

static void list_edges(double *edges) {
    const Format *format = settings.format;
    double least = ldexp(1, format->least_exponent - format->precision + 1);
    double normal = ldexp(1, format->least_exponent);
    double last = ldexp(1, 1 - format->precision);
    double large = ldexp(1, format->end_exponent - 1);
    const double starts[EDGE_COUNT / 2] = {
        least, 3 * least, normal - least, normal, 1 - last / 2, 1 + last, 1 - 7 * last,
        1 + 9 * last, 1 / last, large, large + (large - large * last),
    };

    for (int i = 0; i < EDGE_COUNT / 2; i++) {
        edges[2 * i] = starts[i];
        edges[2 * i + 1] = -starts[i];
    }
}

static void add_with_signs(Pairs *pairs, double base, double exponent) {
    add_pair(pairs, make_pair(base, exponent));
    add_pair(pairs, make_pair(base, -exponent));
    add_pair(pairs, make_pair(-base, exponent));
    add_pair(pairs, make_pair(-base, -exponent));
}

void add_edges(Pairs *pairs) {
    double edges[EDGE_COUNT];
    list_edges(edges);

    for (int i = 0; i < PLAIN_COUNT; i++) {
        for (int k = 0; k < PLAIN_COUNT; k++) {
            add_with_signs(pairs, plain_numbers[i], plain_numbers[k]);
        }

        for (int k = 0; k < EDGE_COUNT; k++) {
            add_with_signs(pairs, plain_numbers[i], edges[k]);
            add_with_signs(pairs, edges[k], plain_numbers[i]);
        }
    }

    for (int i = 0; i < EDGE_COUNT; i++) {
        for (int k = 0; k < EDGE_COUNT; k++) {
            add_with_signs(pairs, edges[i], edges[k]);
        }
    }
}

// The moves a that bring n^k * 2^(a k) into the range, to its ends and beside them.
static void add_moved(Pairs *pairs, double root, int doublings, int power) {
    const Format *format = settings.format;
    int least = format->least_exponent - format->precision;
    int most = format->end_exponent / power;
    int moves[] = { 0, 1, -1, 5, least / power, least / power + 1, most - 3 };
    double exponent = ldexp(power, -doublings);

    for (size_t i = 0; i < sizeof moves / sizeof *moves; i++) {
        double base = ldexp(pow(root, ldexp(1, doublings)), moves[i] * (1 << doublings));

        if (bits_of_number(settings.format, base) != 0 && isfinite(base)) {
            add_with_neighbours(pairs, base, exponent);
        }
    }
}

// A root of 1 stands for the powers of two, which have a root of every order.
static void add_powers_of_root(Pairs *pairs, double root) {
    double room = settings.format->precision;
    int most = root == 1 ? 9 : 5;

    for (int doublings = 0; doublings <= most; doublings++) {
        if (ldexp(log2(root), doublings) > room) {
            break;
        }

        for (int power = 1; power * log2(root) < room + 3 && power <= 1100; power++) {
            if (doublings == 0 || power & 1) {
                add_moved(pairs, root, doublings, power);
            }
        }
    }
}

// Roots whose power k has one bit more than a fraction, so that it lies in the middle of two.
static void add_ties_of_power(Pairs *pairs, int power, int count) {
    double room = settings.format->precision;
    double first = exp2(room / power);
    double last = exp2((room + 1) / power);
    double step = fmax(2, 2 * floor((last - first) / (2 * count)));

    for (double root = 2 * ceil(first / 2) + 1; root < last; root += step) {
        for (int doublings = 0; doublings <= 5; doublings++) {
            if (ldexp(log2(root), doublings) <= room && (doublings == 0 || power & 1)) {
                add_moved(pairs, root, doublings, power);
            }
        }
    }
}

void add_exact_results(Pairs *pairs) {
    for (int root = 1; root <= 31; root += 2) {
        add_powers_of_root(pairs, root);
    }

    for (int power = 2; power <= 36; power++) {
        add_ties_of_power(pairs, power, power == 2 ? 400 : 100);
    }

    for (int power = -330; power <= 310; power++) {
        add_with_neighbours(pairs, 10, power);
    }

    for (int power = -1080; power <= 1030; power++) {
        add_with_neighbours(pairs, 2, power);
        add_with_neighbours(pairs, 16, power * 0.25);
        add_with_neighbours(pairs, 0.25, power * 0.5);
    }
}

static void add_limit(Pairs *pairs, double base, double limit) {
    double exponent = limit / log2(base);

    for (int steps = -4; steps <= 4; steps++) {
        double other = settings.is_whole
            ? nearbyint(exponent) + steps
            : step_number(exponent, steps);
        add_pair(pairs, make_pair(base, other));
        add_pair(pairs, make_pair(-base, other));
    }
}

void add_limits(Pairs *pairs) {
    const Format *format = settings.format;
    const double limits[] = {
        format->end_exponent,
        format->end_exponent - 1,
        format->least_exponent,
        format->least_exponent - format->precision + 1,
        format->least_exponent - format->precision,
    };

    for (size_t i = 0; i < sizeof limits / sizeof *limits; i++) {
        for (int k = 1; k < 1200; k++) {
            double part = (double)k / 128;
            add_limit(pairs, exp2(part * part * part), limits[i]);
            add_limit(pairs, exp2(-part * part * part), limits[i]);
            add_limit(pairs, 1 + ldexp(1 + fmod(part * 0.618, 1), -k % 50 - 1), limits[i]);
        }
    }
}
