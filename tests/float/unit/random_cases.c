// random_cases STYLE COUNT SEED BYTES FILE: writes pairs of random words for the float tests.
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
    int fraction_bits;
    uint64_t largest_field;
    uint64_t sign;
    uint64_t all_bits;
} Format;

typedef struct {
    uint64_t one;
    uint64_t two;
} Pair;

static const Format single_format = {23, 0xFF, 0x80000000u, 0xFFFFFFFFu};
static const Format double_format = {52, 0x7FF, 0x8000000000000000u, UINT64_MAX};

static uint64_t state;

static uint64_t next_random(void) {
    state += 0x9E3779B97F4A7C15u;
    uint64_t mixed = state;
    mixed = (mixed ^ (mixed >> 30)) * 0xBF58476D1CE4E5B9u;
    mixed = (mixed ^ (mixed >> 27)) * 0x94D049BB133111EBu;

    return mixed ^ (mixed >> 31);
}

// A fraction with few ones, with few zeros, close to that of the other float, or any at all.
static uint64_t choose_fraction(
    uint64_t fraction,
    uint64_t other,
    uint64_t kind,
    uint64_t mask
) {
    switch (kind & 7) {
        case 0:
            fraction &= next_random();
            fraction &= next_random();

            return fraction & next_random();

        case 1:
            fraction |= next_random() & mask;

            return fraction | (next_random() & mask);

        case 2:
            return (other & mask) ^ ((kind >> 8) & 3);

        default:
            return fraction;
    }
}

static int64_t choose_distance(uint64_t kind) {
    int64_t distance = (int64_t)(next_random() % 9) - 4;

    if ((kind & 0x70) == 0) {
        distance = (int64_t)(next_random() % 131) - 65;
    }

    return distance;
}

static uint64_t move_field(uint64_t field, int64_t distance, uint64_t largest_field) {
    int64_t moved = (int64_t)field + distance;

    if (moved < 0) {
        return 0;
    }

    return moved >= (int64_t)largest_field ? largest_field - 1 : (uint64_t)moved;
}

static uint64_t choose_near(uint64_t other, const Format *format) {
    uint64_t mask = (1ull << format->fraction_bits) - 1;
    uint64_t fraction = next_random() & mask;
    uint64_t kind = next_random();
    fraction = choose_fraction(fraction, other, kind, mask);
    int64_t distance = choose_distance(kind);

    uint64_t field = (other >> format->fraction_bits) & format->largest_field;
    uint64_t moved = move_field(field, distance, format->largest_field);
    uint64_t sign = (kind & 0x80) != 0 ? format->sign : 0;

    return sign | (moved << format->fraction_bits) | fraction;
}

// A whole number of any length, half of them below zero.
static uint64_t choose_whole(Pair pair) {
    uint64_t size = pair.one >> (pair.two & 63);
    bool is_negative = (pair.two & 64) != 0;

    return is_negative ? 0 - size : size;
}

static Pair choose_pair(char style, const Format *format) {
    Pair pair = {next_random(), 0};
    pair.two = next_random();

    switch (style) {
        case 'w':
            pair.one = choose_whole(pair);
            break;

        case 'h':
            pair.one = (pair.one & 0xFFFFFFFFu) >> (pair.two & 31);
            break;

        case 'g':
            pair.one = (uint64_t)(int64_t)((int32_t)pair.one >> (pair.two & 31));
            break;

        case 'n':
            pair.one &= format->all_bits;
            pair.two = choose_near(pair.one, format);
            break;

        default:
            pair.one &= format->all_bits;
            pair.two &= format->all_bits;
            break;
    }

    return pair;
}

int main(int count, char **words) {
    if (count != 6) {
        fprintf(stderr, "random_cases STYLE COUNT SEED BYTES FILE\n");

        return 2;
    }

    char style = words[1][0];
    long pairs = atol(words[2]);
    state = strtoull(words[3], NULL, 10);
    const Format *format = atoi(words[4]) == 4 ? &single_format : &double_format;

    FILE *cases = fopen(words[5], "wb");

    if (cases == NULL) {
        fprintf(stderr, "%s can't be written\n", words[5]);

        return 2;
    }

    for (long i = 0; i < pairs; i++) {
        Pair pair = choose_pair(style, format);
        fwrite(&pair, sizeof(pair), 1, cases);
    }

    return fclose(cases) == 0 ? 0 : 2;
}
