// The list of pairs, and the chosen pairs: from a file, at the edges and of lengths.
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#include "cases.h"
#include "float_words.h"
#include "list_lines.h"
#include "random_words.h"

PairList listed;

void add_pair(uint32_t first, uint32_t second) {
    if (listed.count == listed.space) {
        listed.space = listed.space ? 2 * listed.space : 1 << 16;
        listed.pairs = realloc(listed.pairs, listed.space * 8);
    }

    listed.pairs[listed.count++] = first | (uint64_t)second << 32;
}

void add_signed_pairs(uint32_t first, uint32_t second) {
    for (uint32_t signs = 0; signs < 4; signs++) {
        add_pair(first ^ (signs & 1) << 31, second ^ (signs >> 1) << 31);
        add_pair(second ^ (signs & 1) << 31, first ^ (signs >> 1) << 31);
    }
}

static const int powers[] = {
    0, 1, 2, 3, 12, 13, 14, 15, 16, 24, 25, 26, 40, 63, 64, 90, 99, 100, 101,
    102, 103, 111, 112, 113, 114, 115, 116, 120, 124, 125, 126, 127, 128, 129, 130, 138, 139, 140,
    141, 142, 150, 151, 152, 153, 180, 200, 230, 252, 253, 254,
};

static const uint32_t parts[] = {
    0, 1, 2, 3, 0x1ffff, 0x20000, 0x3504f3, 0x3504f4, 0x400000, 0x400001,
    0x490fdb, 0x490fda, 0x5db3d7, 0x7ffffe, 0x7fffff,
};

enum {
    POWER_COUNT = sizeof powers / sizeof *powers,
    PART_COUNT = sizeof parts / sizeof *parts,
};

static uint32_t edge_number(int index) {
    return (uint32_t)powers[index / PART_COUNT] << 23 | parts[index % PART_COUNT];
}

void add_edge_pairs(void) {
    for (int i = 0; i < POWER_COUNT * PART_COUNT; i++) {
        for (int k = 0; k <= i; k++) {
            add_signed_pairs(edge_number(i), edge_number(k));
        }
    }
}

static int take_pair(const char *line, void *unused) {
    uint32_t first;
    uint32_t second;

    if (!take_hex_word(&line, &first) || !take_hex_word(&line, &second)) {
        return 0;
    }

    add_pair(first, second);

    return 1;
}

void add_listed_file(const char *path) {
    read_list(path, take_pair, NULL);
}

// Whether the number takes more than the 24 bits of an f32 fraction.
static int is_too_long(uint64_t number) {
    return number >> 24 && number & ((1u << (number >> 25 ? 2 : 1)) - 1);
}

static void add_triangle_at_scales(uint64_t first, uint64_t second) {
    add_signed_pairs(bits_of_float((float)first), bits_of_float((float)second));
    add_pair(
        bits_of_float((float)first * 0x1p-149f),
        bits_of_float((float)second * 0x1p-149f)
    );
    add_pair(
        bits_of_float((float)first * 0x1p-140f),
        bits_of_float((float)second * 0x1p-140f)
    );
    add_pair(
        bits_of_float((float)first * 0x1p90f),
        bits_of_float((float)second * 0x1p90f)
    );
}

// The multiples of the triangle whose length lies near 2^24.
static void add_multiples(uint64_t first_side, uint64_t second_side, uint64_t length) {
    uint64_t middle = ((1u << 24) + length) / length;

    for (uint64_t factor = middle > 2 ? middle - 2 : 1; factor < middle + 3; factor++) {
        uint64_t first = first_side * factor;
        uint64_t second = second_side * factor;

        while (!(first & 1) && !(second & 1)) {
            first >>= 1;
            second >>= 1;
        }

        if (is_too_long(first) || is_too_long(second)) {
            continue;
        }

        add_triangle_at_scales(first, second);
    }
}

// Lengths that are exact or exact ties: k (m^2 - n^2, 2 m n) has the length k (m^2 + n^2).
void add_right_triangles(void) {
    for (uint32_t larger = 2; larger < 5800; larger += larger < 300 ? 1 : 7) {
        for (uint32_t smaller = 1 + (larger & 1 ? 1 : 0);
             smaller < larger;
             smaller += larger < 300 ? 2 : 34) {
            uint64_t larger_square = (uint64_t)larger * larger;
            uint64_t smaller_square = (uint64_t)smaller * smaller;
            uint64_t length = larger_square + smaller_square;

            if (length >= 1u << 25) {
                continue;
            }

            add_multiples(larger_square - smaller_square, 2ull * larger * smaller, length);
        }
    }
}

// Lengths beside a tie: y^2 = (2 k + 1) x + 1/4 + rest, where the length is x + k + 1/2.
void add_length_near_ties(void) {
    uint64_t state = 12345;

    for (int i = 0; i < 400000; i++) {
        uint32_t side = (uint32_t)(next_random(&state) & 0x7fffff) | 0x800000;
        uint64_t top = 1ull << (next_random(&state) % 23);
        uint64_t steps = next_random(&state) % top;
        long double half_past = (long double)steps + 0.5L;
        long double wanted = sqrtl(
            (2.0L * (long double)steps + 1) * side + half_past * half_past
        );
        float other = (float)wanted;

        for (int distance = -1; distance <= 1; distance++) {
            add_pair(bits_of_float((float)side), bits_of_float(other) + (uint32_t)distance);
        }
    }
}
