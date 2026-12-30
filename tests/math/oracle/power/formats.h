// What f32 and f64 differ in, for a judge that takes both as the bits of a 64 bit word.
#pragma once

#include <stdint.h>

typedef struct {
    int width;
    // The bits of a fraction with its leading one.
    int precision;
    // The least exponent of a normal number, and the one that is too large, as in 1.5 * 2^exponent.
    int least_exponent;
    int end_exponent;
} Format;

// NULL when the width is not 32 or 64.
const Format *find_format(int width);

// The bits of the nearest number of the format, which stops at the largest one.
uint64_t bits_of_number(const Format *format, double number);
double number_from_bits(const Format *format, uint64_t word);

// How many numbers of the format lie between two of them, with one of the two counted.
uint64_t count_places(const Format *format, uint64_t left, uint64_t right);
