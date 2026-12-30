// Numbers of both formats as bits.
#include <float.h>
#include <math.h>
#include <stddef.h>

#include "double_words.h"
#include "float_words.h"
#include "formats.h"

static const Format formats[] = {
    { 32, 24, -126, 128 },
    { 64, 53, -1022, 1024 },
};

const Format *find_format(int width) {
    const Format *found = NULL;

    for (size_t i = 0; i < sizeof formats / sizeof *formats; i++) {
        if (formats[i].width == width) {
            found = &formats[i];
        }
    }

    return found;
}

uint64_t bits_of_number(const Format *format, double number) {
    if (format->width == 64) {
        return bits_of_double(fmax(fmin(number, DBL_MAX), -DBL_MAX));
    }

    return bits_of_float((float)fmax(fmin(number, FLT_MAX), -FLT_MAX));
}

double number_from_bits(const Format *format, uint64_t word) {
    if (format->width == 64) {
        return double_from_bits(word);
    }

    return float_from_bits((uint32_t)word);
}

static int64_t find_place(const Format *format, uint64_t word) {
    if (format->width == 64) {
        return place_of_double_bits(word);
    }

    return place_of_float_bits((uint32_t)word);
}

uint64_t count_places(const Format *format, uint64_t left, uint64_t right) {
    int64_t first = find_place(format, left);
    int64_t second = find_place(format, right);

    if (first < second) {
        return (uint64_t)second - (uint64_t)first;
    }

    return (uint64_t)first - (uint64_t)second;
}
