// The functions of Math::Exact, their operands and their results.
#ifndef EXACT_EXACT_H
#define EXACT_EXACT_H

#include <mpfr.h>
#include <stddef.h>
#include <stdint.h>

enum { BITS = 300 };

// A stated error is 2^part of the result or 2^least, whichever is more.
typedef struct {
    int number;
    const char *name;
    int part;
    int least;
} Stated;

extern const Stated stated_errors[];
extern const size_t stated_count;

// Makes a number from two random words. It is above 0 when above_zero is set.
void set_operand(mpfr_t number, uint64_t first_word, uint64_t second_word, int above_zero);

// Writes the right result of the function with this number. divisor_word serves divide_by.
void compute_right(
    int number,
    mpfr_t right,
    const mpfr_t first,
    const mpfr_t second,
    uint64_t divisor_word
);

// Reads a result of three words from the low end up and a fourth that says it is negative.
void set_result(mpfr_t number, const uint64_t words[4]);

#endif
