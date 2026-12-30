// check JOB CASES RESULTS: compares results with what the float unit of this processor gives.
#include <fenv.h>
#include <math.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

enum { MOST_SHOWN = 5 };

// The second word says whether a whole number fits its type, and is 0 for all other operations.
typedef struct {
    uint64_t word;
    uint64_t fits;
} Answer;

typedef struct {
    uint64_t one;
    uint64_t two;
} Case;

#define NUMBER float
#define WORD uint32_t
#define NOT_A_NUMBER 0x7FC00000u
#define NAMED(name) single_##name
#define ROOT sqrtf
#define REST fmodf
#define NEAREST nearbyintf
#include "operations.h"
#undef NUMBER
#undef WORD
#undef NOT_A_NUMBER
#undef NAMED
#undef ROOT
#undef REST
#undef NEAREST

#define NUMBER double
#define WORD uint64_t
#define NOT_A_NUMBER 0x7FF8000000000000u
#define NAMED(name) double_##name
#define ROOT sqrt
#define REST fmod
#define NEAREST nearbyint
#include "operations.h"

static uint64_t widen(uint64_t bits) {
    volatile float narrow = single_from_bits(bits);
    volatile double wide = narrow;

    return double_to_bits(wide);
}

static uint64_t narrow(uint64_t bits) {
    volatile double wide = double_from_bits(bits);
    volatile float short_number = (float)wide;

    return single_to_bits(short_number);
}

static Answer find_answer(const char *job, Case given) {
    bool is_single = job[1] == '4';

    if (job[0] == 'z') {
        return (Answer){is_single ? widen(given.one) : narrow(given.one), 0};
    }

    if (is_single) {
        return single_answer(job[0], given.one, given.two);
    }

    return double_answer(job[0], given.one, given.two);
}

static int find_rounding(char letter) {
    switch (letter) {
        case 'n':
            return FE_TONEAREST;

        case 'd':
            return FE_DOWNWARD;

        default:
            return FE_UPWARD;
    }
}

static void print_difference(const char *job, Case given, Answer found, Answer wanted) {
    printf("%s: %016lx %016lx gives %016lx %lu", job, given.one, given.two, found.word, found.fits);
    printf(", the unit gives %016lx %lu\n", wanted.word, wanted.fits);
}

static int check_results(const char *job, FILE *cases, FILE *results) {
    Case given;
    Answer found;
    long count = 0;
    long wrong = 0;

    while (fread(&given, sizeof(given), 1, cases) == 1) {
        if (fread(&found, sizeof(found), 1, results) != 1) {
            printf("%s: results end after %ld cases\n", job, count);

            return 1;
        }

        Answer wanted = find_answer(job, given);
        bool is_same = found.word == wanted.word && found.fits == wanted.fits;
        count += 1;

        if (!is_same && wrong < MOST_SHOWN) {
            print_difference(job, given, found, wanted);
        }

        wrong += !is_same;
    }

    printf("%s: %ld cases, %ld wrong\n", job, count, wrong);

    return wrong != 0;
}

int main(int count, char **words) {
    if (count != 4) {
        fprintf(stderr, "check JOB CASES RESULTS\n");

        return 2;
    }

    FILE *cases = fopen(words[2], "rb");
    FILE *results = fopen(words[3], "rb");

    if (cases == NULL || results == NULL) {
        fprintf(stderr, "the cases or the results can't be read\n");

        return 2;
    }

    fesetround(find_rounding(words[1][2]));

    return check_results(words[1], cases, results);
}
