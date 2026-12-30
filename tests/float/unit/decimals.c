// decimals JOB CASES RESULTS: compares floats made from digits with those of strtod.
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

enum { MOST_SHOWN = 5 };

typedef struct {
    uint64_t digits;
    uint64_t decimals;
} Case;

typedef struct {
    uint64_t word;
    uint64_t rest;
} Answer;

static uint64_t read_decimal(Case given) {
    char text[64];
    snprintf(text, sizeof(text), "%" PRIu64 "e-%" PRIu64, given.digits, given.decimals);
    double number = strtod(text, NULL);
    uint64_t word;
    memcpy(&word, &number, sizeof(word));

    return word;
}

static void print_difference(Case given, uint64_t found, uint64_t wanted) {
    printf("%" PRIu64 "e-%" PRIu64, given.digits, given.decimals);
    printf(" gives %016" PRIx64 ", strtod gives %016" PRIx64 "\n", found, wanted);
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

        uint64_t wanted = read_decimal(given);
        count += 1;

        if (found.word != wanted && wrong < MOST_SHOWN) {
            print_difference(given, found.word, wanted);
        }

        wrong += found.word != wanted;
    }

    printf("%s: %ld cases, %ld wrong\n", job, count, wrong);

    return wrong != 0;
}

int main(int count, char **words) {
    if (count != 4) {
        fprintf(stderr, "decimals JOB CASES RESULTS\n");

        return 2;
    }

    FILE *cases = fopen(words[2], "rb");
    FILE *results = fopen(words[3], "rb");

    if (cases == NULL || results == NULL) {
        fprintf(stderr, "the cases or the results can't be read\n");

        return 2;
    }

    return check_results(words[1], cases, results);
}
