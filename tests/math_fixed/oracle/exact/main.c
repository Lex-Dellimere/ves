// Measures the error of the numbers of Math::Exact against MPFR at 300 bits.
#include "exact/exact.h"
#include "exact/measure.h"
#include "shared/draw.h"
#include "shared/fail.h"
#include "shared/program.h"
#include <stdio.h>
#include <stdlib.h>
#include <sys/random.h>

typedef struct {
    const char *program;
    uint64_t count;
    int mode;
    uint64_t seed;
} Request;

typedef struct {
    mpfr_t first;
    mpfr_t second;
    mpfr_t right;
    mpfr_t got;
} Numbers;

typedef struct {
    Numbers numbers;
    ErrorScratch errors;
} Scratch;

static void prepare_scratch(Scratch *scratch) {
    mpfr_inits2(
        BITS,
        scratch->numbers.first,
        scratch->numbers.second,
        scratch->numbers.right,
        scratch->numbers.got,
        NULL
    );
    mpfr_inits2(
        BITS,
        scratch->errors.far,
        scratch->errors.bound,
        scratch->errors.least,
        NULL
    );
}

static void judge_case(
    const Stated *stated,
    const Request *request,
    uint64_t index,
    const uint64_t words[4],
    Scratch *scratch,
    Measure *measure
) {
    Numbers *numbers = &scratch->numbers;
    int number = stated->number;
    int first_above_zero = number == 204 || number == 207 || number == 208;
    uint64_t drawn[2] = {
        draw_word(request->seed, 2 * index, request->mode),
        draw_word(request->seed, 2 * index + 1, request->mode),
    };

    set_result(numbers->got, words);
    set_operand(numbers->first, drawn[0], drawn[1], first_above_zero);
    set_operand(numbers->second, drawn[1], drawn[0], number == 203);
    compute_right(number, numbers->right, numbers->first, numbers->second, drawn[1]);

    add_error(measure, &scratch->errors, stated, numbers->got, numbers->right, drawn);
}

// Returns 0 within the stated error, 1 over it, and 2 when the program can't be judged.
static int judge_function(const Stated *stated, const Request *request, Scratch *scratch) {
    // pi and the logarithm of two take no input.
    uint64_t many = stated->number >= 214 ? 1 : request->count;
    uint64_t header[4] = { stated->number, request->mode, request->seed, many };
    pid_t child;
    FILE *results = start_program(request->program, header, 4, &child);

    Measure measure = { .worst = { 0, 0 } };
    mpfr_init2(measure.most, BITS);
    mpfr_set_zero(measure.most, 1);

    for (uint64_t i = 0; i < many; i++) {
        uint64_t words[4];

        if (fread(words, 8, 4, results) != 4) {
            // An exit code other than 0 is the better name for what went wrong.
            finish_program(results, child);
            printf("the program stopped early\n");

            return 2;
        }

        judge_case(stated, request, i, words, scratch, &measure);
    }

    finish_program(results, child);

    if (measure.tested == 0) {
        fail("no input was judged for %s", stated->name);
    }

    print_measure(&measure, stated->name);
    mpfr_clear(measure.most);

    return measure.over != 0;
}

static int judge_every_function(const Request *request) {
    Scratch scratch;
    int bad = 0;
    prepare_scratch(&scratch);

    for (size_t i = 0; i < stated_count; i++) {
        int outcome = judge_function(&stated_errors[i], request, &scratch);

        if (outcome == 2) {
            return 2;
        }

        bad += outcome;
    }

    return bad != 0;
}

int main(int argc, char **argv) {
    if (argc < 3) {
        fprintf(stderr, "exact_judge PROGRAM COUNT [MODE] [SEED]\n");

        return 2;
    }

    Request request = {
        .program = argv[1],
        .count = strtoull(argv[2], 0, 0),
        .mode = argc > 3 ? atoi(argv[3]) : 1,
    };

    // The tested program does not end when it is asked for no results.
    if (request.count == 0) {
        fail("no input was judged");
    }

    if (getrandom(&request.seed, 8, 0) != 8) {
        return 2;
    }

    if (argc > 4) {
        request.seed = strtoull(argv[4], 0, 16);
    }

    printf("mode %d seed=%llx\n", request.mode, (unsigned long long)request.seed);

    return judge_every_function(&request);
}
