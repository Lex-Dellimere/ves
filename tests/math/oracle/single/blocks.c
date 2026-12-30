// Judges blocks of inputs: in a search, or with the results that the program writes.
#define _GNU_SOURCE
#include <math.h>

#include "blocks.h"
#include "failure.h"
#include "float_words.h"
#include "judge.h"
#include "settings.h"

static void judge_each(uint32_t first_raw, const uint32_t *got, mpfr_t input, mpfr_t exact) {
    for (int i = 0; i < BLOCK_SIZE; i++) {
        judge_input(first_raw + i, got ? got[i] : 0, input, exact);
    }
}

// An input outside the domain becomes 1, which every function takes.
static void fill_numbers(uint32_t first_raw, double *numbers) {
    for (int i = 0; i < BLOCK_SIZE; i++) {
        float number = float_from_bits(first_raw + i);
        int inside = isfinite(number)
            && number >= judging.chosen->low
            && number <= judging.chosen->high;
        numbers[i] = inside ? number : 1;
    }
}

static void judge_block(uint32_t first_raw, const uint32_t *got, mpfr_t input, mpfr_t exact) {
    static _Thread_local double numbers[BLOCK_SIZE];
    static _Thread_local double results[BLOCK_SIZE];

    if (!running.quick || judging.pure) {
        judge_each(first_raw, got, input, exact);

        return;
    }

    fill_numbers(first_raw, numbers);
    running.quick(numbers, results, BLOCK_SIZE);

    double part = judging.share > 0x1p-48L ? (double)judging.share : 0x1p-48;

    for (int i = 0; i < BLOCK_SIZE; i++) {
        double margin = fabs(results[i]) * part;
        uint32_t under = bits_of_float((float)(results[i] - margin));
        uint32_t over = bits_of_float((float)(results[i] + margin));

        if (under != over || results[i] == 0 || (got && got[i] != under)) {
            judge_input(first_raw + i, got ? got[i] : 0, input, exact);
        }
    }
}

void judge_search_blocks(uint64_t start, uint64_t blocks, mpfr_t input, mpfr_t exact) {
    for (uint64_t block = 0; block < blocks; block++) {
        judge_block((uint32_t)(start + block * BLOCK_SIZE), NULL, input, exact);
    }

    tally.tested += blocks * BLOCK_SIZE;
}

static FILE *open_program(uint64_t start, uint64_t blocks) {
    char command[4096];
    snprintf(
        command,
        sizeof command,
        "%s 0 %llu %llu",
        running.program,
        (unsigned long long)start,
        (unsigned long long)blocks
    );

    return open_command(command);
}

// A program that failed is named before the short block that it left.
static void stop_early(FILE *pipe, uint64_t place) {
    check_program_status(pclose(pipe));
    stop_run("the program stopped early at %llx", (unsigned long long)place);
}

void judge_program_blocks(uint64_t start, uint64_t blocks, mpfr_t input, mpfr_t exact) {
    static _Thread_local uint32_t got[BLOCK_SIZE];
    FILE *pipe = open_program(start, blocks);

    for (uint64_t block = 0; block < blocks; block++) {
        if (fread(got, 4, BLOCK_SIZE, pipe) != BLOCK_SIZE) {
            stop_early(pipe, start + block * BLOCK_SIZE);
        }

        judge_block((uint32_t)(start + block * BLOCK_SIZE), got, input, exact);
        tally.tested += BLOCK_SIZE;
    }

    check_program_status(pclose(pipe));
}

// The result for -x goes to MPFR only when it is no mirror of the result for x.
static void judge_both_signs(
    uint32_t raw,
    uint32_t plus,
    uint32_t minus,
    mpfr_t input,
    mpfr_t exact
) {
    judge_input(raw, plus, input, exact);
    float number = float_from_bits(raw);

    if (minus != (plus ^ 0x80000000u) && isfinite(number) && number <= judging.chosen->high) {
        judge_input(raw | 0x80000000u, minus, input, exact);
    }
}

void judge_odd_blocks(uint64_t start, uint64_t blocks, mpfr_t input, mpfr_t exact) {
    static _Thread_local uint32_t plus[BLOCK_SIZE];
    static _Thread_local uint32_t minus[BLOCK_SIZE];
    FILE *pipe[2];

    for (int k = 0; k < 2; k++) {
        pipe[k] = open_program(start + ((uint64_t)k << 31), blocks);
    }

    for (uint64_t block = 0; block < blocks; block++) {
        if (fread(plus, 4, BLOCK_SIZE, pipe[0]) != BLOCK_SIZE) {
            stop_early(pipe[0], start + block * BLOCK_SIZE);
        }

        if (fread(minus, 4, BLOCK_SIZE, pipe[1]) != BLOCK_SIZE) {
            stop_early(pipe[1], start + block * BLOCK_SIZE);
        }

        for (int i = 0; i < BLOCK_SIZE; i++) {
            uint32_t raw = (uint32_t)(start + block * BLOCK_SIZE + i);
            judge_both_signs(raw, plus[i], minus[i], input, exact);
        }

        tally.tested += 2 * BLOCK_SIZE;
    }

    check_program_status(pclose(pipe[0]));
    check_program_status(pclose(pipe[1]));
}
