// Prints the usage, the wrong cases, the hard cases and the summary.
#include "run/report.h"

void print_usage(void) {
    fprintf(
        stderr,
        "oracle_fixed FUNCTION PROGRAM [pure] [threads=N] [first=HEX] [last=HEX]\n"
        "    [random=COUNT] [sizes=COUNT] [seed=HEX] [list=FILE] [shown=N] [hard=FILE]\n"
        "The default is every input. random draws even bits and sizes draws numbers of\n"
        "every length. list reads inputs in hexadecimal, one case on each line.\n"
    );
}

static void print_results(int width, uint64_t got, uint64_t right) {
    if (width == 0) {
        printf(
            "gives %llx and should give %llx\n",
            (unsigned long long)got,
            (unsigned long long)right
        );
    } else if (width < 0) {
        printf("gives %lld and should give %lld\n", (long long)got, (long long)right);
    } else {
        printf(
            "gives %llu and should give %llu\n",
            (unsigned long long)got,
            (unsigned long long)right
        );
    }
}

void print_wrong_case(const Entry *chosen, const uint64_t *inputs, uint64_t got, uint64_t right) {
    printf("  ");

    for (int i = 0; i < chosen->input_count; i++) {
        printf("%llx ", (unsigned long long)inputs[i]);
    }

    print_results(chosen->width, got, right);
}

void write_hard_case(FILE *hard, const Entry *chosen, const uint64_t *inputs, uint64_t right) {
    for (int i = 0; i < chosen->input_count; i++) {
        fprintf(hard, "%llx ", (unsigned long long)inputs[i]);
    }

    fprintf(hard, "%lld\n", (long long)right);
}

void print_summary(const Run *run, const Tally *tally) {
    int mode = run->source.mode;

    printf(
        "%s%s: %llu inputs, %llu wrong, farthest %llu, %llu decided by MPFR",
        run->chosen->name,
        pure ? " (MPFR only)" : "",
        (unsigned long long)tally->tested,
        (unsigned long long)tally->wrong,
        (unsigned long long)tally->farthest,
        (unsigned long long)tally->by_mpfr
    );

    if (mode == MODE_RANDOM || mode == MODE_SIZES) {
        printf(
            ", %s seed=%llx",
            mode == MODE_RANDOM ? "random" : "sizes",
            (unsigned long long)run->source.seed
        );
    }

    printf("\n");
}
