// Compares a program's f64 results with the correctly rounded ones, which MPFR decides.
#include <stdio.h>
#include <stdlib.h>
#include <sys/random.h>

#include "inputs.h"
#include "judge.h"
#include "program.h"
#include "report.h"
#include "settings.h"

int main(int argument_count, char **arguments) {
    int failure = read_settings64(argument_count, arguments);

    if (failure) {
        return failure;
    }

    setvbuf(stdout, NULL, _IOLBF, 0);

    Inputs inputs = read_inputs(input_settings.list);
    uint64_t listed = inputs.count;

    if (!input_settings.seed && getentropy(&input_settings.seed, 8)) {
        abort();
    }

    Draws draws = {
        input_settings.seed,
        input_settings.random_count,
        input_settings.spread_count,
    };

    do {
        fill_inputs(&inputs, &draws, input_settings.low, input_settings.high);

        if (!run_program(&inputs)) {
            return 1;
        }

        judge_inputs(&inputs);
        inputs.count = 0;
    } while (draws.random_left || draws.spread_left);

    print_summary64(listed, input_settings.seed);

    return tally.wrong != 0;
}
