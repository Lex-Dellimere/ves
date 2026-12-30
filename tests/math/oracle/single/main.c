// Compares a program's f32 results with the correctly rounded ones. MPFR decides every close case.
#include <stdio.h>

#include "judge.h"
#include "list.h"
#include "report.h"
#include "settings.h"
#include "threads.h"

int main(int argument_count, char **arguments) {
    setvbuf(stdout, NULL, _IOLBF, 0);

    int failure = read_settings32(argument_count, arguments);

    if (failure) {
        return failure;
    }

    if (listing.path || listing.random_count) {
        return judge_list32();
    }

    run_threads32();
    print_run_summary32();

    return tally.wrong != 0;
}
