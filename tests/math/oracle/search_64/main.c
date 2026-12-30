// Finds f64 inputs whose exact result lies close to a tie: over 2^13 neighbouring floats a function
// is a line to within 2^-27 of the last place, so those inputs solve a linear congruence.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "failure.h"
#include "functions.h"
#include "options.h"
#include "search.h"
#include "settings.h"

HardSettings settings = { .least = 36, .threads = 4, .seconds = 60, .small = 0x1p-20 };

static void read_option(const char *word) {
    if (!strncmp(word, "seconds=", 8)) {
        settings.seconds = atof(word + 8);
    } else if (!strncmp(word, "threads=", 8)) {
        settings.threads = read_thread_count(word + 8);
    } else if (!strncmp(word, "least=", 6)) {
        settings.least = atoi(word + 6);
    } else if (!strncmp(word, "small=", 6)) {
        settings.small = atof(word + 6);
    } else {
        stop_run("unknown option %s", word);
    }
}

int main(int argument_count, char **arguments) {
    if (argument_count < 2) {
        fprintf(stderr, "hard64 FUNCTION [seconds=N] [threads=N] [least=BITS] [small=X]\n");

        return 2;
    }

    settings.chosen = find_hard_function(arguments[1]);

    if (!settings.chosen) {
        fprintf(stderr, "no function %s\n", arguments[1]);

        return 2;
    }

    for (int i = 2; i < argument_count; i++) {
        read_option(arguments[i]);
    }

    setvbuf(stdout, NULL, _IOLBF, 0);
    search_until(time(NULL) + (time_t)settings.seconds);
    fprintf(
        stderr,
        "%s: %lu inputs with %d or more equal bits, %.1f million inputs seen\n",
        arguments[1],
        count_found(),
        settings.least,
        (double)count_blocks() * STEP * STRETCHES / 1e6
    );
}
