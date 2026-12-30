// Reads the command line of oracle_pair.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "failure.h"
#include "options.h"
#include "settings.h"

PairSettings settings = { .shown = 20 };
PairRuns runs = { .thin = 1, .threads = 2 };

static int read_thin(const char *value) {
    int thin = atoi(value);

    if (thin < 1) {
        stop_run("thin=%s is below 1", value);
    }

    return thin;
}

// Returns 0 when the word is no option.
static int read_option(const char *word) {
    if (!strcmp(word, "pure")) {
        settings.pure = 1;
    } else if (!strcmp(word, "cases")) {
        runs.cases = 1;
    } else if (!strncmp(word, "list=", 5)) {
        runs.list = word + 5;
    } else if (!strncmp(word, "random=", 7)) {
        runs.random_count = strtoull(word + 7, 0, 10);
    } else if (!strncmp(word, "seed=", 5)) {
        runs.seed = strtoull(word + 5, 0, 10);
    } else if (!strncmp(word, "threads=", 8)) {
        runs.threads = read_thread_count(word + 8);
    } else if (!strncmp(word, "thin=", 5)) {
        runs.thin = read_thin(word + 5);
    } else if (!strncmp(word, "shown=", 6)) {
        settings.shown = atoi(word + 6);
    } else {
        return 0;
    }

    return 1;
}

int read_pair_settings(int argument_count, char **arguments) {
    if (argument_count < 3) {
        fprintf(
            stderr,
            "oracle_pair length|angle_of_pair PROGRAM [cases] [list=FILE] [random=N] [seed=N] "
            "[threads=N] [pure] [thin=N] [shown=N]\n"
        );

        return 2;
    }

    settings.chosen = find_pair_function(arguments[1]);

    if (!settings.chosen) {
        fprintf(stderr, "no function %s\n", arguments[1]);

        return 2;
    }

    settings.is_length = is_length_function(settings.chosen);
    settings.program = arguments[2];

    for (int i = 3; i < argument_count; i++) {
        if (!read_option(arguments[i])) {
            fprintf(stderr, "unknown option %s\n", arguments[i]);

            return 2;
        }
    }

    return 0;
}
