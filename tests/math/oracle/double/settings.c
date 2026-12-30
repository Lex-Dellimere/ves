// Reads the command line of oracle64.
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "options.h"
#include "settings.h"

Settings64 settings = { .threads = 4, .shown = 20 };
InputSettings input_settings = { .low = NAN, .high = NAN };

// Returns 0 when the word is no option.
static int read_option(const char *word) {
    if (!strncmp(word, "list=", 5)) {
        input_settings.list = word + 5;
    } else if (!strncmp(word, "random=", 7)) {
        input_settings.random_count = strtoull(word + 7, 0, 10);
    } else if (!strncmp(word, "spread=", 7)) {
        input_settings.spread_count = strtoull(word + 7, 0, 10);
    } else if (!strncmp(word, "from=", 5)) {
        input_settings.low = strtod(word + 5, 0);
    } else if (!strncmp(word, "to=", 3)) {
        input_settings.high = strtod(word + 3, 0);
    } else if (!strncmp(word, "seed=", 5)) {
        input_settings.seed = strtoull(word + 5, 0, 10);
    } else if (!strncmp(word, "threads=", 8)) {
        settings.threads = read_thread_count(word + 8);
    } else if (!strncmp(word, "shown=", 6)) {
        settings.shown = atoi(word + 6);
    } else {
        return 0;
    }

    return 1;
}

static void take_range_of_function(void) {
    if (isnan(input_settings.low)) {
        input_settings.low = settings.chosen->from;
    }

    if (isnan(input_settings.high)) {
        input_settings.high = settings.chosen->to;
    }
}

int read_settings64(int argument_count, char **arguments) {
    if (argument_count < 3) {
        fprintf(
            stderr,
            "oracle64 FUNCTION PROGRAM [list=FILE] [random=N] [spread=N] [from=X] [to=X] "
            "[seed=N] [threads=N] [shown=N]\n"
        );

        return 2;
    }

    settings.chosen = find_function64(arguments[1]);

    if (!settings.chosen) {
        fprintf(stderr, "no function %s\n", arguments[1]);

        return 2;
    }

    settings.program = arguments[2];

    for (int i = 3; i < argument_count; i++) {
        if (!read_option(arguments[i])) {
            fprintf(stderr, "unknown option %s\n", arguments[i]);

            return 2;
        }
    }

    take_range_of_function();

    return 0;
}
