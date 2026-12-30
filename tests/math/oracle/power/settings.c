// Reads the command line of oracle_power.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "settings.h"

PowerSettings settings = { .shown = 20 };
PowerRuns runs = { .thin = 1 };

// Returns 0 when the word is no option.
static int read_option(const char *word) {
    if (!strncmp(word, "list=", 5)) {
        runs.list = word + 5;
    } else if (!strncmp(word, "thin=", 5)) {
        runs.thin = strtoull(word + 5, 0, 10);
    } else if (!strncmp(word, "random=", 7)) {
        runs.random_count = strtoull(word + 7, 0, 10);
    } else if (!strncmp(word, "seed=", 5)) {
        runs.seed = strtoull(word + 5, 0, 10);
    } else if (!strncmp(word, "width=", 6)) {
        settings.format = find_format(atoi(word + 6));
    } else if (!strncmp(word, "shown=", 6)) {
        settings.shown = atoi(word + 6);
    } else {
        return 0;
    }

    return 1;
}

static int is_known_name(const char *name) {
    return !strcmp(name, "power") || !strcmp(name, "power_whole");
}

int read_power_settings(int argument_count, char **arguments) {
    if (argument_count < 4 || !is_known_name(arguments[1])) {
        fprintf(
            stderr,
            "oracle_power power|power_whole PROGRAM width=32|64 [list=FILE] [thin=N] [random=N] "
            "[seed=N] [shown=N]\n"
        );

        return 2;
    }

    settings.name = arguments[1];
    settings.program = arguments[2];
    settings.is_whole = !strcmp(settings.name, "power_whole");

    for (int i = 3; i < argument_count; i++) {
        if (!read_option(arguments[i])) {
            fprintf(stderr, "unknown option %s\n", arguments[i]);

            return 2;
        }
    }

    if (!settings.format) {
        fprintf(stderr, "width is 32 or 64\n");

        return 2;
    }

    if (runs.thin == 0) {
        fprintf(stderr, "thin is 1 or more\n");

        return 2;
    }

    return 0;
}
