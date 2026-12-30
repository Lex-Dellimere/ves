// Reads the command line of oracle32.
#include <math.h>
#include <stdlib.h>
#include <string.h>

#include "failure.h"
#include "options.h"
#include "settings.h"

JudgeSettings judging = { .shown = 20, .share = 0x1p-52L };
RunSettings running = { .threads = 8, .last = 1ull << 32 };
ListSettings listing;

static void print_usage(void) {
    print_function_names32();

    fprintf(stderr, "oracle32 FUNCTION PROGRAM [pure] [odd] [threads=N] [first=HEX] [last=HEX] "
                    "[shown=N] [hard=FILE] [margin=BITS] [list=FILE] [random=N] [seed=N]\n");
}

// Returns 0 when the word is no option.
static int read_option(const char *word) {
    if (!strcmp(word, "pure")) {
        judging.pure = 1;
    } else if (!strcmp(word, "odd")) {
        running.odd = 1;
    } else if (!strncmp(word, "threads=", 8)) {
        running.threads = read_thread_count(word + 8);
    } else if (!strncmp(word, "first=", 6)) {
        running.first = strtoull(word + 6, 0, 16);
    } else if (!strncmp(word, "last=", 5)) {
        running.last = strtoull(word + 5, 0, 16);
    } else if (!strncmp(word, "shown=", 6)) {
        judging.shown = atoi(word + 6);
    } else if (!strncmp(word, "list=", 5)) {
        listing.path = word + 5;
    } else if (!strncmp(word, "random=", 7)) {
        listing.random_count = strtoull(word + 7, 0, 10);
    } else if (!strncmp(word, "seed=", 5)) {
        listing.seed = strtoull(word + 5, 0, 10);
    } else if (!strncmp(word, "margin=", 7)) {
        judging.share = ldexpl(1, -atoi(word + 7));
    } else if (!strncmp(word, "hard=", 5)) {
        judging.hard = open_file(word + 5, "w");
    } else {
        return 0;
    }

    return 1;
}

int read_settings32(int argument_count, char **arguments) {
    if (argument_count < 3) {
        print_usage();

        return 2;
    }

    judging.chosen = find_function32(arguments[1]);

    if (!judging.chosen) {
        fprintf(stderr, "no function %s\n", arguments[1]);

        return 2;
    }

    running.quick = quick_of(arguments[1]);
    running.program = arguments[2];

    for (int i = 3; i < argument_count; i++) {
        if (!read_option(arguments[i])) {
            fprintf(stderr, "unknown option %s\n", arguments[i]);

            return 2;
        }
    }

    judging.search = !strcmp(running.program, "search");

    return 0;
}
