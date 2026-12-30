// Reads the words of the command line into a run.
#include "run/options.h"
#include "run/list.h"
#include "shared/fail.h"
#include <stdlib.h>
#include <string.h>

static bool starts_with(const char *word, const char *start) {
    return !strncmp(word, start, strlen(start));
}

static const char *value_of(const char *word) {
    const char *equals = strchr(word, '=');

    return equals ? equals + 1 : word;
}

static void set_count(Source *source, int mode, const char *value) {
    source->mode = mode;
    source->last = strtoull(value, 0, 0);
    source->has_last = 1;
}

static void set_list(Run *run, const char *path) {
    run->source.mode = MODE_LIST;
    read_list(&run->source, path, run->chosen->input_count);
    run->source.last = run->source.listed_count;
    run->source.has_last = 1;
}

static void set_threads(Run *run, const char *value) {
    run->threads = atoi(value);

    if (run->threads < 1 || run->threads > MOST_THREADS) {
        fail("threads=%s is not between 1 and %d", value, MOST_THREADS);
    }
}

static void set_hard(Output *output, const char *path) {
    output->hard = fopen(path, "w");

    if (!output->hard) {
        fail("can't write %s", path);
    }
}

static bool apply_source_option(Run *run, const char *word) {
    Source *source = &run->source;
    const char *value = value_of(word);

    if (starts_with(word, "first=")) {
        source->first = strtoull(value, 0, 16);
    } else if (starts_with(word, "last=")) {
        source->last = strtoull(value, 0, 16);
        source->has_last = 1;
    } else if (starts_with(word, "random=")) {
        set_count(source, MODE_RANDOM, value);
    } else if (starts_with(word, "sizes=")) {
        set_count(source, MODE_SIZES, value);
    } else if (starts_with(word, "seed=")) {
        source->seed = strtoull(value, 0, 16);
    } else if (starts_with(word, "list=")) {
        set_list(run, value);
    } else {
        return false;
    }

    return true;
}

bool apply_option(Run *run, const char *word) {
    const char *value = value_of(word);

    if (!strcmp(word, "pure")) {
        pure = 1;
    } else if (starts_with(word, "threads=")) {
        set_threads(run, value);
    } else if (starts_with(word, "shown=")) {
        run->output.shown = atoi(value);
    } else if (starts_with(word, "hard=")) {
        set_hard(&run->output, value);
    } else {
        return apply_source_option(run, word);
    }

    return true;
}
