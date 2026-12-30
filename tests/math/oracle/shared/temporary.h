// Temporary files in TMPDIR, or in /tmp when it is not set.
#pragma once

#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>

#include "failure.h"

// Makes an empty file, leaves its path in name and returns its descriptor.
static inline int make_temporary(char *name, size_t size, const char *prefix) {
    const char *folder = getenv("TMPDIR") ? getenv("TMPDIR") : "/tmp";
    snprintf(name, size, "%s/%s_XXXXXX", folder, prefix);
    int descriptor = mkstemp(name);

    if (descriptor < 0) {
        stop_run("cannot make a file %s: %s", name, strerror(errno));
    }

    return descriptor;
}

// Writes count words of width bytes to a new file and leaves its path in name.
static inline void write_temporary(
    char *name,
    size_t size,
    const char *prefix,
    const void *words,
    size_t width,
    size_t count
) {
    FILE *file = fdopen(make_temporary(name, size, prefix), "w");

    if (!file) {
        stop_run("cannot open %s: %s", name, strerror(errno));
    }

    fwrite(words, width, count, file);
    fclose(file);
}
