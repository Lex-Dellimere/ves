// Reads a list file line by line, and stops the run at a line that holds no values.
#pragma once

#include <ctype.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "failure.h"

// Takes the values at the start of the line into list, or returns 0. What follows them is free.
typedef int (*line_taker)(const char *line, void *list);

static inline int ends_word(const char *end) {
    return *end == '\0' || isspace((unsigned char)*end);
}

// Moves place past one hexadecimal word of 32 bits, or returns 0.
static inline int take_hex_word(const char **place, uint32_t *word) {
    char *end;
    unsigned long long value = strtoull(*place, &end, 16);

    if (end == *place || !ends_word(end) || value > UINT32_MAX) {
        return 0;
    }

    *place = end;
    *word = (uint32_t)value;

    return 1;
}

// An empty line is no fault when it is the last one.
static inline void read_list(const char *path, line_taker take_line, void *list) {
    FILE *file = open_file(path, "r");
    char *line = NULL;
    size_t room = 0;
    size_t number = 0;
    size_t empty_line = 0;

    while (getline(&line, &room, file) >= 0) {
        number++;

        if (empty_line) {
            stop_run("%s: line %zu is empty", path, empty_line);
        }

        if (line[strspn(line, " \t\r\n")] == '\0') {
            empty_line = number;
        } else if (!take_line(line, list)) {
            stop_run("%s: line %zu is bad", path, number);
        }
    }

    if (ferror(file)) {
        stop_run("cannot read %s: %s", path, strerror(errno));
    }

    free(line);
    fclose(file);
}
