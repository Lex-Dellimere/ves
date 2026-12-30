// Takes hexadecimal words from a list file, one case on each line.
#include "run/list.h"
#include "shared/fail.h"
#include <stdbool.h>
#include <stdlib.h>

typedef struct {
    uint64_t *words;
    size_t count;
    size_t room;
} Words;

static void append_word(Words *words, uint64_t word) {
    if (words->count == words->room) {
        words->room *= 2;
        words->words = realloc(words->words, words->room * 8);
    }

    words->words[words->count] = word;
    words->count++;
}

// Returns false when the line holds fewer than input_count values.
static bool append_case(Words *words, char *line, int input_count) {
    char *cursor = line;

    for (int i = 0; i < input_count; i++) {
        char *end;
        uint64_t word = strtoull(cursor, &end, 16);

        if (end == cursor) {
            return false;
        }

        append_word(words, word);
        cursor = end;
    }

    return true;
}

void read_list(Source *source, const char *path, int input_count) {
    FILE *file = fopen(path, "r");

    if (!file) {
        fail("can't read %s", path);
    }

    char line[512];
    size_t line_number = 0;
    Words words = { .room = 1 << 16 };
    words.words = malloc(words.room * 8);

    while (fgets(line, sizeof line, file)) {
        line_number++;

        if (!append_case(&words, line, input_count)) {
            fail("line %zu of %s holds fewer than %d values", line_number, path, input_count);
        }
    }

    // A folder opens and then gives no lines.
    if (ferror(file)) {
        fail("can't read %s", path);
    }

    source->listed = words.words;
    source->listed_count = words.count / input_count;
    fclose(file);
}
