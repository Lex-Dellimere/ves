// The list run of oracle32: the program reads its inputs from a file, and MPFR judges them all.
#define _GNU_SOURCE
#include <mpfr.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/random.h>
#include <unistd.h>

#include "failure.h"
#include "judge.h"
#include "list.h"
#include "list_lines.h"
#include "random_words.h"
#include "report.h"
#include "settings.h"
#include "temporary.h"

typedef struct {
    uint32_t *items;
    size_t count;
    size_t room;
} Words;

static int take_word(const char *line, void *list) {
    Words *words = list;
    uint32_t word;

    if (!take_hex_word(&line, &word)) {
        return 0;
    }

    if (words->count == words->room) {
        words->items = realloc(words->items, (words->room *= 2) * 4);
    }

    words->items[words->count++] = word;

    return 1;
}

// A NULL path gives no words.
static Words read_words(const char *path) {
    size_t room = 1 << 16;
    Words words = { malloc(room * 4), 0, room };

    if (path) {
        read_list(path, take_word, &words);
    }

    return words;
}

// The count comes out even, because the program takes the words in twos.
static void add_random_words(Words *words, uint64_t random_count, uint64_t *seed) {
    for (uint64_t i = 0; i < random_count; i++) {
        words->items[words->count++] = (uint32_t)next_random(seed);
    }

    if (words->count & 1) {
        words->items[words->count] = words->items[words->count - 1];
        words->count++;
    }
}

// Returns how many results the program wrote into got.
static size_t run_program(const Words *words, uint32_t *got) {
    char from_name[4096];
    char to_name[4096];
    write_temporary(from_name, sizeof from_name, "oracle_in", words->items, 4, words->count);
    close(make_temporary(to_name, sizeof to_name, "oracle_out"));

    char command[12288];
    snprintf(command, sizeof command, "%s 2 < %s > %s", running.program, from_name, to_name);
    int status = system(command);

    FILE *received = open_file(to_name, "r");
    size_t count = fread(got, 4, words->count, received);
    fclose(received);

    unlink(from_name);
    unlink(to_name);
    check_program_status(status);

    return count;
}

static void judge_words(const Words *words, const uint32_t *got) {
    mpfr_set_emin(-148);
    mpfr_set_emax(128);

    mpfr_t input;
    mpfr_t exact;
    mpfr_inits2(24, input, exact, NULL);
    judging.pure = 1;

    for (size_t i = 0; i < words->count; i++) {
        judge_input(words->items[i], got[i], input, exact);
    }
}

int judge_list32(void) {
    Words words = read_words(listing.path);
    size_t listed = words.count;
    words.items = realloc(words.items, (words.count + listing.random_count + 1) * 4);

    if (!listing.seed && getentropy(&listing.seed, 8)) {
        abort();
    }

    uint64_t first_seed = listing.seed;
    add_random_words(&words, listing.random_count, &listing.seed);

    uint32_t *got = malloc(words.count * 4);
    size_t count = run_program(&words, got);

    if (count != words.count) {
        printf(
            "%s: %zu results came back for %zu inputs, exit 0\n",
            judging.chosen->name,
            count,
            words.count
        );

        return 1;
    }

    judge_words(&words, got);
    print_list_summary32(listed, first_seed);

    return tally.wrong != 0;
}
