// Reads the listed f64 inputs and draws random and spread ones.
#include <stdio.h>
#include <stdlib.h>

#include "double_words.h"
#include "inputs.h"
#include "list_lines.h"
#include "random_words.h"

typedef struct {
    Inputs *inputs;
    size_t room;
} Listing;

static int take_number(const char *line, void *list) {
    Listing *listing = list;
    Inputs *inputs = listing->inputs;
    char *end;
    double number = strtod(line, &end);

    if (end == line || !ends_word(end)) {
        return 0;
    }

    if (inputs->count == listing->room) {
        inputs->given = realloc(inputs->given, (listing->room *= 2) * 8);
    }

    inputs->given[inputs->count++] = bits_of_double(number);

    return 1;
}

Inputs read_inputs(const char *list) {
    size_t room = 1 << 16;
    Inputs inputs = { .given = malloc(room * 8) };
    Listing listing = { &inputs, room };

    if (list) {
        read_list(list, take_number, &listing);
    }

    inputs.size = inputs.count > BLOCK_SIZE ? inputs.count : BLOCK_SIZE;
    inputs.given = realloc(inputs.given, inputs.size * 8);
    inputs.got = malloc((inputs.size + 1) * 8);

    return inputs;
}

// Random inputs lie between low and high, and spread ones are any bits.
void fill_inputs(Inputs *inputs, Draws *draws, double low, double high) {
    for (; inputs->count < inputs->size && draws->random_left; draws->random_left--) {
        double part = (double)(next_random(&draws->seed) >> 11) * 0x1p-53;
        inputs->given[inputs->count++] = bits_of_double(low + (high - low) * part);
    }

    for (; inputs->count < inputs->size && draws->spread_left; draws->spread_left--) {
        inputs->given[inputs->count++] = next_random(&draws->seed);
    }
}
