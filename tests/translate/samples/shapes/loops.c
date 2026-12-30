#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>

int32_t find_pair(const int32_t *values, size_t count, int32_t wanted)
{
    for (size_t i = 0; i < count; i++) {
        for (size_t j = i + 1; j < count; j++) {
            if (values[i] == values[j]) {
                continue;
            }

            if ((uint32_t)values[i] + (uint32_t)values[j] == (uint32_t)wanted) {
                return (int32_t)(i * 100 + j);
            }
        }
    }

    return -1;
}

uint32_t add_every_third(const uint8_t *data, uint32_t length)
{
    uint32_t total = 0;

    for (uint32_t i = 0; i < length; i += 3) {
        total += data[i];
    }

    return total;
}

uint32_t weigh_down(const uint8_t *data, int length)
{
    uint32_t total = 0;
    int i;

    for (i = length - 1; i >= 0; i--) {
        total = total * 31 + data[i];
    }

    return total + i;
}

int length_of_text(const char *text)
{
    int length = 0;

    while (text[length] != '\0') {
        length++;
    }

    return length;
}

uint32_t greatest_divisor(uint32_t left, uint32_t right)
{
    while (right != 0) {
        uint32_t rest = left % right;
        left = right;
        right = rest;
    }

    return left;
}

uint32_t digits_of(uint32_t value)
{
    uint32_t digits = 0;

    do {
        digits++;
        value /= 10;
    } while (value);

    return digits;
}

int find_last(const uint8_t *data, int length, uint8_t wanted)
{
    int found = -1;

    for (int at = 0; at < length; at++) {
        if (data[at] != wanted)
            continue;
        found = at;
    }

    return found;
}

void sort_values(int16_t *values, uint8_t count)
{
    for (uint8_t i = 1; i < count; i++) {
        int16_t held = values[i];
        int8_t j = i - 1;

        while (j >= 0 && values[j] > held) {
            values[j + 1] = values[j];
            j--;
        }

        values[j + 1] = held;
    }
}

bool has_even(const uint32_t *values, uint32_t count)
{
    bool found = false;

    for (uint32_t i = 0; i < count && !found; i++) {
        if ((values[i] & 1) == 0) {
            found = true;
        }
    }

    return found;
}
