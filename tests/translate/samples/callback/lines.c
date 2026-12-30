#include <stddef.h>
#include <stdint.h>

#define LINE_READY (1u << 13)
#define LINE_MASK (0x3Fu << 4)

typedef void (*line_callback_t)(uint8_t length, void *context);

static line_callback_t on_line; /* gap: a function that is kept as a value has no counterpart */
static uint32_t flags;

void lines_begin(uint32_t first, line_callback_t callback, void *context)
{
    (void)context;
    flags = first & (LINE_READY | LINE_MASK);
    on_line = callback; /* gap: a function that is kept as a value has no counterpart */
}

uint32_t lines_end(uint8_t length)
{
    if (on_line != NULL) { /* gap: a function that is kept as a value has no counterpart */
        flags = flags + length;
    }

    return flags;
}

uint32_t add_one(uint32_t value, void *context)
{
    (void)context;

    return value + 1;
}

uint32_t add_two(uint32_t value)
{
    return add_one(add_one(value, NULL), NULL);
}
