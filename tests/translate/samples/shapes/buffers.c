#include "buffers.h"
#include <string.h>

uint32_t line_total;
static uint8_t scratch_bytes[16];

void line_reset(line_t *line)
{
    memset(line, 0, sizeof(*line));
}

bool line_add(line_t *line, char letter)
{
    if (line->used >= LINE_SIZE) {
        line->is_full = true;
        return false;
    }

    line->text[line->used++] = letter;
    line_total++;

    return true;
}

int line_copy(uint8_t *target, const line_t *line, int room)
{
    int count = line->used < room ? line->used : room;

    if (count > LINE_SIZE)
        count = LINE_SIZE;

    memcpy(target, line->text, count);

    return count;
}

struct point move_point(struct point from, int dx, int dy)
{
    struct point to = from;
    to.x += dx;
    to.y += dy;

    return to;
}

uint32_t next_serial(void)
{
    static uint32_t serial = 100;

    return ++serial;
}

void put_big_endian(uint8_t *out, uint32_t value)
{
    out[0] = value >> 24;
    out[1] = value >> 16;
    out[2] = value >> 8;
    out[3] = value;
}

uint32_t get_big_endian(const uint8_t *in)
{
    return (uint32_t)in[0] << 24 | (uint32_t)in[1] << 16 | (uint32_t)in[2] << 8 | in[3];
}

uint32_t read_two(const uint8_t *in)
{
    return get_big_endian(in) ^ get_big_endian(in + 4);
}

uint8_t remember(uint8_t value)
{
    static uint8_t at;
    uint8_t old = scratch_bytes[at];

    scratch_bytes[at] = value;
    at = (at + 1) % sizeof(scratch_bytes);

    return old;
}

void swap_bytes(uint8_t *left, uint8_t *right)
{
    uint8_t held = *left;
    *left = *right;
    *right = held;
}

int split(int value, int *tens, int *ones)
{
    if (!tens || !ones)
        return -1;

    *tens = value / 10;
    *ones = value % 10;

    return 0;
}
