#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef enum { RED, GREEN = 5, BLUE } color_t;

int32_t mix(uint8_t small, int16_t middle, uint32_t large)
{
    return small * middle + (int32_t)(large >> 4);
}

uint32_t rotate_left(uint32_t value, unsigned count)
{
    count &= 31;

    return (value << count) | (value >> ((32 - count) & 31));
}

int compare_mixed(int left, unsigned right)
{
    return left < right ? 1 : left == right ? 0 : -1;
}

int16_t saturate(int32_t value)
{
    if (value > 32767)
        return 32767;
    else if (value < -32768)
        return -32768;
    return value;
}

uint8_t swap_halves(uint8_t value)
{
    return value << 4 | value >> 4;
}

int32_t divide_round(int32_t value, int32_t divisor)
{
    if (divisor == 0)
        return 0;

    if (value < 0)
        return (value - divisor / 2) / divisor;

    return (value + divisor / 2) / divisor;
}

const uint16_t weights[4] = {1, 10, 100, 1000};

uint32_t weigh(const uint8_t digits[4])
{
    uint32_t total = 0;

    for (int i = 0; i < 4; i++)
        total += digits[i] * weights[i];

    return total;
}

int name_length(color_t color, int extra)
{
    int length = 0;

    switch (color) {
    case RED:
        length = 3;
        break;
    case GREEN:
        length += 1;
        /* fall through */
    case BLUE:
        length += 4;
        break;
    default:
        length = -1;
    }

    return length + extra % 7;
}

uint32_t classify(uint32_t value)
{
    switch (value) {
    case 0:
    case 1:
        return 10;
    case 2: {
        uint32_t twice = value * 2;
        return twice;
    }
    case 0x20 ... 0x7E:
        return 30;
    default:
        break;
    }

    return ~value;
}

float smooth(float before, float sample, float share)
{
    return before + share * (sample - before);
}

int64_t multiply_long(int32_t left, int32_t right)
{
    return (int64_t)left * right;
}

uint8_t negate(uint8_t value)
{
    return -value;
}

int distance(int left, int right)
{
    return abs(left - right);
}
