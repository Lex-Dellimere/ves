#include <stdint.h>

static uint16_t calls;

static int16_t next_of(int16_t value)
{
    calls++;

    return value / 3;
}

int32_t never_below(int16_t value)
{
    int32_t found = 1;

    if ((uint8_t)next_of(value) < 0)
        found = 2;
    if ((uint8_t)(next_of(value) * next_of(2)) < 0)
        found += 4;
    if ((uint32_t)next_of(value) < 0)
        found += 8;

    return found + calls;
}

int32_t always_at_least(int16_t value)
{
    return ((uint8_t)next_of(value) >= 0 ? 5 : 6) + calls;
}

int32_t outside_a_byte(int16_t value, int32_t other)
{
    int32_t found = 1;

    if ((uint8_t)next_of(value) < 256)
        found = 2;
    if (other > 3 || (int8_t)next_of(value) < 200)
        found += 4;
    if (other > 3 && (uint8_t)next_of(value) < 0)
        found += 8;
    if (next_of(value) < 100000)
        found += 16;

    return found + calls;
}

int32_t kept_as_a_value(int16_t value)
{
    int32_t found = (uint8_t)next_of(value) < 0;

    return found + calls;
}

int32_t number_first(int16_t value)
{
    int32_t found = 1;

    if (0 > (uint8_t)next_of(value))
        found = 2;
    if (0xFFFFFFFFu >= (uint32_t)next_of(value))
        found += 4;
    if (-1 == (uint8_t)next_of(value))
        found += 8;
    if ((uint32_t)-1 != (uint16_t)next_of(value))
        found += 16;

    return found + calls;
}

int32_t beside_a_long(int16_t value)
{
    int32_t found = 1;

    if ((uint64_t)next_of(value) > 0xFFFFFFFFFFFFFFF0ull)
        found = 2;
    if ((uint16_t)next_of(value) < 0xFFFFFFFFFFFFFFF0ull)
        found += 4;

    return found + calls;
}
