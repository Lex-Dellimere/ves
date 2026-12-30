#include <stdint.h>

static int16_t half_of(int16_t value)
{
    return value / 2;
}

int32_t with_a_call(int16_t value)
{
    int32_t found = 0;

    if (-20 != (half_of(value) & 52))
        found = value;

    return found;
}

int32_t in_a_choice(int16_t value)
{
    return -5 < (half_of(value) & 7) ? 7 : 8;
}

int32_t below_a_name(int16_t value, int32_t limit)
{
    return limit < (half_of(value) & 7) ? 7 : 8;
}

int32_t mask_first(int16_t value)
{
    return (half_of(value) & 0xF0) >= -1 ? value : 3;
}

int32_t with_a_flip(int16_t value, int8_t other)
{
    return (half_of(value) ^ other) == -3 ? value : 3;
}

int32_t of_two_calls(int16_t value)
{
    return (half_of(value) & 12) == (half_of(value) & -4) ? 1 : 2;
}

int32_t masked_and_shifted(int16_t value)
{
    return -9 < ((half_of(value) & 7) << 2) ? 1 : 2;
}

int32_t masked_in_a_switch(int16_t value)
{
    switch (half_of(value) & 7) {
    case -1:
        return 9;
    case 2:
        return 5;
    default:
        return 1;
    }
}
