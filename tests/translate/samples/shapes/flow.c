#include "shared.h"

int skip_fives(int limit)
{
    int total = 0, i = 0;

    if (limit > 300)
        limit = 300;

    do {
        i++;
        if (i % 5 == 0)
            continue;
        if (i > 200)
            break;
        total += i;
    } while (i < limit);

    return total;
}

int nested_break(const uint8_t *data, int count)
{
    int groups = 0;

    for (int i = 0; i < count; i++) {
        switch (data[i] & 3) {
        case 0:
            continue;
        case 1:
            groups++;
            break;
        case 2:
            groups += 2;
            /* fall through */
        default:
            groups *= 3;
            groups &= 0xFFFF;
            if (groups > 1000)
                goto out;
        }

        groups ^= i;
    }

out:
    return groups;
}

int order_of_steps(int a, int b)
{
    int x = a & 15, y = b & 15;
    int z = x++ + ++y;

    x += y--, z -= x;
    x = y = z;

    return x * 100 + y * 10 + (z > 0 ? x : -y);
}

unsigned copy_text(char *target, const char *source, unsigned size)
{
    unsigned count = 0;

    if (size == 0)
        return 0;

    while (count + 1 < size && (target[count] = source[count]) != 0)
        count++;

    target[count] = '\0';

    return count;
}

int text_length(const char *text)
{
    const char *at = text;

    while (*at)
        at++;

    return at - text;
}

int32_t read_signed(const char *text)
{
    int sign = 1;
    int32_t value = 0;

    while (*text == ' ')
        text++;

    if (*text == '-' || *text == '+')
        sign = *text++ == '-' ? -1 : 1;

    while (*text >= '0' && *text <= '9')
        value = value * 10 + (*text++ - '0');

    return sign * value;
}

void write_hex(char *out, uint32_t value)
{
    static const char digits[] = "0123456789abcdef";

    for (int shift = 28; shift >= 0; shift -= 4)
        *out++ = digits[(value >> shift) & 0xF];

    *out = 0;
}

uint32_t both(uint32_t flags, option_t options)
{
    if (flags & FLAG_READY && !(flags & FLAG_ERROR))
        return options & (OPTION_FAST | OPTION_SAFE) ? 2 : 1;

    return !!(flags & ~(FLAG_READY | FLAG_ERROR));
}

int fibonacci(int n)
{
    return n < 2 ? n : n > 20 ? -1 : fibonacci(n - 1) + fibonacci(n - 2);
}

int middle_default(int value)
{
    switch (value) {
    case 1:
        value = 5;
    default:
        value++;
    case 3:
        value *= 2;
        break;
    case 4:
        return 44;
    }

    return value;
}

int count_denied(int left, int right)
{
    int count = 0;

    if (!(left < right))
        count += 1;

    if (!(left <= right))
        count += 2;

    if (!(left > right))
        count += 4;

    if (!(left >= right))
        count += 8;

    if (!(left == right))
        count += 16;

    if (!(left != right))
        count += 32;

    return count;
}

#define HAS_FILTER 1

int pick(int value)
{
    if (HAS_FILTER)
        return value / 2;
    return value;
}

int never_low(uint8_t value)
{
    if (value < 256)
        return value;
    else
        value = 3;
}

int by_bits(int value)
{
    if ((uint8_t)~49 & 64)
        return value + 1;
}

uint8_t compare_names(uint8_t round, uint8_t given_0)
{
    return round ^ given_0;
}

uint8_t answer(uint8_t value)
{
    return value + 1;
}

uint8_t round(uint8_t value)
{
    return value & 0xF0;
}

uint8_t given_0(uint8_t value)
{
    return answer(value) ^ round(value);
}
