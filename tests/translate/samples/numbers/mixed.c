#include "shared.h"

int8_t narrow(int32_t value)
{
    int8_t small = value;
    small += 100;
    small >>= 1;

    return small;
}

uint16_t wide_shift(uint8_t a, uint8_t b)
{
    uint16_t both = a << 8 | b;
    both += a * b;
    both = both << 1 | both >> 15;

    return both;
}

int compare_all(int8_t a, uint8_t b, int16_t c, uint32_t d)
{
    int result = 0;

    if (a < b) result |= 1;
    if (a < d) result |= 2;
    if (c < d) result |= 4;
    if (a == c) result |= 8;
    if (b - 1 < 0) result |= 16;
    if (d - 1 > 0) result |= 32;
    if (-1 < (int)d) result |= 64;

    return result;
}

int32_t shift_signed(int32_t value, uint8_t count)
{
    return value >> (count & 31);
}

uint32_t subtract(uint16_t a, uint16_t b)
{
    uint32_t difference = a - b;

    return difference / 3;
}

float mean(const float *values, int count)
{
    float total = 0;

    for (int i = 0; i < count; i++)
        total += values[i];

    return count > 0 ? total / count : 0.0f;
}

int32_t to_steps(float degrees)
{
    if (degrees > 10000.0f || degrees < -10000.0f)
        return 0;

    return (int32_t)(degrees * 11.375f + 0.5f);
}

uint32_t hash_words(const uint32_t words[], size_t count)
{
    uint32_t hash = 2166136261u;

    for (size_t i = count; i-- > 0;) {
        hash ^= words[i];
        hash *= 16777619;
    }

    return hash;
}

int64_t long_mix(int64_t a, uint32_t b, int16_t c)
{
    return (a >> 3) + (int64_t)b * c - (a & 0xFF);
}

uint64_t big_sum(uint64_t a, uint64_t b)
{
    return a + b * 3 + (a > b);
}

int matrix_trace(int matrix[3][3])
{
    int total = 0;

    for (int i = 0; i < 3; i++)
        total += matrix[i][i] % 1000;

    return total;
}

bool is_leap(uint16_t year)
{
    return (year % 4 == 0 && year % 100 != 0) || year % 400 == 0;
}

int truth_sum(int a, int b, int c)
{
    return (a > b) + (b > c) * 2 + !a;
}

uint8_t parity(uint8_t value)
{
    value ^= value >> 4;
    value ^= value >> 2;
    value ^= value >> 1;

    return value & 1;
}

int32_t divide(int32_t a, int32_t b)
{
    return b ? a / b + a % b : 0;
}

uint8_t to_percent(double share)
{
    if (!(share >= 0.0 && share <= 1.0))
        return 255;

    return share * 100.0;
}

int64_t far_apart(int64_t a, int64_t b)
{
    int64_t apart = a - b;

    return apart < 0 ? -apart : apart;
}

uint64_t rotate_big(uint64_t value, unsigned count)
{
    count &= 63;

    return count ? value << count | value >> (64 - count) : value;
}

uint32_t average_big(uint64_t total, uint32_t count)
{
    return count ? (uint32_t)(total / count) : 0;
}
