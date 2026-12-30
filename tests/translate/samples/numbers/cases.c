#include <stdint.h>

int by_word(uint32_t word)
{
    switch (word % 5 - 3) {
    case -3:
        return 1;
    case 0xFFFFFFFE:
        return 2;
    case -1:
    case 0:
    case 1:
        return 3;
    default:
        return 0;
    }
}

int by_byte(uint8_t value)
{
    switch (value) {
    case 300:
        return 1;
    case 'a' ... 'z':
        return 2;
    case -1:
        return 4;
    default:
        return 0;
    }
}

int by_small(int8_t value)
{
    switch (value) {
    case -128 ... -5:
        return 1;
    case 0x80:
        return 2;
    default:
        return 0;
    }
}

int by_long(int64_t value)
{
    switch (value % 3 * 5000000000LL) {
    case -5000000000LL:
        return 1;
    case 5000000000LL:
        return 2;
    default:
        return 0;
    }
}

int by_run(int value)
{
    switch (value % 6) {
    case -1:
    case 0:
    case 1:
        return 1;
    case 0x80000000:
        return 2;
    default:
        return 0;
    }
}
