#include "crc.h"

static const uint8_t weights[4] = {1, 2, 4, 8};

/* The usual CRC of Modbus's cousin. */
uint16_t crc16(const uint8_t *data, size_t length)
{
    uint16_t crc = CRC_START;

    for (size_t i = 0; i < length; i++) {
        crc ^= (uint16_t)data[i] << 8;
        for (int bit = 0; bit < 8; bit++) {
            if (crc & 0x8000)
                crc = (crc << 1) ^ CRC_POLY;
            else
                crc <<= 1;
        }
    }
    return crc;
}

uint32_t sum(const uint8_t *data, size_t length)
{
    uint32_t total = 0;
    while (length--) {
        total += *data++;
    }
    return total;
}

uint8_t count_ones(uint32_t value)
{
    uint8_t count = 0;
    while (value) {
        value &= value - 1;
        count++;
    }
    return count;
}

int32_t average(const int16_t *samples, int count)
{
    int32_t total = 0;
    int i;

    if (samples == NULL || count <= 0)
        return 0;
    for (i = 0; i < count; ++i)
        total += samples[i] * weights[i & 3];
    return total / count;
}
