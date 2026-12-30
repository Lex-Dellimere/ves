#ifndef CRC_H
#define CRC_H

#include <stddef.h>
#include <stdint.h>

#define CRC_START 0xFFFF
#define CRC_POLY  0x1021u
#define MAX(a, b) ((a) > (b) ? (a) : (b))

uint16_t crc16(const uint8_t *data, size_t length);
uint32_t sum(const uint8_t *data, size_t length);
uint8_t count_ones(uint32_t value);
int32_t average(const int16_t *samples, int count);

#endif
