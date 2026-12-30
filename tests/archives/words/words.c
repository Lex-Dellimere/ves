#include <stddef.h>
#include <stdint.h>

static const uint16_t steps[5] = {3, 500, 7000, 11, 65535};
static uint32_t (*chosen)(uint32_t);
static uint8_t room[300];
uint32_t started = 77;

static uint32_t twice(uint32_t value) { return value * 2; }
static uint32_t less(uint32_t value) { return value - 9; }
static uint32_t (*const both[2])(uint32_t) = {twice, less};

uint32_t vendor_sum(uint32_t first, uint32_t second) { return first + second + started++; }
uint32_t vendor_step(uint32_t at) { return steps[at % 5]; }
void vendor_choose(uint32_t which) { chosen = both[which & 1]; }
uint32_t vendor_run(uint32_t value) { return chosen(value); }

uint32_t vendor_crc(const uint8_t *data, size_t size) {
    uint32_t crc = 0xFFFFFFFF;
    for (size_t at = 0; at < size; at++) {
        crc ^= data[at];
        for (int bit = 0; bit < 8; bit++) crc = (crc >> 1) ^ (0xEDB88320 & -(crc & 1));
    }
    return ~crc;
}

void vendor_fill(uint8_t *data, size_t size, uint8_t with) {
    for (size_t at = 0; at < size; at++) data[at] = with + at;
}

int32_t vendor_many(int8_t a, uint16_t b, int32_t c, uint32_t d, int16_t e, uint8_t f, int32_t g,
                    int8_t h, uint32_t i) {
    return a + 3 * b + 5 * c + 7 * d + 11 * e + 13 * f + 17 * g + 19 * h + 23 * i;
}

int8_t vendor_low(int32_t value) { return (int8_t)value; }
uint8_t vendor_byte(uint32_t value) { return (uint8_t)value; }
int16_t vendor_half(int32_t value) { return (int16_t)value; }
uint16_t vendor_upper(uint32_t value) { return value >> 16; }
_Bool vendor_is_odd(uint32_t value) { return value & 1; }

uint32_t vendor_aligned(void) {
    volatile uint64_t held = 1;
    return (uint32_t)((uintptr_t)&held & 7);
}

void vendor_split(uint32_t value, uint16_t *low, uint16_t *high) {
    *low = value;
    *high = value >> 16;
}

struct sample { uint8_t kind; uint32_t value; uint16_t count; };
uint32_t vendor_weigh(const struct sample *held) {
    return held->kind * 1000000u + held->value * 100u + held->count;
}

uint32_t vendor_keep(uint32_t at, uint8_t value) {
    room[at % 300] += value;
    return room[at % 300];
}
