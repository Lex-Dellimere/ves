#include <stdint.h>
#include <stddef.h>

static const uint32_t table[4] = {0x11, 0x2200, 0x330000, 0x44000000};
static uint32_t calls;
uint32_t started = 1000;
const char *const words[3] = {"zero", "one", "two"};
extern uint32_t scale(uint32_t value);
extern uint32_t limit;

uint32_t vendor_sum(uint32_t a, uint32_t b) { return a + b; }
uint32_t vendor_table(uint32_t at) { calls++; return table[at & 3]; }
uint32_t vendor_calls(void) { return calls; }
uint32_t vendor_started(uint32_t by) { started += by; return started; }
uint32_t vendor_letter(uint32_t word, uint32_t at) { return (uint8_t)words[word % 3][at]; }
uint32_t vendor_scaled(uint32_t value) { return scale(value) + limit; }

uint32_t vendor_crc(const uint8_t *data, size_t size) {
    uint32_t crc = 0xFFFFFFFF;
    for (size_t i = 0; i < size; i++) {
        crc ^= data[i];
        for (int k = 0; k < 8; k++) crc = (crc >> 1) ^ (0xEDB88320 & -(crc & 1));
    }
    return ~crc;
}

void vendor_fill(uint8_t *data, size_t size, uint8_t with) {
    for (size_t i = 0; i < size; i++) data[i] = with + i;
}

int64_t vendor_many(int8_t a, uint16_t b, int32_t c, uint64_t d, int16_t e, uint8_t f, int64_t g,
                    int32_t h, uint32_t i) {
    return a + 3 * (int64_t)b + 5 * (int64_t)c + 7 * (int64_t)d + 11 * e + 13 * f + 17 * g +
           19 * (int64_t)h + 23 * (int64_t)i;
}
int8_t vendor_low(int32_t value) { return (int8_t)value; }
int16_t vendor_half(int32_t value) { return (int16_t)value; }
int32_t vendor_minus(int32_t value) { return -value; }
_Bool vendor_is_odd(uint32_t value) { return value & 1; }
uint32_t vendor_aligned(void) {
    _Alignas(16) uint8_t held[16];
    __asm__ volatile("movaps %%xmm0, %0" : "=m"(held));
    return (uint32_t)((uintptr_t)held & 15);
}
void vendor_split(uint32_t value, uint16_t *low, uint16_t *high) { *low = value; *high = value >> 16; }
