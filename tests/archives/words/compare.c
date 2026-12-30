#include <stddef.h>
#include <stdint.h>
#include <stdio.h>

struct sample { uint8_t kind; uint32_t value; uint16_t count; };
uint32_t vendor_sum(uint32_t, uint32_t);
uint32_t vendor_step(uint32_t);
void vendor_choose(uint32_t);
uint32_t vendor_run(uint32_t);
uint32_t vendor_crc(const uint8_t *, size_t);
void vendor_fill(uint8_t *, size_t, uint8_t);
int32_t vendor_many(int8_t, uint16_t, int32_t, uint32_t, int16_t, uint8_t, int32_t, int8_t, uint32_t);
int8_t vendor_low(int32_t);
uint8_t vendor_byte(uint32_t);
int16_t vendor_half(int32_t);
uint16_t vendor_upper(uint32_t);
_Bool vendor_is_odd(uint32_t);
uint32_t vendor_aligned(void);
void vendor_split(uint32_t, uint16_t *, uint16_t *);
uint32_t vendor_weigh(const struct sample *);
uint32_t vendor_keep(uint32_t, uint8_t);

static void number(long long value) { printf("%ld \n", (long)value); }
static void whole(uint32_t value) { printf("%lu \n", (unsigned long)value); }

static uint32_t deeper(uint32_t first, uint32_t second) {
    uint32_t held = vendor_aligned();
    return held + vendor_step(first + second) + vendor_aligned();
}

int main(void) {
    whole(vendor_sum(3, 4));
    whole(vendor_sum(0xFFFFFFF0, 2));
    for (int at = 0; at < 5; at++) whole(vendor_step(at));
    vendor_choose(0);
    whole(vendor_run(50));
    vendor_choose(1);
    whole(vendor_run(50));
    uint8_t bytes[9] = {'1', '2', '3', '4', '5', '6', '7', '8', '9'};
    whole(vendor_crc(bytes, 9));
    vendor_fill(bytes, 8, 250);
    for (int at = 0; at < 9; at++) whole(bytes[at]);
    number(vendor_many(-100, 60000, -20000, 50000, -30000, 250, -9, -8, 4000));
    const int values[10] = {0, 127, 128, 200, 255, 32767, 32768, 40000, 65535, 70000};
    for (int at = 0; at < 10; at++) {
        number(vendor_low(values[at]));
        number(vendor_byte(values[at]));
        number(vendor_half(values[at]));
        number(vendor_upper((uint32_t)values[at] * 40000u));
        printf("%s \n", vendor_is_odd(values[at]) ? "true" : "false");
    }
    uint16_t low = 1, high = 2;
    vendor_split(0x12345678, &low, &high);
    number(low);
    number(high);
    struct sample held = {7, 1234, 56};
    whole(vendor_weigh(&held));
    for (int at = 0; at < 4; at++) whole(vendor_keep(at % 2, 200));
    whole(vendor_aligned());
    whole(deeper(4, 5));
    uint32_t kept[3] = {4, 5, 6};
    for (int at = 0; at < 3; at++) kept[at] += deeper(4, kept[at]);
    whole(kept[0] + kept[1] + kept[2]);
}
