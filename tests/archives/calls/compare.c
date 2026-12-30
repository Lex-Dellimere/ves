#include <stdio.h>
#include <stdint.h>
#include <stddef.h>
uint32_t vendor_sum(uint32_t, uint32_t); uint32_t vendor_table(uint32_t); uint32_t vendor_calls(void);
uint32_t vendor_started(uint32_t); uint32_t vendor_letter(uint32_t, uint32_t); uint32_t vendor_scaled(uint32_t);
uint32_t vendor_crc(const uint8_t *, size_t); void vendor_fill(uint8_t *, size_t, uint8_t);
int64_t vendor_many(int8_t, uint16_t, int32_t, uint64_t, int16_t, uint8_t, int64_t, int32_t, uint32_t);
int8_t vendor_low(int32_t); int16_t vendor_half(int32_t); int32_t vendor_minus(int32_t); _Bool vendor_is_odd(uint32_t);
uint32_t vendor_aligned(void); void vendor_split(uint32_t, uint16_t *, uint16_t *);
static uint32_t deeper(uint32_t a, uint32_t b) { return vendor_aligned() + vendor_sum(a, b) + vendor_aligned(); }
#define U(x) printf("%llu \n", (unsigned long long)(x))
#define I(x) printf("%lld \n", (long long)(x))
int main(void) {
    U(vendor_sum(3, 4)); U(vendor_sum(0xFFFFFFFF, 2));
    for (int i = 0; i < 4; i++) U(vendor_table(i));
    U(vendor_calls()); U(vendor_started(5)); U(vendor_started(6)); U(vendor_letter(2, 1));
    U(vendor_scaled(40)); U(vendor_scaled(40));
    uint8_t bytes[9] = "123456789"; U(vendor_crc(bytes, 9)); vendor_fill(bytes, 8, 250);
    for (int i = 0; i < 9; i++) U(bytes[i]);
    I(vendor_many(-100, 60000, -2000000000, 5000000000, -30000, 250, -9, -8, 4000000000));
    I(vendor_low(200)); I(vendor_half(40000)); I(vendor_minus(77));
    printf("%s %s \n", vendor_is_odd(7) ? "true" : "false", vendor_is_odd(8) ? "true" : "false");
    uint16_t low = 1, high = 2; vendor_split(0x12345678, &low, &high); U(low); U(high);
    U(vendor_aligned()); U(deeper(4, 5));
    uint32_t k[3] = {4, 5, 6}; for (int i = 0; i < 3; i++) k[i] += deeper(4, k[i]); U(k[0] + k[1] + k[2]);
}
