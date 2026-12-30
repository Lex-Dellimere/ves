#include <stdint.h>
#include <stdio.h>
uint32_t vendor_first(uint32_t);
uint32_t vendor_second(uint32_t);

int main(void) {
    unsigned first = vendor_first(5);
    unsigned second = vendor_second(6);
    unsigned third = vendor_first(7);
    printf("%u %u %u \n", first, second, third);
}
