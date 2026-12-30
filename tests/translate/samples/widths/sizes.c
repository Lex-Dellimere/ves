#include <stddef.h>
#include <stdint.h>
#include <limits.h>
struct pair { char letter; long value; };
unsigned long size_long(void) { return sizeof(long); }
unsigned long size_pointer(void) { return sizeof(char *) + sizeof(size_t); }
unsigned long size_pair(void) { return sizeof(struct pair); }
long times(int a) { long b = a; return b * 100000; }
long lowest(void) { return LONG_MIN; }
unsigned long highest(void) { return ULONG_MAX; }
long shifted(unsigned char places) { return 1L << (places & 31); }
size_t count(const uint8_t *data, size_t length) { size_t total = 0; for (size_t i = 0; i < length; i++) { total += data[i]; } return total; }
