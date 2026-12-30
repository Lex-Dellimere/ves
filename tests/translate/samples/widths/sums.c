#include <stddef.h>
#include <stdint.h>
long first_of(const long *list, size_t count, long wanted) {
    for (size_t i = 0; i < count; i++) { for (size_t j = i + 1; j < count; j++) { if (list[i] + list[j] == wanted) return (long)i; } }
    return -1;
}
unsigned long down(unsigned long n) { unsigned long total = 0; while (n > 0) { total += n & 1; n >>= 1; } return total; }
size_t back(const uint8_t *data, size_t count) { size_t odd = 0; for (size_t i = count; i-- > 0;) { odd += data[i] & 1; } return odd; }
size_t strides(const uint8_t *data, size_t count) { size_t odd = 0; for (size_t i = 0; i + 1 < count; i += 2) { odd += data[i]; } return odd; }
ptrdiff_t apart(const uint8_t *data, size_t count) { const uint8_t *end = data + count; return end - data; }
long upto(long n) { long total = 0; for (long i = 0; i < (n & 63); i++) total += i; return total; }
int up_to(int n) { int total = 0; for (int i = 0; i < (n & 63); i++) total += i; return total; }
long long uplong(long long n) { long long total = 0; for (long long i = 0; i < (n & 63); i++) total += i; return total; }
