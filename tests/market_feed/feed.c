#include <immintrin.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <stdint.h>

enum { RING_SIZE = 4096 };

typedef struct {
    uint64_t id;
    uint64_t time_and_side;
    char stock[8];
    uint32_t shares;
    uint32_t price;
} Order;

typedef struct {
    _Alignas(64) _Atomic uint64_t head;
    _Alignas(64) _Atomic uint64_t tail;
    _Alignas(64) Order slots[RING_SIZE];
} Ring;

typedef struct {
    Ring *ring;
    uint64_t next;
} Feed;

static uint64_t load_big(const uint8_t *bytes, int count)
{
    uint64_t value = 0;

    while (count-- > 0) {
        value = value << 8 | *bytes++;
    }

    return value;
}

static void decode(Order *order, const uint8_t *body)
{
    const __m256i layout = _mm256_setr_epi8(
        14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1, -1, 15,
        4, 5, 6, 7, 8, 9, 10, 11, 3, 2, 1, 0, 15, 14, 13, 12
    );
    __m256i fields = _mm256_loadu_si256((const __m256i *)(body + 4));

    _mm256_store_si256((__m256i *)order, _mm256_shuffle_epi8(fields, layout));
}

bool feed_receive(Feed *feed, const uint8_t *packet, const uint8_t *end)
{
    Ring *ring = feed->ring;
    uint64_t head = atomic_load(&ring->head);
    uint64_t limit = atomic_load(&ring->tail) + RING_SIZE;
    uint64_t sequence = load_big(packet + 10, 8);
    uint64_t last = sequence + load_big(packet + 18, 2);
    const uint8_t *body = packet + 22;

    for (; sequence <= feed->next && feed->next < last && body <= end; sequence += 1) {
        int length = load_big(body - 2, 2);

        if (length > end - body || head == limit) break;

        bool is_new = sequence == feed->next;
        bool is_order = length == 36 && body[0] == 'A';

        if (is_new && is_order) decode(&ring->slots[head++ % RING_SIZE], body);

        feed->next += is_new;
        body += length + 2;
    }

    atomic_store_explicit(&ring->head, head, memory_order_release);

    return feed->next >= last;
}
