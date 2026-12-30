#include "ring.h"
#include <string.h>

void ring_clear(ring_t *ring)
{
    memset(ring, 0, sizeof(*ring));
}

bool ring_put(ring_t *ring, uint8_t item)
{
    uint8_t next = (ring->head + 1) % RING_SIZE;

    if (next == ring->tail) {
        ring->lost++;
        return false;
    }
    ring->items[ring->head] = item;
    ring->head = next;
    return true;
}

bool ring_get(ring_t *ring, uint8_t *item)
{
    if (ring->head == ring->tail)
        return false;
    *item = ring->items[ring->tail];
    ring->tail = (ring->tail + 1) % RING_SIZE;
    return true;
}

uint8_t ring_count(const ring_t *ring)
{
    return (uint8_t)(ring->head - ring->tail) & (RING_SIZE - 1);
}
