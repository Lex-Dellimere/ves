// Replays a capture through feed_receive and writes what the Ves replay writes.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "feed.c"

static void write_state(bool is_caught_up, uint64_t head, uint64_t next)
{
    uint8_t flag = is_caught_up;

    fwrite(&flag, 1, 1, stdout);
    fwrite(&head, 8, 1, stdout);
    fwrite(&next, 8, 1, stdout);
}

static void take_orders(Ring *ring, unsigned count)
{
    uint64_t tail = atomic_load(&ring->tail);
    uint64_t head = atomic_load_explicit(&ring->head, memory_order_acquire);

    while (count > 0 && tail < head) {
        fwrite(&ring->slots[tail % RING_SIZE], sizeof(Order), 1, stdout);
        tail += 1;
        count -= 1;
    }

    atomic_store_explicit(&ring->tail, tail, memory_order_release);
}

int main(int argc, char **argv)
{
    if (argc != 2) {
        return 1;
    }

    FILE *file = fopen(argv[1], "rb");

    if (file == NULL) {
        return 1;
    }

    static uint8_t capture[16 << 20];
    size_t size = fread(capture, 1, sizeof(capture), file);

    fclose(file);

    Ring *ring = aligned_alloc(64, sizeof(Ring));

    memset(ring, 0, sizeof(Ring));

    Feed feed = { .ring = ring, .next = 1 };
    bool (*volatile receive)(Feed *, const uint8_t *, const uint8_t *) = feed_receive;
    size_t place = 0;

    while (place + 4 <= size) {
        unsigned packet_size = capture[place] | capture[place + 1] << 8;
        unsigned taken = capture[place + 2] | capture[place + 3] << 8;
        size_t start = place + 4;

        if (packet_size < 1 || packet_size > 9000 || packet_size > size - start) {
            break;
        }

        const uint8_t *packet = capture + start;
        bool is_caught_up = receive(&feed, packet, packet + packet_size);

        write_state(is_caught_up, atomic_load(&ring->head), feed.next);
        take_orders(ring, taken);
        place = start + packet_size;
    }

    return 0;
}
