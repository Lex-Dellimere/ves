#pragma once
#include <stdbool.h>
#include <stdint.h>

#define RING_SIZE 16

typedef struct {
    uint8_t items[RING_SIZE];
    uint8_t head;
    uint8_t tail;
    uint32_t lost;
} ring_t;

void ring_clear(ring_t *ring);
bool ring_put(ring_t *ring, uint8_t item);
bool ring_get(ring_t *ring, uint8_t *item);
uint8_t ring_count(const ring_t *ring);
