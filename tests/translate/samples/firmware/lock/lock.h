#ifndef LOCK_H
#define LOCK_H

#include <stdint.h>
#include <stdbool.h>

/* A frame of a door lock on a serial line. */
typedef struct {
    uint8_t kind : 3;
    uint8_t is_last : 1;
    uint8_t retries : 4;
    uint16_t node : 11;
    uint16_t : 0;
    uint32_t serial : 20;
    bool is_urgent : 1;
    uint32_t : 3;
    uint32_t left : 8;
    uint8_t length;
} frame_t;

typedef struct {
    volatile uint32_t mode : 2;
    volatile uint32_t speed : 4;
    volatile uint32_t : 2;
    volatile uint32_t is_on : 1;
    volatile uint32_t divider : 16;
    volatile uint32_t status;
    volatile uint16_t data;
} radio_t;

#define RADIO ((radio_t *) 0x40013000)

void frame_start(frame_t *frame, uint32_t kind, uint32_t node, uint32_t serial);
bool frame_retry(frame_t *frame);
int frame_room(const frame_t *frame);
void radio_start(uint32_t speed, uint32_t divider);
uint32_t radio_speed(void);
bool radio_send(const frame_t *frame);

#endif
