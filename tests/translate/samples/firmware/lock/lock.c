#include "lock.h"

static frame_t last_frame = {.kind = 5, .is_last = 1, .node = 0x7FF, .length = 3};

void frame_start(frame_t *frame, uint32_t kind, uint32_t node, uint32_t serial)
{
    frame->kind = kind;
    frame->is_last = 0;
    frame->retries = 3;
    frame->node = node + 1;
    frame->serial = serial;
    frame->is_urgent = kind == 7;
    frame->left = 0xFF;
    frame->length = 0;
}

bool frame_retry(frame_t *frame)
{
    if (frame->retries == 0) {
        return false;
    }

    frame->retries--;
    frame->left += 7;
    frame->serial ^= 0x155555;
    frame->node <<= 1;
    last_frame = *frame;

    return true;
}

int frame_room(const frame_t *frame)
{
    return frame->retries - 8 < 0 ? frame->serial - frame->node : frame->left * 2 - 600;
}

void radio_start(uint32_t speed, uint32_t divider)
{
    RADIO->is_on = 0;
    RADIO->mode = 2;
    RADIO->speed = speed;
    RADIO->divider = divider - 1;
    RADIO->is_on = 1;
}

uint32_t radio_speed(void)
{
    return 16000000u / (RADIO->divider + 1) >> RADIO->speed;
}

bool radio_send(const frame_t *frame)
{
    if (!RADIO->is_on || (RADIO->status & 1)) {
        return false;
    }

    RADIO->data = frame->kind | frame->is_last << 3 | frame->node << 4;
    RADIO->data = last_frame.serial & 0xFFFF;

    return true;
}
