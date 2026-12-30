#include <stdint.h>

#define BE16(p) ((uint16_t)(((uint16_t)(p)[0] << 8) | (p)[1]))
#define FIRST_WORD 4

typedef enum { FIRST, SECOND, THIRD, FOURTH } stage_t;

typedef struct {
    stage_t stage;
    uint8_t length;
    uint8_t frame[64];
} port_t;

void take_byte(port_t *port, uint8_t byte)
{
    switch (port->stage) {
    case FIRST:
        port->length = 0;
    case SECOND:
        port->length += byte;
        break;
    case THIRD:
    case FOURTH:
    default:
        break;
    }
}

uint32_t name_stage(const port_t *port)
{
    uint32_t name = 7;

    switch (port->stage) {
    default:
    case FOURTH:
        name = 1;
        break;
    case FIRST:
        name += 2;
    case SECOND:
    case THIRD:
        name += 3;
        break;
    }

    return name;
}

static uint32_t add_up(const uint8_t *data, uint8_t length)
{
    uint32_t total = 0;

    for (uint8_t i = 0; i < length; i++)
        total += data[i];

    return total;
}

static uint32_t add_twice(const uint8_t *data, uint8_t length)
{
    return add_up(data, length) * 2;
}

uint32_t add_frame_and_reply(port_t *port, uint8_t *reply)
{
    reply[0] = 1;

    return add_twice(port->frame, 8) + add_twice(reply, 3);
}

uint16_t read_word(const port_t *port)
{
    return BE16(&port->frame[2]);
}

uint16_t read_first_word(const port_t *port)
{
    return BE16(port->frame + FIRST_WORD);
}

uint16_t read_word_at(const port_t *port, uint8_t place)
{
    return place < 62 ? BE16(&port->frame[place]) : 0;
}

uint16_t read_word_before(const port_t *port)
{
    const uint8_t *end = &port->frame[0x20];

    return BE16(end - 2);
}

uint32_t add_tail(const port_t *port, uint8_t length)
{
    return length <= 60 ? add_up(port->frame + length + 2, 2) + *(port->frame + 1 + 1) : 0;
}

void put_word(port_t *port, uint16_t value)
{
    uint8_t *out = port->frame + 6;

    out[0] = (uint8_t)(value >> 8);
    *(out + 1) = (uint8_t)value;
    (port->frame + 8)[1] = 5;
}
