#include "drivers/ring.h"
#include "crc.h"

typedef enum { STATE_IDLE, STATE_LENGTH, STATE_DATA, STATE_CHECK } state_t;

struct packet {
    state_t state;
    uint8_t length;
    uint8_t at;
    uint8_t data[32];
};

static struct packet packet;
static uint32_t errors;
static ring_t incoming;

static int digit_of(char c)
{
    switch (c) {
    case '0': case '1': case '2': case '3': case '4':
    case '5': case '6': case '7': case '8': case '9':
        return c - '0';
    case 'a':
    case 'A':
        return 10;
    default:
        break;
    }
    return -1;
}

int parse_number(const char *text, int *value)
{
    int sign = 1;
    int found = 0;

    while (*text == ' ')
        text++;
    if (*text == '-') {
        sign = -1;
        text++;
    }
    for (; *text; text++) {
        int digit = digit_of(*text);
        if (digit < 0)
            break;
        *value = *value * 10 + digit;
        found = 1;
    }
    *value *= sign;
    return found;
}

int packet_take(uint8_t byte)
{
    switch (packet.state) {
    case STATE_IDLE:
        if (byte == 0x7E) {
            packet.state = STATE_LENGTH;
            packet.at = 0;
        }
        break;
    case STATE_LENGTH:
        if (byte == 0 || byte > sizeof(packet.data)) {
            errors++;
            packet.state = STATE_IDLE;
            break;
        }
        packet.length = byte;
        packet.state = STATE_DATA;
        break;
    case STATE_DATA:
        packet.data[packet.at++] = byte;
        if (packet.at == packet.length)
            packet.state = STATE_CHECK;
        break;
    case STATE_CHECK:
        packet.state = STATE_IDLE;
        if ((uint8_t)crc16(packet.data, packet.length) == byte)
            return packet.length;
        errors++;
        break;
    }
    return 0;
}

uint32_t packet_errors(void) { return errors; }

void collect(uint8_t byte)
{
    if (!ring_put(&incoming, byte))
        errors += 1;
}
