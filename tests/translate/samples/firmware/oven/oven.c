#include <stdint.h>
#include <stdbool.h>

#define GPIO_BASE 0x40020000u
#define GPIO_IDR (*(volatile uint32_t *)(GPIO_BASE + 0x10))
#define GPIO_BSRR (*(volatile uint32_t *)(GPIO_BASE + 0x18))
#define MAGNETRON (1u << 3)
#define LAMP (1u << 4)
#define DOOR (1u << 0)

typedef enum { IDLE, HEATING, PAUSED, DONE } oven_state;

typedef struct {
    oven_state state;
    uint32_t left_ms;
    uint8_t power;
} oven_t;

static oven_t oven;

static bool door_is_closed(void)
{
    return (GPIO_IDR & DOOR) != 0;
}

static void set_magnetron(bool on)
{
    GPIO_BSRR = on ? MAGNETRON : MAGNETRON << 16;
}

void oven_start(uint32_t seconds, uint8_t power)
{
    if (door_is_closed() && power <= 10) {
        oven.left_ms = seconds * 1000u;
        oven.power = power;
        oven.state = HEATING;
    }
}

void oven_tick(void)
{
    switch (oven.state) {
    case HEATING:
        if (!door_is_closed()) {
            set_magnetron(false);
            oven.state = PAUSED;
            break;
        }
        set_magnetron(oven.left_ms % 1000u < oven.power * 100u);
        if (--oven.left_ms == 0) {
            set_magnetron(false);
            oven.state = DONE;
        }
        break;
    case PAUSED:
        if (door_is_closed()) {
            oven.state = HEATING;
        }
        break;
    default:
        break;
    }
}
