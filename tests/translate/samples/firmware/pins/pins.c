#include <stdint.h>
#include <stdbool.h>

#define DR_REG_GPIO_BASE 0x60091000
#define REG_READ(address) (*(volatile uint32_t *)(address))
#define REG_WRITE(address, value) (*(volatile uint32_t *)(address)) = (value)
#define REG_SET_BIT(address, bits) (*(volatile uint32_t *)(address)) |= (bits)
#define GPIO_OUT_W1TS_REG (DR_REG_GPIO_BASE + 0x8)
#define GPIO_OUT_W1TC_REG (DR_REG_GPIO_BASE + 0xC)
#define GPIO_IN_REG (DR_REG_GPIO_BASE + 0x3C)
#define GPIO_FUNC0_OUT_SEL_CFG_REG(pin) (DR_REG_GPIO_BASE + 0x554 + (pin) * 4)

void pin_set(int pin, bool high)
{
    REG_WRITE(high ? GPIO_OUT_W1TS_REG : GPIO_OUT_W1TC_REG, 1u << pin);
}

bool pin_get(int pin)
{
    return (REG_READ(GPIO_IN_REG) >> pin) & 1;
}

void pin_route(int pin, uint32_t signal)
{
    REG_WRITE(GPIO_FUNC0_OUT_SEL_CFG_REG(pin & 31), signal);
}

uint32_t pulse_in(int pin)
{
    uint32_t count = 0;

    while (pin_get(pin)) {
        count++;
    }

    return count;
}
