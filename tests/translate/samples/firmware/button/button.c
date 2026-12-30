#include <stdint.h>
#include <stdbool.h>

typedef struct {
    volatile uint32_t CTRL;
    volatile uint32_t LOAD;
    volatile uint32_t VAL;
    volatile const uint32_t CALIB;
} SysTick_Type;

typedef struct {
    volatile uint32_t ISER[8];
    uint32_t RESERVED0[24];
    volatile uint32_t ICER[8];
} NVIC_Type;

#define SCS_BASE (0xE000E000UL)
#define SysTick ((SysTick_Type *) (SCS_BASE + 0x0010UL))
#define NVIC ((NVIC_Type *) (SCS_BASE + 0x0100UL))
#define EXTI_PR (*(volatile uint32_t *) 0x40013C14)

enum { EXTI0_IRQn = 6 };

static volatile uint32_t ticks;
static volatile uint32_t presses;

void clock_start(uint32_t load)
{
    SysTick->LOAD = load - 1;
    SysTick->VAL = 0;
    SysTick->CTRL = 7;
    NVIC->ISER[EXTI0_IRQn >> 5] = 1u << (EXTI0_IRQn & 31);
}

void SysTick_Handler(void)
{
    ticks++;
}

void EXTI0_IRQHandler(void)
{
    EXTI_PR = 1;
    presses++;
    __asm volatile ("dsb sy");
}

uint32_t take_presses(void)
{
    uint32_t count;

    __disable_irq();
    count = presses;
    presses = 0;
    __enable_irq();
    __DMB();

    return count;
}

uint32_t left_in_turn(void)
{
    return SysTick->VAL;
}

int main(void)
{
    uint32_t total = 0;

    clock_start(16000);

    for (;;) {
        total += take_presses();

        if (total > 100) {
            total = 0;
            continue;
        }

        __WFI();
    }
}
