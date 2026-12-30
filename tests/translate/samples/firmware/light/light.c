#include <stdint.h>

#define GPIOA_BASE 0x40020000UL
#define GPIOA_MODER (*(volatile uint32_t *)(GPIOA_BASE + 0x00))
#define GPIOA_BSRR (*(volatile uint32_t *)(GPIOA_BASE + 0x18))
#define LED 5
#define USART1_SR (*(volatile uint32_t *)0x40011000)
#define USART1_DR (*(volatile uint32_t *)0x40011004)
#define USART1_CR1 (*(volatile uint32_t *)0x4001100C)

void HAL_Delay(uint32_t milliseconds);

static void put(uint8_t letter)
{
    while (!(USART1_SR & 0x80)) {
    }

    USART1_DR = letter;
}

int main(void)
{
    uint8_t turn = 'a';

    GPIOA_MODER |= 1u << (LED * 2);
    USART1_CR1 = 0x200C;

    while (1) {
        GPIOA_BSRR = 1u << LED;
        put(turn);
        HAL_Delay(50);
        GPIOA_BSRR = 1u << (LED + 16);
        put('-');
        HAL_Delay(150);
        turn++;
    }
}
