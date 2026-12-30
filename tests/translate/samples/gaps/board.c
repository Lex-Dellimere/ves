#include "board.h"
#include "stm32f4xx_hal.h"

static volatile uint32_t tick_count;
extern UART_HandleTypeDef huart2; /* gap: this line uses a type that nothing in this folder */

void SysTick_Handler(void)
{
    tick_count++;
}

uint32_t millis(void)
{
    return tick_count;
}

void board_init(void)
{
    GPIOA->MODER |= 1 << 10;
    SYSTICK_LOAD = 16000 - 1;
}

void led_toggle(void)
{
    GPIOA->ODR ^= 1u << 5;
}

void wait_for(uint32_t span)
{
    uint32_t start = millis();

    while (millis() - start < span) { /* gap: this loop waits for something outside it, which a */
    }
}

int send_byte(uint8_t byte)
{
    return HAL_UART_Transmit(&huart2, &byte, 1, 100); /* gap: this line calls HAL_UART_Transmit, */
}
