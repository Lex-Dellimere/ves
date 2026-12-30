#include "uart.h"

#define RING_SIZE 64

static volatile uint8_t ring[RING_SIZE];
static volatile uint32_t head;
static volatile uint32_t tail;

void uart_init(uint32_t divider)
{
    RCC_APB2ENR |= 1u << 4;
    USART1->BRR = divider;
    USART1->CR1 = USART_CR1_UE | (1u << 5) | (1u << 3) | (1u << 2);
}

void uart_put(uint8_t byte)
{
    while (!(USART1->SR & USART_SR_TXE)) {
    }

    USART1->DR = byte;
}

bool uart_take(uint8_t *byte)
{
    if (head == tail) {
        return false;
    }

    *byte = ring[tail % RING_SIZE];
    tail++;

    return true;
}

void USART1_IRQHandler(void)
{
    if (USART1->SR & USART_SR_RXNE) {
        ring[head % RING_SIZE] = (uint8_t) USART1->DR;
        head++;
    }
}
