#ifndef UART_H
#define UART_H
#include <stdint.h>
#include <stdbool.h>

#define __IO volatile

typedef struct {
    __IO uint32_t SR;
    __IO uint32_t DR;
    __IO uint32_t BRR;
    __IO uint32_t CR1;
    uint32_t RESERVED[2];
    __IO uint16_t GTPR;
    uint16_t RESERVED1;
} USART_TypeDef;

#define PERIPH_BASE 0x40000000UL
#define USART1_BASE (PERIPH_BASE + 0x00011000UL)
#define USART1 ((USART_TypeDef *) USART1_BASE)
#define RCC_APB2ENR (*(volatile uint32_t *)0x40023844)

#define USART_SR_RXNE (1UL << 5)
#define USART_SR_TXE (1UL << 7)
#define USART_CR1_UE (1UL << 13)

void uart_init(uint32_t divider);
void uart_put(uint8_t byte);
bool uart_take(uint8_t *byte);
#endif
