#ifndef BOARD_H
#define BOARD_H
#include <stdint.h>

typedef struct {
    volatile uint32_t MODER;
    volatile uint32_t ODR;
    volatile uint32_t IDR;
} GPIO_TypeDef;

#define GPIOA_BASE 0x40020000UL
#define GPIOA ((GPIO_TypeDef *)GPIOA_BASE)
#define SYSTICK_LOAD (*(volatile uint32_t *)0xE000E014)

#ifdef __cplusplus
extern "C" {
#endif

void board_init(void);
void led_toggle(void);
uint32_t millis(void);

#ifdef __cplusplus
}
#endif
#endif
