#include "uart.h"

int main(void)
{
    uint8_t byte;

    uart_init(0x8B);
    uart_put('>');

    while (1) {
        if (uart_take(&byte)) {
            uart_put(byte);
        }
    }
}
