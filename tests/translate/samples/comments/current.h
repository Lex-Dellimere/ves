/*
 * current.h: current measurement of the pump driver
 * Copyright (c) 2019 Example Pumps
 */
#ifndef CURRENT_H
#define CURRENT_H

#include <stdint.h>

/** What the supervisor thinks of the pump. */
typedef enum {
    PUMP_OFF,       /* no gate signal */
    PUMP_RUNNING,   /* current above 200 mA */
    PUMP_BLOCKED    /* see the bench notes of 2019-03-04 */
} pump_t;

/**
 * @brief  Returns milliamps. Call at 1 kHz, not from the ISR!
 * @param  raw  counts of the ADC
 * @retval milliamps
 */
int32_t current_read(uint16_t raw);

pump_t current_judge(int32_t milliamps);

#endif /* CURRENT_H */
