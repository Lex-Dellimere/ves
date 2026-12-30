/*
 * Copyright (c) 2019 Example Pumps
 */
#include "current.h"

/* ---------------- Filter ---------------- */

/* tau = 16 samples */
#define FILTER_SHIFT 4
#define UNUSED_LIMIT 900   /* the old board had a fuse */

#define SHUNT_OFFSET 11    // LSB, from the shunt amplifier
                           // measured at 25 °C

typedef struct {
    int32_t sum;       /* 16 times the mean */
    uint8_t count;     // samples so far
    /* nothing reads this yet */
} filter_t;

/* Filter of the only channel. */
static filter_t filter;

// Wiring of the shunt:
//
//   VBAT ---[ R ]---+--- pump
//                   |
//                  ADC
int32_t current_read(uint16_t raw)
{
    int32_t value = (int32_t)raw - SHUNT_OFFSET; /* 11 LSB, not 0 */

    /* The first samples only
       fill the filter. */
    if (filter.count < 16) {
        filter.count++;
    }

    filter.sum += value - (filter.sum >> FILTER_SHIFT);

    // "quoted" and """three""" and a \ backslash
    return filter.sum >> FILTER_SHIFT;
}

#if 0
/* an old way */
int32_t current_old(void) { return 0; }
#endif

pump_t current_judge(int32_t milliamps)
{
    if (milliamps > 4000) {   /* rotor locked */
        return PUMP_BLOCKED;
    }

    return milliamps > 200 ? PUMP_RUNNING : PUMP_OFF;
}

/* end of file */
