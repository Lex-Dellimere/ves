// Confirms a result from a value in double, from glibc's vector functions or exact arithmetic.
#ifndef QUICK_CONFIRM_H
#define QUICK_CONFIRM_H

#include <math.h>
#include <stdint.h>

#define QUICK_PI 3.14159265358979323846
#define QUICK_TOP 2147483647.0
#define QUICK_BOTTOM (-2147483648.0)

static inline double clamp_value(double value, double low, double high) {
    return value < low ? low : value > high ? high : value;
}

// value is the true value in units of the result with an error below far / 4.
static inline int is_confirmed(
    double value,
    double apart,
    double low,
    double high,
    int64_t got
) {
    double far = fabs(value) * 0x1p-48 + apart;
    double under = clamp_value(rint(value - far), low, high);
    double over = clamp_value(rint(value + far), low, high);
    double given = (double)(int32_t)got;

    return under == over && under == given && got == (int64_t)(int32_t)got;
}

#endif
