#include <stdint.h>

typedef enum { DRIVE_OFF, DRIVE_SLOW = 4, DRIVE_FAST } drive_mode_t;
typedef struct { int32_t left; int32_t right; } pair_t;
typedef struct { pair_t wanted; pair_t sum; drive_mode_t mode; uint8_t marks[4]; } motor_t;
typedef struct { uint8_t count; } state_t;

motor_t last_motor;
static state_t state;

void drive_step(motor_t *motor, int32_t left, int32_t right)
{
    motor->sum.left += left - motor->wanted.left;
    motor->sum.right += right - motor->wanted.right;
    motor->marks[1]++;
    state.count++;

    if (motor->mode == DRIVE_SLOW)
        motor->sum.left /= 2;
}

drive_mode_t drive_next(drive_mode_t mode)
{
    switch (mode) {
    case DRIVE_OFF:
        return DRIVE_SLOW;
    case DRIVE_SLOW:
        return DRIVE_FAST;
    default:
        return DRIVE_OFF;
    }
}

uint8_t drive_count(void)
{
    return state.count;
}
