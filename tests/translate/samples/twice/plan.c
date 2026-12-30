#include <stdint.h>

typedef enum { DRIVE_OFF, DRIVE_SLOW = 4, DRIVE_FAST } drive_mode_t;
typedef struct { int32_t left; int32_t right; } pair_t;
typedef struct { pair_t wanted; pair_t sum; drive_mode_t mode; uint8_t marks[4]; } motor_t;
typedef struct { uint16_t rounds; uint16_t stops; } state_t;

static state_t state;

int32_t plan_width(const motor_t *motor)
{
    return motor->mode == DRIVE_FAST ? motor->sum.right - motor->sum.left : 0;
}

extern motor_t last_motor;
void drive_step(motor_t *motor, int32_t left, int32_t right);
drive_mode_t drive_next(drive_mode_t mode);

int32_t plan_run(int32_t left, int32_t right)
{
    motor_t motor = { { 1, 2 }, { 0, 0 }, DRIVE_OFF, { 0 } };

    motor.mode = drive_next(motor.mode);
    drive_step(&motor, left, right);
    motor.mode = drive_next(motor.mode);
    state.rounds++;

    return plan_width(&motor) + motor.marks[1] + state.rounds;
}

int32_t plan_last(void)
{
    last_motor.wanted.left = 3;
    last_motor.mode = drive_next(DRIVE_SLOW);

    return last_motor.mode + last_motor.sum.left;
}
