#include "board.h"
#include <stdio.h>

typedef struct {
    float kp, ki, kd;
    float sum;
    float last;
} pid_state_t;

static pid_state_t motor = {1.5f, 0.1f, 0.0f, 0, 0};

float pid_step(pid_state_t *pid, float wanted, float measured, float seconds)
{
    float error = wanted - measured;
    float slope = 0;

    pid->sum += error * seconds;

    if (pid->sum > 100.0f)
        pid->sum = 100.0f;
    else if (pid->sum < -100.0f)
        pid->sum = -100.0f;

    if (seconds > 0)
        slope = (error - pid->last) / seconds;

    pid->last = error;

    return pid->kp * error + pid->ki * pid->sum + pid->kd * slope;
}

int main(void)
{
    uint32_t last = 0;

    board_init();

    while (1) {
        if (millis() - last >= 500) {
            last = millis();
            led_toggle();
            printf("%f\n", pid_step(&motor, 10, 2, 0.5f)); /* gap: this line calls printf */
        }
    }
}

int next_even(int value)
{
    for (;;) {
        if (value % 2 == 0)
            return value;

        value++;
    }
}

void serve(void)
{
    for (;;) { /* gap: an endless loop has to become a reaction of a reactor */
        led_toggle();
    }
}
