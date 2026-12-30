#pragma once
#include <stdint.h>
#include <stdbool.h>
#include <stddef.h>

#define ARRAY_LENGTH(list) (sizeof(list) / sizeof((list)[0]))
#define MIN(a, b) ((a) < (b) ? (a) : (b))
#define MAX(a, b) ((a) > (b) ? (a) : (b))
#define BIT(n) (1u << (n))
#define FLAG_READY BIT(0)
#define FLAG_ERROR BIT(3)

enum level { LEVEL_LOW, LEVEL_MIDDLE, LEVEL_HIGH, LEVEL_COUNT };

typedef enum {
    OPTION_NONE = 0,
    OPTION_FAST = 1,
    OPTION_SAFE = 2,
    OPTION_LOUD = 4
} option_t;

typedef struct {
    int32_t gain;
    int32_t offset;
    uint8_t shift;
} scale_t;

typedef struct {
    scale_t scale;
    int16_t history[8];
    uint8_t next;
    enum level level;
} channel_t;

extern const scale_t default_scales[LEVEL_COUNT];
extern channel_t channels[4];

static inline int32_t clamp_to(int32_t value, int32_t low, int32_t high)
{
    return MIN(MAX(value, low), high);
}

int32_t apply_scale(const scale_t *scale, int32_t raw);
int16_t channel_push(channel_t *channel, int16_t sample);
