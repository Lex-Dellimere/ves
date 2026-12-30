#include "shared.h"
#include <string.h>

const scale_t default_scales[LEVEL_COUNT] = {
    [LEVEL_LOW] = {.gain = 3, .offset = -10, .shift = 1},
    [LEVEL_MIDDLE] = {.gain = 100, .shift = 4},
    {7, 1000, 0},
};

channel_t channels[4];

int32_t apply_scale(const scale_t *scale, int32_t raw)
{
    return ((raw * scale->gain) >> (scale->shift & 7)) + scale->offset;
}

int16_t channel_push(channel_t *channel, int16_t sample)
{
    int32_t total = 0;

    channel->history[channel->next++ & 7] = sample;

    for (size_t i = 0; i < ARRAY_LENGTH(channel->history); ++i)
        total += channel->history[i];

    return total / 8;
}

void channels_reset(void)
{
    for (int i = 0; i < 4; i++) {
        channel_t *channel = &channels[i];
        memset(channel, 0, sizeof(*channel));
        channel->scale = default_scales[i % LEVEL_COUNT];
        channel->level = (enum level)(i % LEVEL_COUNT);
    }
}

int32_t channel_read(uint8_t number, int16_t sample)
{
    if (number >= 4)
        return -1;

    channel_t *channel = &channels[number];
    int16_t smooth = channel_push(channel, sample);

    return clamp_to(apply_scale(&channel->scale, smooth), -5000, 5000);
}

int count_levels(enum level wanted)
{
    int found = 0;

    for (unsigned i = 0; i < ARRAY_LENGTH(channels); i++)
        found += channels[i].level == wanted;

    return found;
}
