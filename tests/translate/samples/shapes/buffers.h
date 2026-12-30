#ifndef BUFFERS_H
#define BUFFERS_H
#include <stdint.h>
#include <stdbool.h>
#define LINE_SIZE 32

struct point {
    int16_t x, y;
};

typedef struct {
    char text[LINE_SIZE];
    uint8_t used;
    struct point place;
    bool is_full;
} line_t;

void line_reset(line_t *line);
bool line_add(line_t *line, char letter);
int line_copy(uint8_t *target, const line_t *line, int room);
struct point move_point(struct point from, int dx, int dy);
uint32_t next_serial(void);
extern uint32_t line_total;
#endif
