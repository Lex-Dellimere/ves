// The pairs that wait to be judged, and the chosen ones that each function adds to them.
#pragma once

#include <stddef.h>
#include <stdint.h>

typedef struct {
    uint64_t *pairs;
    size_t count;
    size_t space;
} PairList;

extern PairList listed;

void add_pair(uint32_t first, uint32_t second);

// Adds the pair and its swap, each with all four choices of signs.
void add_signed_pairs(uint32_t first, uint32_t second);

// Exits with code 2 when the file does not open or holds a bad line.
void add_listed_file(const char *path);
void add_edge_pairs(void);
void add_right_triangles(void);
void add_length_near_ties(void);
void add_angle_near_ties(int amount);
void add_small_quotients(void);
