// Compares a program's f32 results on pairs with the correctly rounded ones.
#include <stdio.h>

#include "cases.h"
#include "judge.h"
#include "random.h"
#include "report.h"
#include "settings.h"

static void judge_cases(void) {
    add_edge_pairs();
    judge_listed("edges");

    if (settings.is_length) {
        add_right_triangles();
        judge_listed("exact lengths and ties");
        add_length_near_ties();
        judge_listed("beside ties");
    } else {
        add_angle_near_ties(300000);
        judge_listed("beside ties");
        add_small_quotients();
        judge_listed("small quotients");
    }
}

int main(int argument_count, char **arguments) {
    setvbuf(stdout, NULL, _IOLBF, 0);

    int failure = read_pair_settings(argument_count, arguments);

    if (failure) {
        return failure;
    }

    if (runs.list) {
        add_listed_file(runs.list);
        judge_listed("the list");
    }

    if (runs.cases) {
        judge_cases();
    }

    if (runs.random_count) {
        judge_random_pairs();
    }

    print_total_summary();

    return tally.wrong != 0;
}
