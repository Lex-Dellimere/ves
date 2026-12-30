/* Values at the ends of their types, and conditions that never change. */
#include <stdbool.h>
#include <stdint.h>

static unsigned asked;

static bool ask(unsigned value)
{
    asked += value;

    return value > 3;
}

uint64_t choose_through_unsigned(int value, bool is_wanted)
{
    return is_wanted ? value : 7u;
}

uint64_t choose_a_sum(uint16_t one, int two, int three)
{
    return one > 9 ? one * two - (two + three) : three;
}

uint64_t shift_a_wide_sum(int64_t value, int16_t step, int count)
{
    return (value / 2 + step) >> (count & 7);
}

int64_t divide_the_lowest(int64_t value, int64_t by)
{
    if (by == 0 || (value == INT64_MIN && by == -1)) {
        return UINT32_C(3000000000);
    }

    return value / by;
}

int compare_a_truth(unsigned value, unsigned places)
{
    return (value > 9) < (value >> (places & 31));
}

int skip_what_never_holds(uint8_t value, unsigned count)
{
    int spare = count * 3;
    int unread = spare;

    if (value > 255 || count < 0) {
        return spare;
    }

    return value + 1;
}

unsigned ask_for_its_effect(unsigned value)
{
    if (ask(value) && false) {
        return 1;
    }

    return ask(value + 1) || true ? asked : 0;
}

int shift_up_to_the_sign(int value, unsigned places)
{
    return (value & 1) << (places & 31);
}

unsigned take_the_settled_side(uint16_t value)
{
    return (sizeof(int) == 4 ? value : value * 2) % 65536 + (1 ? 65535 & 31 : value);
}

uint32_t mask_with_a_truth(int64_t value, bool is_set)
{
    value -= 1 & is_set;

    return value;
}

int keep_the_type_of_a_choice(int value)
{
    return value < (1 ? 1000 : 4000000000u);
}

int leave_before_the_end(int value)
{
    int unread = value;

    if (value > 5) {
        return value;
        unread++;
    } else {
        return 3;
    }

    unread += 2;
    return unread;
}

uint8_t divide_a_choice(int value, uint64_t other)
{
    return (other ? 128 ^ value : value) / (other | 1);
}

uint8_t take_the_rest_of_a_choice(int value, uint64_t other)
{
    return (other > 9 ? value : 3) % (other | 1);
}

bool compare_a_sum_that_ends_in_a_type(int64_t value, bool is_set)
{
    return value + (is_set && value > 3) < 127;
}

int64_t invert_a_wrapping_sum(uint32_t one, uint32_t other)
{
    int64_t value = one;

    return ~(value * other);
}

int64_t invert_twice(int64_t value)
{
    return ~(value * 4) != 0 ? ~(value & 0xFFFF) : -(~value);
}
