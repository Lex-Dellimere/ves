/* Draws the inputs and prints the answers of a comparison, as compare_tools.ves does in Ves. */
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/time.h>
#include <sys/wait.h>
#include <unistd.h>

#define MICROSECONDS_FOR_A_ROUND 300000
#define MICROSECONDS_AFTER_ENDLESS_ROUNDS 20000
#define ENDLESS_ROUNDS_WITH_PATIENCE 4

static uint32_t compare_dice;
static uint64_t compare_hash;
static bool compare_is_hashed;
static volatile uint32_t *compare_round;

#define COMPARE_AT(type, address) (*(volatile type *)(uintptr_t)(address))
#define COMPARE_U8(address) COMPARE_AT(uint8_t, address)
#define COMPARE_I8(address) COMPARE_AT(int8_t, address)
#define COMPARE_U16(address) COMPARE_AT(uint16_t, address)
#define COMPARE_I16(address) COMPARE_AT(int16_t, address)
#define COMPARE_U32(address) COMPARE_AT(uint32_t, address)
#define COMPARE_I32(address) COMPARE_AT(int32_t, address)
#define COMPARE_U64(address) COMPARE_AT(uint64_t, address)
#define COMPARE_I64(address) COMPARE_AT(int64_t, address)
#define COMPARE_F32(address) COMPARE_AT(float, address)
#define COMPARE_F64(address) COMPARE_AT(double, address)

/* A place of up to 32 bits that starts at some bit of the byte at this address. */
#define COMPARE_BITS(address, front, width) \
    (((volatile struct __attribute__((packed)) { \
        uint64_t : (front); \
        uint64_t part : (width); \
    } *)((uintptr_t)(address)))->part)

static const uint32_t compare_edges[12] = {
    0, 1, 2, 0x7F, 0x80, 0xFF, 0x7FFF, 0x8000, 0xFFFF, 0x7FFFFFFF, 0x80000000, 0xFFFFFFFF
};

static uint32_t compare_roll(void)
{
    compare_dice ^= compare_dice << 13;
    compare_dice ^= compare_dice >> 17;
    compare_dice ^= compare_dice << 5;

    return compare_dice;
}

static uint32_t compare_below(uint32_t count)
{
    return compare_roll() % count;
}

static uint64_t compare_pick(void)
{
    uint32_t kind = compare_below(8);
    uint64_t high;

    switch (kind) {
    case 3:
        return compare_edges[compare_below(12)];
    case 4:
        return 0 - (uint64_t)compare_below(17);
    case 5:
        return 0x20 + compare_below(0x5F);
    case 6:
    case 7:
        high = compare_roll();

        return (high << 32) | compare_roll();
    default:
        return compare_below(17);
    }
}

static uint8_t compare_pick_letter(void)
{
    static const char marks[8] = " -+.,:xA";
    uint32_t kind = compare_below(4);

    switch (kind) {
    case 0:
    case 1:
        return (uint8_t)('0' + compare_below(10));
    case 2:
        return (uint8_t)marks[compare_below(8)];
    default:
        return (uint8_t)(0x20 + compare_below(0x5F));
    }
}

static uint8_t compare_pick_byte(uint32_t round)
{
    if (round & 1) {
        return compare_pick_letter();
    }

    return (uint8_t)compare_pick();
}

static float compare_pick_float(void)
{
    uint32_t kind = compare_below(4);

    switch (kind) {
    case 0:
        return (float)compare_below(17);
    case 1:
        return -(float)compare_below(4096) / 8.0f;
    case 2:
        return (float)compare_below(65536) / 256.0f;
    default:
        return (float)(int32_t)compare_roll() / 1024.0f;
    }
}

static void compare_start(uint32_t function, uint32_t round)
{
    compare_dice = function * 7919u + round * 104729u + 1u;
    compare_roll();
    compare_roll();
    printf("c %u", round);
}

static void compare_say_big(uint64_t value)
{
    if (compare_is_hashed) {
        compare_hash = (compare_hash ^ value) * 0x100000001B3u;
    } else {
        printf(" %llu", (unsigned long long)value);
    }
}

static void compare_say(int64_t value)
{
    if (compare_is_hashed || value >= 0) {
        compare_say_big((uint64_t)value);
    } else {
        printf(" -%llu", 0 - (unsigned long long)value);
    }
}

static void compare_say_float(float value)
{
    uint32_t held;

    memcpy(&held, &value, sizeof(held));
    compare_say_big(held);
}

static void compare_say_double(double value)
{
    uint64_t held;

    memcpy(&held, &value, sizeof(held));
    compare_say_big(held);
}

static void compare_begin_hash(void)
{
    compare_hash = 0xCBF29CE484222325u;
    compare_is_hashed = true;
}

static void compare_end_hash(void)
{
    compare_is_hashed = false;
    compare_say_big(compare_hash);
}

static void compare_end_line(void)
{
    printf("\n");
    fflush(stdout);
}

static void compare_begin_answer(void)
{
    printf("a");
}

const char *__asan_default_options(void)
{
    return "symbolize=0:detect_leaks=0";
}

const char *__ubsan_default_options(void)
{
    return "symbolize=0";
}

/* Stands for a function that Ves needs no call for. */
void compare_nothing(void)
{
}

/* Puts plain memory at the addresses of a device, which stands for its registers. */
static void compare_lend(uint32_t address, uint32_t size)
{
    uint32_t page = 4096;
    uint32_t first = address / page * page;
    uint32_t end = (address + size + page - 1) / page * page;
    int access = PROT_READ | PROT_WRITE;
    int kind = MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED_NOREPLACE;

    for (uint32_t place = first; place < end; place += page) {
        mmap((void *)(uintptr_t)place, page, access, kind, -1, 0);
    }
}

static void compare_limit_time(int microseconds)
{
    struct itimerval limit = {{0, 0}, {0, microseconds}};

    setitimer(ITIMER_PROF, &limit, NULL);
}

/* Runs these rounds in one process, up to the first that has no defined answer. */
static bool compare_run_process(
    void (*run_case)(uint32_t),
    uint32_t first,
    uint32_t last,
    int microseconds
)
{
    int ending = 0;
    pid_t child = fork();

    if (child == 0) {
        for (uint32_t round = first; round <= last; round++) {
            *compare_round = round;
            compare_limit_time(microseconds);
            run_case(round);
        }

        _exit(0);
    }

    if (child < 0 || waitpid(child, &ending, 0) < 0) {
        exit(1);
    }

    if (!WIFEXITED(ending) || WEXITSTATUS(ending) != 0) {
        printf("n\n");
        fflush(stdout);
    }

    return !WIFSIGNALED(ending);
}

/* A function that keeps values between calls starts each round in a new process. */
static void compare_run_rounds(
    void (*run_case)(uint32_t),
    uint32_t first,
    uint32_t last,
    bool keeps_values
)
{
    uint32_t endless_rounds = 0;
    int microseconds = MICROSECONDS_FOR_A_ROUND;
    int access = PROT_READ | PROT_WRITE;

    compare_round = mmap(NULL, sizeof(*compare_round), access, MAP_SHARED | MAP_ANONYMOUS, -1, 0);

    if (compare_round == MAP_FAILED) {
        exit(1);
    }

    for (uint32_t round = first; round <= last; round = *compare_round + 1) {
        uint32_t end = keeps_values ? round : last;

        if (!compare_run_process(run_case, round, end, microseconds)) {
            endless_rounds++;
        }

        if (endless_rounds == ENDLESS_ROUNDS_WITH_PATIENCE) {
            microseconds = MICROSECONDS_AFTER_ENDLESS_ROUNDS;
        }
    }
}
