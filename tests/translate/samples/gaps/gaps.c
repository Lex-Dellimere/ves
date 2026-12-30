#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#define PIN_MODE(pin) (*(volatile uint32_t *)(0x40000100 + (pin) * 4))

struct link {
    int value;
    struct link *next; /* gap: a pointer that is kept has no counterpart in Ves */
};

union word {
    uint32_t whole;
    uint8_t bytes[4];
};

typedef struct {
    unsigned ready : 1;
    signed speed : 3; /* gap: a field of some bits with a sign, or of more than 32, has */
    uint32_t count;
} flags_t;

typedef int (*handler_t)(int);

static struct link *first_link; /* gap: a pointer that is kept has no counterpart in Ves */
static handler_t handler; /* gap: a function that is kept as a value has no */
static volatile int ticks;

int plain(int value)
{
    return value / 3;
}

int add_link(int value)
{
    struct link *held = malloc(sizeof(*held)); /* gap: memory from the heap has no counterpart in */

    if (!held)
        return -1;

    held->value = value; /* gap: memory from the heap has no counterpart in Ves */
    held->next = first_link; /* gap: a pointer that is kept has no counterpart in Ves */
    first_link = held; /* gap: a pointer that is kept has no counterpart in Ves */

    return 0;
}

uint32_t read_mode(int pin)
{
    return PIN_MODE(pin); /* gap: a register at a worked out address needs a limit, such as pin */
}

void lend_memory(void)
{
    *(volatile uint32_t *)0x40000200 = (uint32_t)(uintptr_t)&ticks; /* gap: a device is given */
}

uint8_t low_byte(uint32_t value)
{
    union word held; /* gap: a union has no counterpart in Ves */
    held.whole = value;

    return held.bytes[0];
}

int use_flags(flags_t *flags)
{
    flags->ready = 1;
    flags->count++;

    return flags->speed; /* gap: a field of some bits with a sign, or of more than 32, has */
}

int run_handler(int value)
{
    return handler ? handler(value) : 0; /* gap: a function that is kept as a value has no */
}

void tick_handler(void)
{
    ticks++;
}

int wait_ticks(void)
{
    int start = ticks;

    while (ticks == start) { /* gap: this loop waits for something outside it, which a reaction */
    }

    return ticks;
}

int retry(int value)
{
again:
    value -= 3;

    if (value > 10)
        goto again; /* gap: a jump back or out of two loops has to be rebuilt */

    return value;
}

int leave_early(const uint8_t *data, int count)
{
    int result = -1;

    if (count < 2)
        goto end;

    if (data[0] == data[1])
        goto end;

    result = data[0] - data[1];

end:
    return result;
}

uint32_t length_of(const char *text)
{
    return strlen(text); /* gap: this line calls strlen, which is not in this folder */
}

int uses_gap(int value)
{
    return add_link(value) + plain(value);
}

void assembly(void)
{
    __asm__ volatile("nop"); /* gap: assembly has to be written for Ves by hand */
}

float half(double value)
{
    return value * 0.5;
}

uint8_t *find_byte(uint8_t *data, int count, uint8_t wanted) /* gap: a pointer that is kept has */
{
    for (int i = 0; i < count; i++)
        if (data[i] == wanted)
            return &data[i];

    return NULL;
}

uint8_t read_found(uint8_t *data, int count)
{
    uint8_t *found = find_byte(data, count, 7); /* gap: nothing says which list this pointer */

    return *found; /* gap: nothing says which list this pointer points into */
}

typedef struct {
    uint16_t kind;
    uint16_t size;
    uint32_t sum;
} packet_t;

uint32_t add_octets(const uint8_t *octets, uint32_t count)
{
    uint32_t sum = 0;

    for (uint32_t i = 0; i < count; i++)
        sum += octets[i];

    return sum;
}

void seal_packet(packet_t *packet)
{
    packet->sum = add_octets((const uint8_t *)packet, 4); /* gap: this line sees data as another */
}

uint32_t add_words(uint32_t *words)
{
    return add_octets((const uint8_t *)words, 16); /* gap: this line sees data as another type */
}

uint16_t read_kind(const uint8_t *octets)
{
    const packet_t *packet = (const packet_t *)octets; /* gap: this line sees data as another */

    return packet->kind; /* gap: this line sees data as another type */
}

float read_float(uint32_t word)
{
    return *(float *)&word; /* gap: this line sees data as another type, so join or split its */
}

void clear_packet(packet_t *packet)
{
    memset((uint8_t *)packet, 0, sizeof(*packet));
}

static uint64_t square_of(uint32_t word)
{
    ticks++;

    return (uint64_t)word * word;
}

int is_square_below(uint32_t word)
{
    return square_of(word) < 0; /* gap: this comparison never changes, so take it out and keep */
}
