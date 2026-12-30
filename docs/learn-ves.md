# Ves 0.5, every feature

Every feature of Ves is shown below once, in the one form it has. You write only what the build
can’t work out. Every keyword is one word, and every operator is one or two symbols. The language
reference gives the grammar and every rule. Three marks carry every contract: ? is what must hold, !
is what a function promises about its result, and $ after a body holds how it is built, placed and
checked.

## First path

On x86-64 Linux, ./build.sh in the folder of Ves makes the compiler, build/ves. Put that folder
build on your PATH, and ves runs from anywhere.

Two small programs come first, and each needs only one reactor. They run on the Adafruit Feather
STM32F405 Express, whose board module names its LED and its console UART, as Chips and boards shows.
The build turns on each device’s clock and sets up each pin the board names before any reaction
runs, so no program writes a register address. ves new blinky FeatherF405 makes a project for this
board, and each listing takes the place of what is in its src/main.ves unless the text says more.
Some listings need an earlier one. Such a listing says that it goes on from the listing of Speed,
for example. Then copy the first listing that declares Speed into the same file, and what that one
goes on from. Blinky flips the red LED every 500 ms. A reactor is a part of a program that runs. It
owns the devices it names, its vars are what it remembers, and each on block runs when its event
comes.

```
reactor Blinky {
    owns led: Pin = Board::led
    var lit: bool = false

    on every 500ms {
        when lit {
            true -> GPIO::low(led)
            false -> GPIO::high(led)
        }

        lit = not lit
    }
}
```

In the project folder, ves build makes the program as build/program. ves run makes one for QEMU, an
emulator of the chip, as build/emulated and starts it. Blinky prints nothing there, and Ctrl+C ends
it. No steps for putting build/program on a board stand here, because nobody has tried them on a
Feather.

Echo sends back every byte the console receives, at 115200 bits per second. To try it, wire a serial
adapter for 3.3 volts to the pins TX (PB10), RX (PB11) and ground, with TX of one side on RX of the
other, and open it at 115200. The USART layout it writes to is under Registers.

```
reactor Echo {
    owns uart: USART = Board::console
    owns clock: Clock = apb1_clock

    on start {
        uart.baud = Clock::hertz(clock) / 115_200
        uart.control.receive = true
        uart.control.transmit = true
        uart.control.receive_interrupt = true
        uart.control.enable = true
    }

    on interrupt usart3 {
        when wait uart.status.received within 100 cycles {
            Done(_) -> uart.outgoing = uart.data
            Late -> Log::warn("no byte")
        }
    }
}
```

On the Feather the line of Log::warn goes to a debugger or to QEMU, so with the board alone nobody
sees it. On the Pico 2 it comes over the USB cable, and picocom /dev/ttyACM0 shows it. A program
that receives bytes by DMA into a ring is Console, under DMA.

## Values

A value is name: type = value, and it stays fixed unless declared with var, as a reactor’s state is.
A value outside a function always writes its type, and inside a body a name may leave it off when
the value already has a fixed type. A fixed value known at build time, such as limit, takes no
storage: the build puts it into each instruction that uses it, unless ref takes its address or its $
block names a region. That is how Ves does what a #define constant does in C. Values that differ
from board to board belong in the board module, and settings for the whole project in build.ves.
text is a byte string whose length is fixed at build time, and braces put in a value known at build
time, so banner is built before the image exists. Log is the one place where braces take a value at
run time.

```
limit: u16 = 1000
greeting: text = "ready"
banner: text = "limit {limit}"

reactor Ticker {
    var hits: u32 = 0

    on every 10ms {
        hits = hits +% 1
    }
}
```

## Types

Every new type is type Name: base, with an optional ? rule and an optional $ block. Types, choice
cases, layout states, reactors and modules start with a capital letter, and functions, values,
fields, parameters, ports, interrupts, units and frames with a small one. Built-in types such as u8,
text and addr keep small letters. Every name in a module is unique and none reuses a keyword.

A choice is written type Name: choice, then an optional ? rule, then -> and the type each value
resolves to, then its cases, one per line. -> gives a number for a choice of range cases, as Celsius
is, and the tag for any other choice. A case may fix its tag value, as Usable = 1 does, or be a
range, as Cold ? -40..-21 is. The build checks that range cases don’t overlap and that together they
cover the choice’s rule. A value of Celsius stays a plain number, as peak shows, and a when on it
names its cases as rows. A case carries at most one value, written like a field with any rule
inline, as Run: Speed under Packets, and a case that needs several values carries a record. Where the
fields of a record have one type, of names it once, as record of u8 does under The GPU. A type
may take types and build-time values in angle brackets, as Maybe\<T> and Pool\<Frame, 8>, while
cases keep round brackets. Each set of parameters is built into its own copy of the code, so
generics cost nothing at run time.

```
type Speed: u16 ? 0..4000

type Celsius: choice ? -40..125 -> i16 {
    Cold ? -40..-21
    Normal ? -20..85
    Hot ? 86..125
}

type SensorFault: choice -> u8 {
    Short
    Open
}

type MemoryKind: choice -> u32 {
    Usable = 1
    Reserved = 2
    Firmware = 4
}

type Gains: record {
    proportional: fraction16
    integral: fraction16
} ? integral <= proportional

type MemoryEntry: layout {
    base: u64 at byte 0
    length: u64 at byte 8
    kind: MemoryKind at byte 16
}

last_fault: SensorFault = Open
peak: Celsius = 90
gains: Gains = Gains { proportional = 0.5, integral = 0.25 }
```

Frame is a buffer for DMA, placed in a board’s sram.

```
type Frame: dma [u8; 64] $ {
    region sram
}
```

## Functions

A function is its name, its parameters, = and its result type, with no keyword in front. A body of
one expression goes after -> when the function has no $ block and the whole function fits on one
line of 100 columns or less. ves fmt uses braces for every other body, so a function whose signature
spans several lines always has braces.
This goes on from the listing of Speed above.

```
double(value: Speed) = u16 -> value * 2

split(word: u16) = (u8, u8) -> (word >> 8, wrap(word, u8))

record_hit(change counter: u32) = none {
    counter = counter +| 1
}

trimmed(copy entry: MemoryEntry) = MemoryEntry {
    entry.length = entry.length -| 4096

    entry
}

(high_byte, low_byte) = split(0x1234)
```

A function with no capability, no change parameter and no atomic value in its body can’t have an
effect, so the build marks it pure and can run it at build time. Log is the one exception: it writes
only to the debug trace, so it needs no capability and a function that calls it stays pure. A plain
parameter reads the caller’s value and never gets a copy of its own, whatever its size. copy gives
the function its own copy, so trimmed can shorten entry while the caller’s entry stays as it was.
change updates the caller’s value and take moves it, and only the signature says which. A linear
value, such as a device or a DMA frame, can’t be passed as copy. never as a result means the
function doesn’t return, and a never value fits wherever a value is expected.

## Rules

? means this must hold here. On a type it holds for every value, on a function it holds at every
call, and on a reactor it holds after every reaction.
This goes on from the listing of Celsius above.

```
type Percent: u8 ? 0..100
type Even: u16 ? value % 2 == 0

type Window: record {
    low: Celsius
    high: Celsius
} ? low <= high

ordered(earlier: u32, later: u32) = bool -> later >= earlier

elapsed(earlier: u32, later: u32) = u32 ? ordered(earlier, later) -> later - earlier
```

A range after ? means the value lies in it, and Percent::low and Percent::high give its ends. A
single value type’s rule names the value as value. A type or case built on another type keeps that
type’s rule and adds its own, so the case Run under Packets holds a Speed in 0..4000, and Run(5000)
stops the build.

? on a function is what the caller must make true, so it names only parameters. ! after the result
type is what the function promises, so it must name result, and the build proves it against the
body. A bare range after ! means the result lies in it, as a bare range after ? does on a type. A
range with fixed ends goes in the result type, so ! is only for what ties the result to the
parameters.

```
type Percent: u8 ? 0..100

midpoint(low: u32, high: u32) = u32 ? low <= high ! low..high -> low + ((high - low) / 2)

headroom(level: Percent) = Percent ! result + level == 100 -> 100 - level

middle: u32 = midpoint(20, 40)
```

## Numbers

Every result of + - * has an exact range worked out from its inputs, so a u8 plus a u8 is 0..510 and
a u8 minus a u8 is -255..255. A value must fit where it goes, and the build stops where it can’t
prove that. You narrow on purpose with a when that splits the range, or with wrap, clamp or as, and
/ needs a divisor proven not zero. +%, -% and *% wrap and +|, -| and *| saturate, keeping a value in
its own type, so rolled is 4 and held is 255.

```
type Speed: u16 ? 0..4000

tally: u8 = 250
rolled: u8 = tally +% 10
held: u8 = tally +| 10

rise(earlier: u8, later: u8) = u8 {
    when later >= earlier {
        true -> later - earlier
        false -> 0
    }
}

add_reading(total: u16, more: u16) = Maybe<u16> {
    when total + more {
        sum if sum <= 65535 -> Some(sum)
        _ -> Nothing
    }
}

wide: u32 = 300
checked: u16 = wide as u16
low_bits: u8 = wrap(wide, u8)
limited: Speed = clamp(wide, Speed)
signed: i32 = bits(wide, i32)

flags: u8 = 0x81
top_set: bool = (flags & 0x80) != 0
shifted: u8 = flags << 1
both: bool = top_set and (wide > 100)
```

Inside the true row of rise the build knows later is at least earlier, so later - earlier fits a u8.
add_reading finds out whether a sum fits a u16: the guard proves the range in its row, and the other
row takes every sum that is too big. A counter wraps on purpose, as hits does under Values, or
carries a rule and a reset. as checks the value fits, wrap keeps the low bits, clamp limits it to a
range rule, and bits reads the same bits as another type. A value whose range the build proves fits
needs none of them, whether it comes from an operator, a name or a call, so a Speed goes into an i16
as it is. A wrapping or saturating operator keeps the left operand’s type, works on integers,
fractions and fixed32, and stops the build when its operands differ in sign. << drops the bits it
shifts out, a range a..b includes both ends, and and, or and not join conditions. and and or never
mix without parentheses.

## Fractions, floats, units and freshness

fraction16 and fraction32 hold values from -1 up to 1, and fixed32 holds 16 integer and 16 fraction
bits. A sum of fractions gives fixed32. f32 and f64 run on the chip’s FPU, and through the library
where it has none, with the same bits. NaN and infinity lie outside every float range, so Angle
rejects them, and float maths has exact ranges like integer maths. Units and frames are checked at
build time and erased.

```
type Speed: u16 ? 0..4000

levels: [fraction16; 4] = [0.5, 0.25, -0.25, 0.75]
average_level: fraction16 = clamp(sum(levels) / 4, fraction16)

type Angle: f32 ? -180.0..180.0

turn(heading: Angle, by: Angle) = Angle -> clamp(heading + by, Angle)

unit rpm
unit m
unit s
frame body
frame world

target_speed: fixed32 of rpm = 1200

ground_speed(
    own: vector3 of m per s in body,
    wind: vector3 of m per s in body,
) = vector3 of m per s in body -> own +| wind

throttle(speed: fresh<Speed, 5ms>) = u16 -> speed / 4
```

own and wind are both seen from the body, so ground_speed adds them. A wind in world stops the
build until a Transform\<world, body> turns it. This goes on from the listing of levels above.

```
from_world(
    wind: vector3 of m per s in world,
    attitude: Transform<body, world>,
) = vector3 of m per s in body {
    Transform::turn(Transform::inverse(attitude), wind)
}
```

Transform::inverse gives the way back, from world to body. Transform::turn stops the build when the
vector lies in another frame than the rotation takes.

## Claims

$ after a body holds every claim and duty about how that declaration is built, placed, reached or
checked: public, vectorized, decreases, depth, cycles, stack, bytes, energy, naked, consteval and
region on functions, public, align, region, linear, release, sealed, open and kept on types, public,
zeroed, region, linear, little and the setting of a pin or a device on values, and priority, gap,
overrun, deadline, cycles, stack, bytes and energy on reactions. The build proves or checks each one
and stops if one fails, and an entry with no effect is an error. Deleting an entry never changes
what a call with the same arguments computes.
This goes on from the listing of Percent above.

```
scale(level: Percent, full: u16) = u16 ! 0..full {
    (full * level) / 100
} $ {
    public
    region iram
    cycles 40
    stack 8
}
```

region iram runs scale from RAM, away from flash wait states, and build.ves declares iram, as The
project file shows. A project of ves new has no iram. Copy that line into its build.ves and put iram
into the list regions. A change that takes scale over one of its limits stops the build, and ves
report prints the figure of every function. Limits on cycles and energy need a Cortex-M4, whose
times the build knows.

## Calls and function arguments

Every call has parentheses, and :: reaches a member of a module or a type. A call may take another
call as an argument, and a longer chain reads more clearly as named steps, each a value with its
type written.
This goes on from the listing of scale above.

```
top_speed: u16 = scale(Percent::high, 4000)

type Reading: record {
    channel: u8
    value: u16
}

channel_total(readings: [Reading; ..32]) = u32 {
    chosen: Bounded<Reading, 32> = keep(readings, (reading) -> reading.channel == 2)
    values: Bounded<u16, 32> = map(chosen, (reading) -> reading.value)

    sum(values)
}
```

A function argument, named or written (a, b) -> expression, is always inlined and never stored, so
every call target is known. It may use any name in scope, capabilities included, and its parameters
are patterns.

## Modules

Related functions, types and values sit together in a module, and :: reaches a member, as
Sensor::read(port) does. A module is written module Name { } with its members inside. Its name
starts with a capital letter, and :: joins the parts of a longer name. Each file under src holds one
module named for its path, so the two modules below are two files, src/format/hex.ves and
src/debug/port.ves. Only members with public in their $ block leave a module.
Debug::Port writes to the output of a Linux program, so both build with target = LinuxX86_64 in
build.ves.

```
module Format::Hex {
    digit(nibble: u8) = u8 ? nibble <= 15 {
        when nibble {
            0..9 -> 0x30 + nibble
            10..15 -> 0x57 + nibble
        }
    } $ {
        public
    }
}

module Debug::Port {
    use Format::Hex

    send_byte(change out: Stdout, byte: u8) = none -> Linux::write(out, byte)

    send_hex(change out: Stdout, value: u64) = none {
        each(0..15, (index) -> send_byte(out, Hex::digit(nibble_at(value, 15 - index))))
    } $ {
        public
    }

    nibble_at(value: u64, index: u8) = u8 ? index <= 15 -> wrap(value >> (index * 4), u8) & 0x0F
}
```

use Format::Hex lets Debug::Port write Hex::digit, and without it the call is Format::Hex::digit.
use names a module, never a single item. The library is modules too, such as DMA, Memory, Log, Arm
and X86, while basic types such as Region and Core and functions such as wrap and map need no
module. A function that belongs to a type is reached through the type, as Settings::commit is, and a
dot only reads a field, so Ves has no methods. The entry file that build.ves names holds no module,
so build.ves names its reactors directly. Names declared in build.ves, such as regions, are visible
in every module.

## Branching and patterns

when is the only branch, and it always has a subject. Its rows must not overlap and must cover every
value, so their order means nothing, and one row of bare names or _ covers every value no other row
does. When the subject is a choice of range cases, its rows name the cases, as Cold, Normal and Hot
are in severity.
This goes on from the listing of Celsius above.

```
severity(reading: Celsius) = u8 {
    when reading {
        Cold -> 2
        Normal -> 0
        Hot -> 3
    }
}

type LinkState: choice -> u8 {
    Idle
    Syncing
    Ready
}

type Event: choice -> u8 {
    Start
    Locked
    Timeout
    Lost
    Reset
}

next(state: LinkState, event: Event) = LinkState {
    when (state, event) {
        (Idle, Start) -> Syncing
        (Syncing, Locked) -> Ready
        (Syncing, Timeout) -> Idle
        (Ready, Lost) -> Syncing
        (_, Reset) -> Idle
        (same, _) -> same
    }
}
```

Patterns are the same in when, assignment, for and anonymous function parameters, and they take
their types from the value they match.
This goes on from the listing of Window above.

```
describe(fault: Maybe<SensorFault>, reading: Celsius) = u8 {
    when (fault, reading) {
        (Nothing, Normal) -> 0
        (Some(Short), _) -> 1
        (Some(Open), _) -> 2
        (Nothing, Hot) -> 3
        (Nothing, Cold) -> 4
    }
}

frame_kind(kind: u8, sequence: u8, last: u8, payload: [u8; ..64]) = u8 {
    when (kind, sequence, payload) {
        (0, _, _) -> 0
        (1..9, ^last, _) -> 1
        (1..9, other, [0x7E, ..]) if other != last -> 2
        (1..9, other, []) if other != last -> 3
        (1..9, other, [first, ..]) if other != last and first != 0x7E -> 4
        (10..255, _, _) -> 5
    }
}

centre(window: Window) = Celsius {
    when window {
        Window { low, high } -> low + ((high - low) / 2)
    }
}

limits: Window = Window { low = 20, high = 40 }
message: [u8; 3] = [0x7E, 0x01, 0x02]

spread() = (i16, u8) {
    Window { low, high } = limits
    [header, ..] = message

    (high - low, header)
}
```

The last assignment could fault on an empty array. Here message has three items, so the build proves
it matches; where it can’t, the Errors proof level asks for a when.

## Repetition

A body of one short expression uses a library function, a longer body or one with a when uses for,
and ves fmt picks between them, because both compile to the same loop.
This goes on from the listings of MemoryEntry and elapsed above. It builds with
target = LinuxX86_64 in build.ves.

```
usable_bytes(entries: [MemoryEntry; ..128]) = u64 {
    for entry in entries, reduce total: u64 = 0 {
        when entry.kind {
            Usable -> total +| entry.length
            _ -> total
        }
    }
} $ {
    stack 64
}

total_of(samples: [u16; 64]) = u32 {
    sum(samples)
} $ {
    vectorized
}

crc32c(words: untrusted [u64; ..1048576]) = untrusted u32 {
    folded = reduce(words, 0xFFFF_FFFF, (crc, word) -> X86::crc32c_u64(crc, word))

    folded ^ 0xFFFF_FFFF
}

send_text(change out: Stdout, message: [u8; ..64]) = none {
    each(message, (character) -> Linux::write(out, character))
}

stamps: [u32; 8] = [100, 180, 260, 400, 410, 900, 950, 990]
gaps: [u32; 7] = map(1..7, (index) -> elapsed(stamps[index - 1], stamps[index]))
gap_total: u64 = sum(gaps)
```

vectorized makes the build use vector instructions for the loops of total_of, or stop and say why.
x86-64, Arm64 under Linux, Cortex-M4, M7 and M33 have them.

The library has reduce, map, each, keep (into a Bounded array), find, any, all, count, sum, min,
max, zip and enumerate, and a range like 1..7 is a list of numbers they can take, including both
ends. Tail recursion with decreases in its $ block covers work where each step consumes a different
amount.

```
fields_end(bytes: [u8; ..64], fields: usize, start: usize) = usize {
    when fields {
        0 -> start
        left -> when start < length(bytes) {
            true -> fields_end(bytes, left - 1, start + 1 + bytes[start])
            false -> start
        }
    }
} $ {
    decreases fields
}
```

wait is the only way to poll hardware, and it always has a limit. There is no while.

## When a rule fails at run time

A rule is proven where the build can and checked where a value enters its type otherwise. A failed
check is a fault: the reaction’s work is thrown away, the restart policy runs, and the crash record
keeps the address of the check, which leads to its line.

```
type Speed: u16 ? 0..4000

set_speed(change pwm: PWM, request: u16) = none {
    when request {
        0..4000 -> pwm.compare = request / 4
        _ -> Log::warn("speed {request} refused")
    }
}

strict_speed(request: u16) = Speed -> request as Speed

forced_speed(request: u16) = Speed -> clamp(request, Speed)
```

Inside the 0..4000 row request is a Speed with no check, as faults on a bad value, and clamp forces
it into range. At the Errors proof level and above the build rejects any as it can’t prove, with
V0508 on line 10 here, so strict_speed builds only below that level.

## Registers

A layout places every field by byte or bit. A field is read and written unless it says read, write,
acknowledge (writing 1 clears it) or consume (reading clears it).
The Feather’s chip module holds these three layouts already, so this listing builds with
target = CortexM4 in build.ves.

```
type USARTStatus: layout {
    ready: bool at bit 7 read
    overrun: bool at bit 3 read
    received: bool at bit 5 read
}

type USARTControl: layout {
    receive: bool at bit 2
    transmit: bool at bit 3
    receive_interrupt: bool at bit 5
    enable: bool at bit 13
}

type USART: layout {
    status: USARTStatus at byte 0
    data: untrusted u8 at byte 4 read consume after status.received
    outgoing: untrusted u8 at byte 4 write
    baud: u16 at byte 8 write
    control: USARTControl at byte 12
} states {
    Off ? control.enable == false
    On ? control.enable == true
}
```

The chip module places each device at its address, so a program reaches usart1 by name, and
assigning a field of a placed device writes the register. data and outgoing share byte 4, because
the register gives the byte received when read and takes the byte to send when written. A placed
device starts in the state its reset values give, and its state comes from its fields, so the build
proves a function leaves it in the state its result names. The chip module is where usart1, pwm1 and
dma2_stream5 come from, and the target library gives core_clock and apb1_clock.

```
baud_divisor(clock: Clock, baud: u32) = u16 ? baud > 0 -> clamp(Clock::hertz(clock) / baud, u16)

start_usart(take usart: USART in Off, clock: Clock) = USART in On {
    usart.baud = baud_divisor(clock, 115_200)
    usart.control.receive = true
    usart.control.transmit = true
    usart.control.receive_interrupt = true
    usart.control.enable = true

    usart
}

read_byte(change usart: USART in On) = Waited<untrusted u8> {
    when wait usart.status.received within 1000 cycles {
        Done(_) -> Done(usart.data)
        Late -> Late
    }
}
```

read_byte takes the usart as change because reading data clears it.

## Chips and boards

The chip module holds the layouts above with full names, a placement for each device, a Pin for each
pin, the interrupt lines, the DMA streams and the clock bit that powers each device. The library has
one for the STM32F405, one for the RP2350 and one for the RP2040, and its names are visible in every
file. A board module names one board’s wiring on top of it, and build.ves picks the board.
This is part of the Feather’s board module, from boards/FeatherF405/feather_f405.ves.

```
module Boards::FeatherF405 {
    @doc """
    The red LED beside the USB socket.
    """
    led: Pin = pc1 $ {
        public
        output
    }

    @doc """
    The TX and RX pins, wired to USART3.
    """
    console: USART = usart3 $ {
        public
        pins pb10, pb11
    }
}
```

Code reaches the picked board as Board, so Blinky builds for any board that names a led. The build
turns on the clock of each device a program uses, sets each pin’s mode and joins each pins entry to
its device, all at boot before any on start, so no program writes a clock or pin register. A program
names its own extra wiring the same way, as radio does under Reactors. The library also has the
Raspberry Pi Pico 2, as Pico2, and the first Raspberry Pi Pico, as Pico.

## Chips with no chip module

A project for a chip that the library has no module for names a core target in build.ves in place of
board, such as target = CortexM4, which gives the CPU’s instructions and nothing else. It writes its
own layouts and placements and turns on its own clocks and pins. This is Blinky written that way for
the STM32F405, flipping pin 1 of port C, where the Feather has its red LED.

```
type Ahb1Clocks: layout {
    gpio_c: bool at bit 2
}

type Clocks: layout {
    ahb1: Ahb1Clocks at byte 48
}

type PinMode: choice -> u8 {
    Input = 0
    Output = 1
    Alternate = 2
    Analog = 3
}

type Pins: layout {
    pin1_mode: PinMode at bit 2 width 2
    output_levels: u16 at byte 20
}

clocks: Clocks at 0x4002_3800
port_c: Pins at 0x4002_0800

reactor Blinky {
    owns enables: Clocks = clocks
    owns port: Pins = port_c

    on start {
        enables.ahb1.gpio_c = true
        port.pin1_mode = Output
    }

    on every 500ms {
        port.output_levels = port.output_levels ^ 0x0002
    }
}
```

## Linux programs

target = LinuxX86_64 in build.ves builds an x86-64 Linux program that runs as a process. It has no
board, no chip module and no interrupt lines. The target gives stdout, a Stdout capability for the
process’s standard output, and the Linux module: Linux::write(out, byte) writes one byte, and
Linux::exit(code) ends the process with that exit code and never returns. The reactors in the entry
file start the program in on start, as they do on a board, and on every runs on the process clock.
This src/main.ves prints 0000000000001234 and ends.

```
hex_digit(nibble: u8) = u8 ? nibble <= 15 {
    when nibble {
        0..9 -> 0x30 + nibble
        10..15 -> 0x57 + nibble
    }
}

nibble_at(value: u64, index: u8) = u8 ? index <= 15 -> wrap(value >> (index * 4), u8) & 0x0F

send_hex(change out: Stdout, value: u64) = none {
    each(0..15, (index) -> Linux::write(out, hex_digit(nibble_at(value, 15 - index))))
}

reactor Main {
    owns out: Stdout = stdout

    on start {
        send_hex(out, 0x1234)
        Linux::exit(0)
    }
}
```

Its build.ves needs no regions, because the target gives one, ram, for the process’s memory.
This goes on from the listing of hex_digit above.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

ves run starts the program, Log writes its lines to standard error, and then = Exit ends the process
with exit code 1 when a reactor faults too often. Only instructions a user process may run are
allowed, so X86::crc32c builds and X86::outb doesn’t. The kernel can stop a process at any time, so
Timing can’t be reached, and fields that only a chip uses, such as power and watchdog, stop the
build. LinuxThumb, LinuxCortexM0, LinuxArm64, LinuxRISCV64 and LinuxRISCV32 build the same program
for other processors.

## Packets

The same layout describes bytes on a wire, where a field names its byte order with big or little.
This goes on from the listing of Speed above.

```
type Packet: layout {
    kind: u8 at byte 0
    speed: u16 big at byte 1
    sequence: u8 at byte 3
    crc: u8 at byte 4 checksum crc8
}

type Command: choice -> u8 {
    Stop
    Run: Speed
}

to_command(packet: Packet) = Command {
    when packet.kind {
        2 -> Run(clamp(packet.speed, Speed))
        _ -> Stop
    }
}
```

## Addresses and raw memory

An address is an addr, a raw machine address with no pointed-to type, and never a number you do
arithmetic on. ref x gives the addr of a value or field. Raw memory is read through a Region
capability, a read takes its type from the typed name it lands in, and what comes back is untrusted.
A field is never read straight through an addr.

```
type ImageHeader: layout {
    magic: u32 at byte 0
    size: u32 at byte 4
    version: u16 at byte 8
    checksum: u32 at byte 12
}

application: addr = 0x0800_8000
vectors: addr = 0x0800_8200
source: addr = ref usart1.data

start_application(change core: Core, flash: Region) = never {
    when ImageHeader::view(Memory::read_bytes(flash, application, ImageHeader::size)) {
        Ok(_) -> leave(core, flash)
        Bad(_) -> Boot::halt(core)
    }
}

leave(change core: Core, flash: Region) = never {
    when Boot::entry(flash, vectors) {
        Some(entry) -> Boot::jump(core, entry)
        Nothing -> Boot::halt(core)
    }
}
```

The build rejects any addr outside the regions in build.ves and the target’s device map.
Memory::view lends a stretch of memory to a function argument as an untrusted view, because a view
is never returned.
This goes on from the listing of crc32c above.
It builds with target = LinuxX86_64 in build.ves.

```
type WordCount: usize ? 1..1_048_576

image_crc(flash: Region, body: addr, words: WordCount) = u32 {
    validate(Memory::view(flash, body, words, crc32c))
}
```

## Outside data and secrets

untrusted data can’t index, size or branch until a view or validate accepts it. secret data never
steers a branch, an index or an exit, and declassify is the one way out. tags_match folds every byte
with reduce, because all would stop at the first difference and leak where it was.

```
tags_match(expected: secret [u8; 16], given: [u8; 16]) = secret bool {
    difference = reduce(zip(expected, given), 0, (total, (wanted, got)) -> total | (wanted ^ got))

    difference == 0
}

accept(key: secret [u8; 16], tag: [u8; 16]) = bool {
    declassify(tags_match(key, tag))
} $ {
    public
}
```

## Memory, pools and your own handles

Memory is the stack, static values and fixed pools, with no heap apart from one bounded allocator. A
linear value must be given back or moved on along every path. A type with release has that function
called wherever a path ends still holding it, and the linear values the function returns go back to
the names they came from.
This goes on from the listing of Frame above.

```
reactor Frames {
    var frames: Pool<Frame, 8> = Pool()

    on start {
        Log::info("8 frames are ready")
    }
}

type Selected: record {
    chip_select: Pin
} $ {
    linear
    release deselect
}

select(take chip_select: Pin) = Selected {
    GPIO::low(chip_select)

    Selected { chip_select = chip_select }
}

deselect(take selected: Selected) = Pin {
    GPIO::high(selected.chip_select)

    selected.chip_select
}

read_sensor(change bus: SPI, change chip_select: Pin) = u16 {
    selected = select(chip_select)

    SPI::transfer(bus, 0x8F)
}

type Buffer: record {
    start: addr
    length: usize
} ? length > 0

var samples: [i16; 64] $ {
    zeroed
    linear
    little
}

buffer: Buffer = Buffer { start = ref samples, length = 64 }

first(readings: [i16; 64]) = i16 -> readings[0]

tenth(ram: Region) = untrusted i16 -> Memory::read_at(ram, buffer.start, 9)
```

A change parameter may be moved out for a while, as long as it holds a value again when the function
ends. At the end of read_sensor the build calls deselect(selected) and puts the pin back in
chip_select. Pool::get(frames) gives Maybe\<Frame>, and Pool::give(frames, frame) returns one.
Buffer is a fat pointer built from an addr, a usize length and a rule. zeroed puts samples in
zero-filled RAM with no flash cost, so it needs no =, and a value with no = and no zeroed or region
noinit is an error. linear on a value means it can’t be copied, and little sets how its bytes sit in
memory for raw readers such as DMA, peripherals and addr reads, since Ves reads give the same values
either way. first reads an array handed to it, and tenth reads samples through the addr, so what
it gives is untrusted.

Sizes known only at run time, such as TLS buffers and maps that grow, come from the bounded
allocator that build.ves declares as scratch. Allocator::get gives a Maybe\<Region>, so running out
is a Nothing row, and the Region is linear and must go back through Allocator::give on every path.
The build still knows the total, because build.ves sets it.

```
open_session(change store: Allocator, size: usize) = Maybe<Region> -> Allocator::get(store, size)

close_session(change store: Allocator, take space: Region) = none -> Allocator::give(store, space)
```

## Stacks

A stack is a capability carved from a region, and the build proves anything run on it fits.

```
worker_stack: Stack = Stack::carve(sram, 2KiB)

run_worker(change core: Core, stack: Stack) = none -> CPU::on_stack(core, stack, worker)

worker() = none {
    Log::info("worker running")
} $ {
    stack 1536
}
```

## Virtual memory

No target has page tables yet, so nothing maps memory. The types for them can be written: an entry
is a layout, and align puts a table at the address the processor asks for.

```
type PageEntry: layout {
    present: bool at bit 0
    writable: bool at bit 1
    user: bool at bit 2
    frame: u64 at bit 12 width 40
    no_execute: bool at bit 63
}

type PageTable: [PageEntry; 512] $ {
    align 4096
}

type PageTables: [PageTable; 8] $ {
    region sram
}
```

## DMA

DMA::start moves the buffer into a token, and only wait or abort gives it back.
This goes on from the listings of Packet and Frame above.

```
receive(
    change channel: DMAChannel,
    change frames: Pool<Frame, 8>,
    usart: USART in On,
) = Maybe<Packet> {
    when Pool::get(frames) {
        Nothing -> Nothing
        Some(frame) -> collect_packet(channel, frames, usart, frame)
    }
}

collect_packet(
    change channel: DMAChannel,
    change frames: Pool<Frame, 8>,
    usart: USART in On,
    take frame: Frame,
) = Maybe<Packet> {
    token = DMA::start(channel, frame, ref usart.data, 5)

    when wait token within 20000 cycles {
        Done(bytes) -> keep_valid(frames, bytes)
        Late -> drop_frame(frames, DMA::abort(token))
    }
}

keep_valid(change frames: Pool<Frame, 8>, take bytes: Frame) = Maybe<Packet> {
    checked = Packet::view(bytes)
    Pool::give(frames, bytes)

    when checked {
        Ok(packet) -> Some(packet)
        Bad(_) -> Nothing
    }
}

drop_frame(change frames: Pool<Frame, 8>, take frame: Frame) = Maybe<Packet> {
    Pool::give(frames, frame)

    Nothing
}
```

A reactor may hold a DMA token as state. DMA::circular starts a transfer that never stops, and each
time DMA finishes half the ring, on dma half or on dma full runs with that half lent as a view while
DMA fills the other half. A reactor var’s first value can’t use what the reactor owns, so Motor
under Reactors gives settings none and reads it from flash in on start. A reactor var with no = must
be set by on start, and the build proves nothing reads it first.
This goes on from the listing of start_usart above.

```
type Ring: dma [u8; 64] $ {
    region sram
}

console_ring: Ring $ {
    zeroed
}

reactor Console {
    owns usart: USART = Board::console
    owns clock: Clock = apb1_clock
    owns channel: DMAChannel = dma1_stream1
    owns ring: Ring = console_ring
    var receive: DMAToken
    output bytes: untrusted u8

    on start {
        usart = start_usart(usart, clock)
        receive = DMA::circular(channel, ring, ref usart.data)
    }

    on dma half receive(lower) {
        each(lower, (byte) -> send(bytes, byte))
    }

    on dma full receive(upper) {
        each(upper, (byte) -> send(bytes, byte))
    }
}
```

## Journals

A journal keeps a record through power loss, in the last sectors of its region with a CRC for each
record, and migrates older versions at boot. Settings::recover(flash) gives the last record that was
kept, or the defaults, and Settings::condition(flash) says which of the two it is and why. Inside
migrate, old is the record as version 1 stored it.
This goes on from the listing of Speed above.

```
type Settings: journal in flash version 2 {
    gain: fraction16 = 0.5
    limit: Speed = 2000

    migrate from 1 {
        limit = clamp(old.limit * 40, Speed)
    }
}

save_limit(change settings: Settings, change flash: Region, limit: Speed) = none {
    settings.limit = limit
    Settings::commit(settings, flash)
}
```

## Reactors

Reactors and raw interrupts are the only concurrency. A reactor owns its state and capabilities, its
reactions never overlap, and reactors share nothing but atomics and talk through ports.
This goes on from the listings of start_usart, receive and Settings above.
Its build.ves declares the region noinit and names the energy file, as The project file shows.

```
pulses: atomic u32 = 0

radio: USART = usart1 $ {
    pins pb6, pb7
}

motor_pwm: PWM = pwm1 $ {
    pins pa8
}

reactor Link {
    owns usart: USART = radio
    owns clock: Clock = core_clock
    owns channel: DMAChannel = dma2_stream5
    owns records: Region = noinit
    var frames: Pool<Frame, 8> = Pool()
    output commands: Command

    on start {
        usart = start_usart(usart, clock)
        Crashlog::send(records, usart)
    }

    on interrupt usart1 {
        when receive(channel, frames, usart) {
            Some(packet) -> send(commands, to_command(packet))
            Nothing -> none
        }
    } $ {
        priority 3
        gap 1ms
        overrun drop
    }
}

reactor Motor {
    owns pwm: PWM = motor_pwm
    owns storage: Region = flash
    var target: Speed = 0
    var measured: u16 = 0
    var settings: Settings
    ghost var received: u32 = 0
    input commands: Command
    ? measured <= Speed::high

    on start {
        settings = Settings::recover(storage)
    }

    on input commands(command) {
        received = received +% 1

        when command {
            Stop -> target = 0
            Run(speed) -> target = speed
        }
    } $ {
        priority 4
        overrun latest
    }

    on every 1ms {
        measured = clamp(Atomic::swap(pulses, 0), Speed)
        pwm.compare = min([target, settings.limit]) / 4
    } $ {
        priority 5
        cycles 4000
        stack 256
        energy 3uJ
    }
}

connect Link.commands -> Motor.commands
```

Priority 0 is the most urgent, and among interrupts a smaller number preempts a larger one. An
interrupt preempts a timer or an input too, unless that one has the smaller number, and the numbers
of timers and inputs order the ones that are ready at the same instant. radio and motor_pwm are this
program’s own wiring, joined to their pins at boot. Link sends its commands from an interrupt, so
Motor says overrun latest, which keeps the newest one when its input is full. Link’s on start leaves
usart in On, so every other reaction sees USART in On. A broken rule on a reactor’s state is a
fault: the reactor’s work is thrown away, its DMA is aborted, on start reruns and its journal is
recovered. A reactor that faults more than the limit set in build.ves within its window escalates to
the policy named there. On every start, Link sends any crash record the last run left in noinit over
usart1 and clears it, so records come back from boards in the field. A ghost value exists only for
proofs and costs no bytes.

deadline T is the longest time from the trigger of a reaction to its end. The build adds up all that
can run before that end, such as other reactions and interrupts, and stops with V0427 when it is
more than T. An interrupt needs a gap for this, or nothing limits how often it comes, and a program
that writes its flash can have no deadline yet.

```
reactor Blink {
    owns led: Pin = Board::led

    on every 10ms {
        GPIO::toggle(led)
    } $ {
        deadline 100us
    }
}
```

## The time

Bare::time_now() gives the time since the start as a u64 in nanoseconds, on every board. A program
for Linux has Linux::time_now() for the same. The difference of two times measures how long
something took. A distance sensor with sound answers with a pulse whose length is the distance, and
this reactor measures it at both edges.

```
echo_pin: Pin = pa1 $ {
    input
    interrupt echo_moves both
}

reactor Echo {
    owns echo: Pin = echo_pin
    var rose_at: u64 = 0

    on interrupt echo_moves {
        moment = Bare::time_now()

        when GPIO::read(echo) {
            true -> rose_at = moment
            false -> {
                microseconds: u32 = clamp((moment -% rose_at) / 1000, u32)
                Log::info("high for {microseconds} us")
            }
        }
    }
}
```

The clock counts in microseconds on the Pico 2. The reaction reads it when it runs, so a more
urgent reaction in front of it makes the measured time longer by its own.

## Raw interrupts

A raw interrupt runs outside reactors for hard timing and touches only atomic values and Log.
tach_pin names the interrupt line tach for rising edges on pin pa0.

```
pulses: atomic u32 = 0

tach_pin: Pin = pa0 $ {
    input
    interrupt tach rising
}

interrupt tach {
    Atomic::add(pulses, 1)
} $ {
    priority 0
}
```

## The CPU

Every instruction is a typed function in the target’s instruction module, such as Arm, and the
compiler emits exactly that instruction. One with no effect is pure, and one with an effect takes
the capability it touches.
stack_top is an address in iram, so build.ves declares that region, as The project file shows.

```
reverse_bits(word: u32) = u32 -> Arm::rbit(word)

narrow(total: i32) = i16 -> Arm::ssat(total, 16)

sleep(change core: Core) = none -> Arm::wfi(core)

reserve r10
reserve r9 as frame_base: addr

stack_top: addr = 0x2001_C000

reset_stub() = never {
    asm touches sp {
        ldr sp, =stack_top
        b Boot::startup
    }
} $ {
    naked
}
```

reserve r10 keeps the compiler off r10 everywhere, and reserve r9 as frame_base gives r9 a typed
name. The asm block exists only in a naked function and lists what it touches. Inside it, stack_top
names the Ves value above it, and Boot::startup is the startup code the build writes from build.ves.
An instruction the target doesn’t allow stops the build, so a Linux program can’t use X86::outb.

## The GPU

kernel in a $ block asks for a function on a GPU that Ves drives with no operating system, where
each item of the map in it runs as one GPU thread. No target names such a GPU, so to_grey stops the
build with V1401 on line 16.

```
type RGB: record of u8 {
    red
    green
    blue
}

grey(pixel: RGB) = u8 {
    total: u16 = (pixel.red * 77) + (pixel.green * 150) + (pixel.blue * 29)

    total >> 8
}

to_grey(image: [RGB; 307200]) = [u8; 307200] {
    map(image, grey)
} $ {
    kernel
}
```

to_grey turns a 640 by 480 camera frame grey. The weights in grey add up to 256, so total is at most
65280 and fits a u16, and total >> 8 fits a u8.

## Build time and generators

A pure function called with known values runs at build time, so crc8_table is built before the image
exists. A generator returns code with quote and ~, and is only for declaring new items; every name
it declares comes from its caller. fields(shape) lists a record’s or layout’s fields, and it is the
only reflection Ves has, at build time only.
This goes on from the listing of Packet above.

```
crc8_entry(seed: u8) = u8 {
    for _ in 1..8, reduce value: u8 = seed {
        when (value & 0x80) != 0 {
            true -> (value << 1) ^ 0x07
            false -> value << 1
        }
    }
}

crc8_table: [u8; 256] = map(0..255, crc8_entry)

make_dump(function_name: name, shape: type) = code {
    quote {
        ~function_name(value: ~shape) = none {
            ~(map(fields(shape), (field) -> quote { Log::info("~field = {value.~field}") }))
        }
    }
}

~make_dump(dump_packet, Packet)
```

consteval in a $ block makes a function run only at build time, so it leaves no code in the image,
and a call with a value known only at run time stops the build. It suits lookup tables, baud
divisors and clock settings.

```
type Percent: u8 ? 0..100

limit_for(percent: Percent) = u16 {
    percent * 40
} $ {
    consteval
}

top_limit: u16 = limit_for(90)
```

top_limit is 3600 in the image, and limit_for leaves no code behind.

## C

Values from C are untrusted, and C never holds a capability. The compiler reads the archive beside
build.ves and takes the code that the program calls. build.ves lists each such function, as
unprotected = [vendor_crc].

Vendor names such as HAL_Delay hold capital letters, and a function of Ves has a small name. name
"HAL_Delay" in the $ block ties the two together.

```
extern c "libvendor.a" {
    vendor_crc(data: [u8; ..64], size: usize) = u32 $ {
        stack 312
    }
}

checked_crc(data: [u8; ..64]) = u32 {
    validate(vendor_crc(data, length(data)))
} $ {
    public
}
```

validate accepts an outside value as trusted, and the report lists every place it does. A C function
with no stack figure stops the build.

## Documentation

@module, @type, @function and @doc are the only comments, each followed by text in triple quotes.
@module sits above a module declaration, @type above a type, @function above a function and @doc
above anything else, and a tag above the wrong kind of item stops the build. Docs hold prose only.

```
@module """
Reads analog inputs through ADC1, one channel at a time.
"""
module Sensors::Analog {
    @type """
    An ADC1 input pin. The F405 has 16 external channels.
    """
    type Channel: u8 ? 0..15 $ {
        public
    }

    @doc """
    The channel wired to the battery divider.
    """
    battery: Channel = 4 $ {
        public
    }

    @function """
    Converts one channel and gives the 12-bit result, or Late if the
    conversion takes too long.
    """
    convert(change adc: ADC in On, channel: Channel) = Waited<untrusted u16> {
        adc.sequence = channel
        adc.control.start = true

        when wait adc.status.done within 200 cycles {
            Done(_) -> Done(adc.data)
            Late -> Late
        }
    } $ {
        public
        cycles 400
        stack 16
    }
}
```

ADC and adc1 come from the chip module. That file is src/sensors/analog.ves, and it holds
Sensors::Analog. An editor that uses ves serve shows the doc of a name with its signature.

## Checks and tests

check lines run before every build. check for every tries every value where there are at most
1,048,576 of them. Of more it tries 100,000, the ends of each range among them.
This goes on from the listings of scale and crc8_entry above.

```
check elapsed(1000, 2000) == 1000
check scale(50, 4000) == 2000
check crc8_entry(1) == 0x07
check for every level: Percent { scale(level, 4000) <= 4000 }
check for every a: u32, b: u32 { (a +% b) -% b == a }
```

A test is for code that takes many steps, writes files or uses the system. It is a function that
gives a bool, in a module named Tests, such as History::Tests. Here are a module that keeps the last levels, in
src/history.ves, and its test, in src/history/tests.ves:

```
module History {
    type Table: record {
        levels: [u8; 8]
        next: usize ? 0..7
    } $ {
        public
    }

    empty: Table = Table { levels = [0, 0, 0, 0, 0, 0, 0, 0], next = 0 } $ {
        public
    }

    keep(change history: Table, level: u8) = none {
        history.levels[history.next] = level
        history.next = (history.next + 1) % 8
    } $ {
        public
    }

    oldest(history: Table) = u8 -> history.levels[history.next] $ {
        public
    }
}

module History::Tests {
    use History

    the_oldest_leaves_first() = bool {
        var history: History::Table = History::empty
        for level in 1..9 {
            History::keep(history, level)
        }

        History::oldest(history) == 2
    }
}
```

A test may take parameters. This one runs for a second with values that ves test draws, small ones
first, and a wrong one is shown with its values:

```
    a_sum_comes_back(one: u32, two: u32) = bool -> (one +% two) -% two == one
```

A change parameter, as change world: World, gets memory of its type that is zeroed for every try.

ves test runs every test of a project and names each one that is wrong, with its line and what it
wrote to the log. ves test --plant changes the program at one place after the other and names each
change that no test noticed, such as Nothing that became Some(value). ves test oldest runs those
with oldest in their name. ves build leaves tests out.

## Errors

Each error here stops the build and a warning doesn’t. Every one gives its code, the file and line,
a caret under the place, and what each value can be. The help lines show what the code could become.
Where there is a choice they show two opposites: one keeps the function or type as it is, and the
other changes it. The language reference lists every code.

```
error[V0501]: later - earlier may not fit in u8
at src/main.ves:8
    gap(earlier: u8, later: u8) = u8 -> later - earlier
                                        ^^^^^^^^^^^^^^^
later - earlier can be anything from -255 to 255.
The result of gap is a u8, which goes from 0 to 255.
For example, later = 0 and earlier = 255 give -255.
help: gap stays a u8, and stops at 0
    later -| earlier
help: gap gives a type that goes below 0
    gap(earlier: u8, later: u8) = i16
```

These are the first lines of more errors.

```
error[V0301]: rows overlap, both match a reading of 85
error[V0302]: no row matches (Idle, Locked) and 7 more
error[V0303]: no case of Celsius takes -21..-20
error[V0304]: the cases Normal and Hot both hold 86
error[V0410]: elapsed(first, now) is not proven to keep ? ordered(earlier, later) on line 3
error[V0411]: ! 0..full is not proven for scale
error[V0412]: Window { low = 30, high = 10 } breaks ? low <= high on line 4
error[V0413]: midpoint(40, 20) breaks ? low <= high on line 1
error[V0212]: settings takes its first value from storage, which Motor owns
error[V0420]: scale can take 9 cycles, and its limit is 4
error[V0421]: vectorized in the $ block of usable_bytes, but the loop calls Log::info on line 7
error[V0422]: unroll has no effect on any target yet
error[V0509]: reading +| offset mixes u16 and i8
error[V0520]: speed is passed as change twice in one call
error[V0523]: speed is passed as change and again as another argument
error[V0610]: cannot add fixed32 of rpm to fixed32 of m per s
error[V0620]: speed may be older than 5ms, the age this place allows
error[V0701]: frame is still held when this path ends
error[V0702]: selected is released here, and what it held has no name to go back to
error[V0801]: fields_end calls itself without decreases in its $ block
error[V0802]: libvendor.a has no stack figure for vendor_crc
error[V0901]: usart.data is read before a wait on status.received or status.overrun
error[V0902]: lines.first clears when 1 is written, so it is never read and written back
warning[V0903]: this read clears status.received and never uses it
error[V0905]: start_usart needs USART in Off, and usart is in On
error[V0906]: 0x3000_0000 lies in no region of build.ves and in no device of the target
error[V1001]: frame is held by a DMA transfer, and its token gives it back
error[V1002]: the registers of a DMA channel are reached only through the module DMA
error[V1101]: crc8_table is indexed by bytes[2], which is untrusted
error[V1102]: this branches on a secret
error[V1201]: nothing says that this C library leaves the reserved register alone
error[V1203]: X86::outb is not allowed in a Linux process
error[V1301]: @function sits above type Channel, which takes @type
error[V1401]: to_grey has kernel in its $ block, but STM32F405 has no GPU
error[V1506]: the target has no interrupt lines, so usart1 can't run on one
error[V1605]: a project names a board or a target, and this one names both
error[V1704]: limit_for runs only at build time, and here it is given a value known only at run time
```

## The project file

build.ves is written in Ves and replaces the linker script and startup code.
This goes on from the listing of Link above.

```
flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }
iram: Region = Region { start = 0x2001_C000, size = 12KiB }
noinit: Region = Region { start = 0x2001_F000, size = 4KiB }
ccm: Region = Region { start = 0x1000_0000, size = 64KiB }
scratch: Allocator = Allocator { region = sram, size = 16KiB }

build: Project = Project {
    entry = "src/main.ves",
    board = FeatherF405,
    image = Image { format = ELF, region = flash },
    regions = [flash, sram, iram, noinit, ccm],
    energy = "boards/stm32f405.energy",
    costs = STM32F405,
    power = Power { energy = 40uJ, period = 1ms },
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
    watchdog = Watchdog { period = 50ms, requires = [Motor] },
    cores = [CoreAssignment { index = 0, reactors = [Link, Motor] }],
}
```

board picks the board module, and its chip gives the target. Each region is a named capability that
code owns or is passed, and scratch is the bounded allocator. faults restarts a reactor that breaks
a rule, and a reactor that faults more than 3 times within 1s resets the board. proof sets how far
the build must prove: Flow, Errors, Contracts or Timing, each including the ones before. Tested
never counts toward a level.

## Commands and the report

```
ves new blinky
ves check
ves build
ves run
ves test
ves put
ves listen
ves report
ves report --json
ves show ir --function severity
ves show ir --reaction Link
ves explain V0302
ves fmt
ves value limits.ves
ves serve
```

ves new makes a project that builds at once. ves check checks types and proofs and makes no code,
ves build makes the program, and ves run also starts it. ves put copies it to a Pico 2, and ves
listen shows the log of the board. ves show ir prints the code of a function
with the type and range of each value. ves value prints the values of a file as JSON: where
limits.ves holds limit: u16 = 1000, it prints {"limit":1000}. ves serve answers editors.

ves report prints where the flash, the RAM, the stack and the cycles go, and which checks the
running program still makes. This is part of the report for Blinky, in a project
that ves new made for FeatherF405.

```
Memory
     1368 of 1048576 bytes of flash for code, constants and first values
       56 of 114688 bytes of sram for values

Functions, largest first
Cycles leave out the time of interrupts that arrive in between.
An atomic change counts one more round for each interrupt line, cut once each.
    bytes    stack              cycles
      242       32  proven     unknown           the schedule
      236       68  proven     unknown           Bare::take_exception
       48       12  proven         270  untested Bare::turn_lines_off
       38        0  proven          62  untested Bare::forget_fault
```

proven means that the figure is a worst case and holds. untested stands where a function reaches a
device, because no manual gives the time of that. unknown stands where nothing limits the time.
