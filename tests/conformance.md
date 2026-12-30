# Ves conformance tests

A finished Ves compiler passes every test below. Each test is the entry file src/main.ves unless it
names other files. Every test uses the standard build.ves shown next unless the test states a
different proof level or gives its own build.ves. Tests in the section on the Linux target give
their own build.ves with target = LinuxX86_64. The standard build.ves has
board = FeatherF405 and proof = Timing. It leaves out silicon, power, the MCUboot format and the
signature, which the compiler does not carry out yet, and watchdog and cores, so the watchdog stays
off and every reactor runs on core 0. Line numbers count from the first line inside the test's code
block. A test that builds may hold check lines, and the build passing means every check holds.

The target library ships the chip module for the STM32F405, and its names are visible in every file.
It gives the devices usart1, usart2, usart3, adc1, pwm1 and the DMA streams such as dma1_stream1,
dma1_stream5 and dma2_stream5, the layouts USART and ADC, a Pin value for each pin such as pa0 and
pc1, and the interrupt lines such as usart2 and usart3. USART is the layout under Registers in
docs/learn-ves.md, with its states Off and On, and ADC is the layout its Documentation section uses.
The target library also gives core_clock and apb1_clock. The board module FeatherF405 is reached as
Board, and it names led on pin pc1 as an output and console on usart3 with pins pb10 and pb11. The
build turns on clocks and sets up pins at boot, so no test on the standard build.ves writes a
register address. A test that places its own layouts at addresses gives its own build.ves with
target = CortexM4, and says so. A test that imports libvendor.a links a C library whose function
vendor_crc uses register r9.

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
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
}
```

## Files and modules

### T0101 Items at the top level of the entry file

```
limit: u16 = 1000

double(value: u16) = u32 -> value * 2

check double(limit) == 2000
```

It builds, and every check holds.

### T0102 A module reached with use and by its full path

The file src/format/hex.ves holds this module.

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
```

The file src/main.ves holds this.

```
use Format::Hex

check Hex::digit(10) == 0x61
check Format::Hex::digit(3) == 0x33
```

It builds, and every check holds.

### T0103 A short module name without use

The file src/format/hex.ves is the file from T0102, and src/main.ves holds this.

```
check Hex::digit(3) == 0x33
```

The build stops with V0201 at line 1 of src/main.ves.

### T0104 A member used outside its module without public

The file src/format/hex.ves holds this module.

```
module Format::Hex {
    type Nibble: u8 ? 0..15
}
```

The file src/main.ves holds this.

```
check Format::Hex::Nibble::high == 15
```

The build stops with V0203 at line 1 of src/main.ves.

### T0105 A use that names a single item

The file src/format/hex.ves holds this module.

```
module Format::Hex {
    type Nibble: u8 ? 0..15 $ {
        public
    }
}
```

The file src/main.ves holds this.

```
use Format::Hex::Nibble
```

The build stops with V0204 at line 1 of src/main.ves.

### T0106 A path part with an underscore

The file src/port_io/serial.ves holds this module.

```
module PortIO::Serial {
    type Baud: u32 ? 1200..115200 $ {
        public
    }
}
```

The file src/main.ves holds this.

```
use PortIO::Serial

check Serial::Baud::high == 115200
```

It builds, and every check holds.

### T0107 A module whose name does not match its path

The file src/format/hex.ves holds this module.

```
module Format::Text {
    type Nibble: u8 ? 0..15
}
```

The file src/main.ves holds this.

```
limit: u16 = 1000
```

The build stops with V0205 at line 1 of src/format/hex.ves.

### T0108 Two modules in one file

The file src/format/hex.ves holds this.

```
module Format::Hex {
    type Nibble: u8 ? 0..15
}

module Format::Octal {
    type Digit: u8 ? 0..7
}
```

The file src/main.ves holds this.

```
limit: u16 = 1000
```

The build stops with V0206 at line 5 of src/format/hex.ves.

### T0109 A region from build.ves named inside a module

The file src/storage/buffers.ves holds this module.

```
module Storage::Buffers {
    type Block: dma [u8; 32] $ {
        region sram
    }
}
```

The file src/main.ves holds this.

```
limit: u16 = 1000
```

It builds.

### T0110 One name declared twice

```
limit: u16 = 1000
limit: u16 = 2000
```

The build stops with V0202 at line 2.

### T0111 A type from another module written with its module path

The file src/sensor/units.ves holds this module.

```
module Sensor::Units {
    type Level: u8 ? 0..100 $ {
        public
    }
}
```

The file src/main.ves holds this.

```
use Sensor::Units

reading: Units::Level = 40
spare: Sensor::Units::Level = 60

check reading + spare == 100
```

It builds, and every check holds.

### T0112 A type from another module written with no module path

The file src/sensor/units.ves is the file from T0111, and src/main.ves holds this.

```
use Sensor::Units

reading: Level = 40
```

The build stops with V0201 at line 3 of src/main.ves.

## Lexical structure

### T0201 Digit groups and hex literals

```
clock_hz: u32 = 16_000_000
mask: u32 = 0x00FF_00FF

check clock_hz == 16000000
check mask == 0x00FF00FF
```

It builds, and every check holds.

### T0202 A hash sign in source

```
limit: u16 = 1000 # the most allowed
```

The build stops with V0101 at line 1.

### T0203 A text literal not closed on its line

```
greeting: text = "ready
```

The build stops with V0101 at line 1.

### T0205 A number with a trailing underscore

```
mask: u32 = 0x00FF_
```

The build stops with V0102 at line 1.

### T0206 A keyword used as a name

```
every: u8 = 4
```

The build stops with V0111 at line 1.

### T0207 Words with a meaning in one place used as names

```
type Span: record {
    start: u16
    total: u16
}

stack_size(stack: u16) = u16 -> stack

whole: Span = Span { start = 4, total = 8 }

check stack_size(whole.total) == 8
check whole.start == 4
```

It builds, and every check holds.

### T0208 A line that continues inside parentheses

```
add(first: u8, second: u8) = u16 -> first + second

total: u16 = add(
    200,
    100
)

check total == 300
```

It builds, and every check holds.

### T0209 An operator Ves does not have

```
reactor Counter {
    var hits: u32 = 0

    on every 10ms {
        hits += 1
    }
}
```

The build stops with V0110 at line 5.

## Values

### T0301 Fixed values and text built at build time

```
limit: u16 = 1000
greeting: text = "ready"
banner: text = "limit {limit}"

check limit == 1000
```

It builds, and every check holds.

### T0302 A value outside a function with no type

```
limit = 1000
```

The build stops with V0207 at line 1.

### T0303 A local name takes the type of a call

```
double(value: u8) = u16 -> value * 2

quadruple(value: u8) = u32 {
    twice = double(value)
    twice * 2
}

check quadruple(10) == 40
```

It builds, and every check holds.

### T0304 A local name built from a bare literal

```
item_count() = u8 {
    items = 3
    items
}
```

The build stops with V0506 at line 2.

### T0305 A value with no = and no claim that allows it

```
limit: u16
```

The build stops with V0208 at line 1.

### T0306 Values with no = in zeroed and noinit memory

```
var samples: [i16; 64] $ {
    zeroed
}

var boot_count: u32 $ {
    region noinit
}
```

It builds.

### T0307 A fixed value known at build time takes no storage

```
limit: u16 = 1000

over_limit(speed: u16) = bool -> speed > limit

check over_limit(1200) == true
```

It builds, every check holds, and the image holds no bytes for limit, because the build puts 1000
into each instruction that uses it.

### T0308 A fixed value whose address ref takes

```
limit: u16 = 1000
limit_place: addr = ref limit

over_limit(speed: u16) = bool -> speed > limit
```

It builds, and the image stores the two bytes of limit, because ref takes its address.

### T0309 A pattern bind at the top level

```
split(word: u16) = (u8, u8) -> (word >> 8, wrap(word, u8))

(high_byte, low_byte) = split(0x1234)

check high_byte == 0x12
check low_byte == 0x34
```

It builds, and every check holds.

### T0310 An assignment to a fixed value

```
limit: u16 = 1000

reactor Limiter {
    on every 10ms {
        limit = 2000
    }
}
```

The build stops with V0213 at line 5.

## Numbers and exact ranges

### T0401 Sums and differences of u8 values

```
add(first: u8, second: u8) = u16 -> first + second

difference(first: u8, second: u8) = i16 -> first - second

check add(255, 255) == 510
check difference(0, 255) == -255
```

It builds, and every check holds.

### T0402 A sum of two u8 values put in a u8

```
add(first: u8, second: u8) = u8 -> first + second
```

The build stops with V0501 at line 1.

### T0403 A difference of two u8 values put in a u8

```
elapsed(earlier: u8, later: u8) = u8 -> later - earlier
```

The build stops with V0501 at line 1.

### T0404 A when that narrows a range

```
rise(earlier: u8, later: u8) = u8 {
    when later >= earlier {
        true -> later - earlier
        false -> 0
    }
}

check rise(10, 30) == 20
check rise(30, 10) == 0
```

It builds, and every check holds.

### T0405 A divisor from a port at Timing

```
reactor Splitter {
    var share: u16 = 0
    input parts: u16

    on input parts(count) {
        share = 1000 / count
    }
}
```

The build stops with V0502 at line 6.

### T0406 A divisor from a port at Flow

```
reactor Splitter {
    var share: u16 = 0
    input parts: u16

    on input parts(count) {
        share = 1000 / count
    }
}
```

It builds with proof = Flow in build.ves, and a count of 0 faults at run time.

### T0407 An index from a port at Timing

```
reactor Picker {
    var table: [u8; 4] = [10, 20, 30, 40]
    var picked: u8 = 0
    input positions: usize

    on input positions(position) {
        picked = table[position]
    }
}
```

The build stops with V0504 at line 7.

### T0408 An index from a port at Flow

```
reactor Picker {
    var table: [u8; 4] = [10, 20, 30, 40]
    var picked: u8 = 0
    input positions: usize

    on input positions(position) {
        picked = table[position]
    }
}
```

It builds with proof = Flow in build.ves, and a position over 3 faults at run time.

### T0409 A shift by the width of its type

```
shifted(value: u8) = u8 -> value << 8
```

The build stops with V0503 at line 1.

### T0410 Shifts to the right

```
high_byte(word: u16) = u8 -> word >> 8

halve(value: i16) = i16 -> value >> 1

check high_byte(0x1234) == 0x12
check halve(-8) == -4
```

It builds, and every check holds.

### T0411 The lowest i8 divided by minus one

```
flip(value: i8) = i8 -> value / -1
```

The build stops with V0501 at line 1.

### T0412 A float sum brought back into its range

```
type Angle: f32 ? -180.0..180.0

turn(heading: Angle, by: Angle) = Angle -> clamp(heading + by, Angle)

check turn(170.0, 20.0) == 180.0
```

It builds, and every check holds.

### T0413 A float sum outside its type's range

```
type Angle: f32 ? -180.0..180.0

turn(heading: Angle, by: Angle) = Angle -> heading + by
```

The build stops with V0501 at line 3.

### T0414 A sum of fractions

```
levels: [fraction16; 4] = [0.5, 0.25, -0.25, 0.75]
average_level: fraction16 = clamp(sum(levels) / 4, fraction16)

check average_level == 0.3125
```

It builds, and every check holds.

### T0415 A sum of seven u32 values fits a u64

```
total_of(stamps: [u32; 7]) = u64 -> sum(stamps)

check total_of([100, 180, 260, 400, 410, 900, 950]) == 3200
```

It builds, and every check holds.

### T0416 Wrapping and saturating sums and differences at the ends of u8

```
low: u8 = 5
high: u8 = 250

check high +% 10 == 4
check high +| 10 == 255
check low -% 10 == 251
check low -| 10 == 0
```

It builds, and every check holds.

### T0417 Wrapping and saturating products at the ends of u8

```
sixteen: u8 = 16
twenty: u8 = 20

check sixteen *% 16 == 0
check sixteen *| 16 == 255
check twenty *% 13 == 4
check twenty *| 12 == 240
```

It builds, and every check holds.

### T0418 Wrapping and saturating at the ends of i8

```
top: i8 = 127
bottom: i8 = -128
near_top: i8 = 120
near_bottom: i8 = -120

check top +% 1 == -128
check bottom -% 1 == 127
check near_top +| 10 == 127
check near_bottom -| 10 == -128
check near_bottom -% 10 == 126
```

It builds, and every check holds.

### T0419 Wrapping and saturating at a type's range rule

```
type Percent: u8 ? 0..100

level: Percent = 95
empty: Percent = 3

check level +| 10 == 100
check level +% 10 == 4
check empty -| 10 == 0
check empty -% 10 == 94
```

It builds, and every check holds. level +% 10 wraps around the 101 values of the rule, so 105
becomes 4.

### T0420 The result takes the left operand's type

```
bump(total: u16, more: u8) = u16 -> total +% more

grow(count: u8, more: u8) = u8 -> count +| more

check bump(65535, 1) == 0
check bump(65000, 200) == 65200
check grow(200, 100) == 255
```

It builds, and every check holds. The u8 on the right of +% widens into u16, and grow builds where
count + more would stop with V0501.

### T0421 A right operand that does not fit the left operand's type

```
bump(count: u8, more: u16) = u8 -> count +% more
```

The build stops with V0501 at line 1.

### T0422 Operands of different signs

```
nudge(reading: u16, offset: i8) = u16 -> reading +| offset
```

The build stops with V0509 at line 1.

### T0423 A float operand

```
type Angle: f32 ? -180.0..180.0

turn(heading: Angle, by: Angle) = Angle -> heading +| by
```

The build stops with V0509 at line 3.

### T0424 A bare literal takes the left operand's type

```
counter: u8 = 255
level: i16 = -32768

check counter +% 1 == 0
check level -| 1 == -32768
```

It builds, and every check holds.

### T0425 Wrapping and saturating operators in the order of operators

```
type Nibble: u8 ? 0..15

base: u8 = 250
step: Nibble = 3
scale: Nibble = 2

check base +% step * scale == 0
check base +% step *% scale == 0
check base -| step *| scale == 244
check (base +% step) * scale == 506
```

It builds, and every check holds, because *% and *| bind as * does and +% and -| bind as + does, so
each product is taken first.

### T0426 A sum checked against a type with a when

```
add_reading(total: u16, more: u16) = Maybe<u16> {
    when total + more {
        sum if sum <= 65535 -> Some(sum)
        _ -> Nothing
    }
}

stored_or_zero(total: u16, more: u16) = u16 {
    when add_reading(total, more) {
        Some(sum) -> sum
        Nothing -> 0
    }
}

check stored_or_zero(65000, 500) == 65500
check stored_or_zero(65000, 600) == 0
```

It builds, and every check holds.

## Conversions and operator order

### T0501 as, wrap, clamp, bits and silent widening

```
wide: u32 = 300
checked: u16 = wide as u16
low_bits: u8 = wrap(wide, u8)
limited: u8 = clamp(wide, u8)
signed: i32 = bits(wide, i32)
widened: u64 = wide

check checked == 300
check low_bits == 44
check limited == 255
check signed == 300
check widened == 300
```

It builds, and every check holds.

### T0502 A u32 put in a u16 with no conversion

```
narrow(value: u32) = u16 -> value
```

The build stops with V0501 at line 1, because a u32 may not fit a u16.

### T0503 An as not proven at Timing

```
type Speed: u16 ? 0..4000

strict_speed(request: u16) = Speed -> request as Speed
```

The build stops with V0508 at line 3.

### T0504 An as not proven at Flow

```
type Speed: u16 ? 0..4000

strict_speed(request: u16) = Speed -> request as Speed
```

It builds with proof = Flow in build.ves, and a request over 4000 faults at run time.

### T0505 clamp forces a value into a range rule

```
type Speed: u16 ? 0..4000

forced_speed(request: u16) = Speed -> clamp(request, Speed)

check forced_speed(5000) == 4000
check forced_speed(1200) == 1200
```

It builds, and every check holds.

### T0506 as to an integer rounds ties to even

```
two_and_half: fixed32 = 2.5
three_and_half: fixed32 = 3.5
rounded_down: u8 = two_and_half as u8
rounded_up: u8 = three_and_half as u8

check rounded_down == 2
check rounded_up == 4
```

It builds, and every check holds.

### T0507 Operator precedence

```
wide: u32 = 300
answer: u16 = 2 + 3 * 4
doubled: u32 = wide as u16 * 2

check answer == 14
check doubled == 600
```

It builds, and every check holds.

### T0508 A chained comparison

```
ordered(first: u8, second: u8, third: u8) = bool -> first < second < third
```

The build stops with V0110 at line 1.

### T0509 A bitwise operator beside a comparison

```
top_set(flags: u8) = bool -> flags & 0x80 != 0
```

The build stops with V0505 at line 1.

### T0510 Two bitwise operators mixed

```
mixed(value: u8) = u8 -> value << 1 ^ 0x07
```

The build stops with V0505 at line 1.

### T0511 and with or and no parentheses

```
ready(first: bool, second: bool, third: bool) = bool -> first and second or third
```

The build stops with V0505 at line 1.

### T0512 Logic and bitwise operators with parentheses

```
flags: u8 = 0x81
first: u8 = 0x01
second: u8 = 0x02
third: u8 = 0x04
top_set: bool = (flags & 0x80) != 0
combined: u8 = first | second | third
either: bool = (top_set and false) or true
blocked: bool = not top_set and true

check top_set == true
check combined == 7
check either == true
check blocked == false
```

It builds, and every check holds.

### T0513 A sign change with no conversion

```
to_unsigned(value: i16) = u16 -> value
```

The build stops with V0501 at line 1, because an i16 may be below 0.

### T0514 A value of a declared type whose rule fits a smaller type

```
type Level: u16 ? 0..1000

type Reading: record {
    level: Level
    channel: u8
}

as_signed(level: Level) = i16 -> level

latest() = Level -> 640

reading: Reading = Reading { level = 640, channel = 2 }
from_field: i16 = reading.level
from_call: i16 = latest()

check as_signed(1000) == 1000
check from_field == 640
check from_call == 640
```

It builds, and every check holds, because the rule of Level puts every value in 0..1000, which fits
an i16.

### T0515 A value of a declared type whose rule may not fit

```
type Level: u16 ? 0..40000

as_signed(level: Level) = i16 -> level
```

The build stops with V0501 at line 3.

### T0516 The ranges a V0501 message names

```
type Level: u16 ? 0..1000

shrink(level: Level) = u8 {
    small: u8 = level
    small
}
```

The build stops with V0501 at line 4. The message says that level is 0..1000, from the rule of its
type Level on line 1, and that small holds 0..255, from its type u8 on line 4. Its help lines offer
a fix, such as clamp(level, u8) or a when that splits the range.

## Types

### T0601 Rules on types

```
type Speed: u16 ? 0..4000
type Even: u16 ? value % 2 == 0

cruise: Speed = 2000
four: Even = 4

check Speed::low == 0
check Speed::high == 4000
check cruise == 2000
```

It builds, and every check holds.

### T0602 A value outside its type's range rule

```
type Speed: u16 ? 0..4000

too_fast: Speed = 5000
```

The build stops with V0412 at line 3.

### T0603 A value that breaks a rule naming value

```
type Even: u16 ? value % 2 == 0

five: Even = 5
```

The build stops with V0412 at line 3.

### T0604 A type built on another type

```
type Speed: u16 ? 0..4000
type HighSpeed: Speed ? value >= 3000

top: HighSpeed = 3500
```

It builds.

### T0605 A value that breaks the rule of the base type

```
type Speed: u16 ? 0..4000
type HighSpeed: Speed ? value >= 3000

top: HighSpeed = 4500
```

The build stops with V0412 at line 4.

### T0606 A tuple read through a pattern

```
split(word: u16) = (u8, u8) -> (word >> 8, wrap(word, u8))

high_part(word: u16) = u8 {
    (high, _) = split(word)
    high
}

check high_part(0x1234) == 0x12
```

It builds, and every check holds.

### T0607 A type name in small letters

```
type speed: u16 ? 0..4000
```

The build stops with V0112 at line 1.

## Choices

### T0701 Choices with tags

```
type SensorFault: choice -> u8 {
    Short
    Open
}

type MemoryKind: choice -> u32 {
    Usable = 1
    Reserved = 2
    Firmware = 4
}

last_fault: SensorFault = Open
first_kind: MemoryKind = Usable
```

It builds.

### T0702 Two cases with one tag value

```
type MemoryKind: choice -> u32 {
    Usable = 1
    Reserved = 1
}
```

The build stops with V0309 at line 3.

### T0703 A case written with a dot

```
type SensorFault: choice -> u8 {
    Short
    Open
}

last_fault: SensorFault = SensorFault.Open
```

The build stops with V0113 at line 6.

### T0704 A user choice with a library case name

```
type Outcome: choice -> u8 {
    Done
    Failed
}
```

The build stops with V0308 at line 2.

### T0705 Range cases and a value that stays a number

```
type Celsius: choice ? -40..125 -> i16 {
    Cold ? -40..-21
    Normal ? -20..85
    Hot ? 86..125
}

peak: Celsius = 90

check peak == 90
```

It builds, and every check holds.

### T0706 Range cases that overlap

```
type Celsius: choice ? -40..125 -> i16 {
    Cold ? -40..-21
    Normal ? -20..86
    Hot ? 86..125
}
```

The build stops with V0304 at line 4.

### T0707 A gap between range cases

```
type Celsius: choice ? -40..125 -> i16 {
    Cold ? -40..-22
    Normal ? -20..85
    Hot ? 86..125
}
```

The build stops with V0303 at line 1.

### T0708 Range cases that cover the whole type with no rule

```
type Level: choice -> u8 {
    Low ? 0..99
    High ? 100..255
}

reading: Level = 150
```

It builds.

### T0709 Range cases that miss part of the type

```
type Level: choice -> u8 {
    Low ? 0..99
    High ? 100..200
}
```

The build stops with V0303 at line 1.

### T0710 Cases that carry a value

```
type Speed: u16 ? 0..4000

type Step: record {
    x: i16
    y: i16
}

type Command: choice -> u8 {
    Stop
    Run: Speed
    Move: Step
}

go: Command = Run(2000)
walk: Command = Move(Step { x = 1, y = 2 })
halt: Command = Stop
found: Maybe<u8> = Some(3)
missing: Maybe<u8> = Nothing
```

It builds.

### T0711 A carried value that breaks its rule

```
type Speed: u16 ? 0..4000

type Command: choice -> u8 {
    Stop
    Run: Speed
}

go: Command = Run(5000)
```

The build stops with V0412 at line 8.

### T0712 Two choices in one module that share a case

The file src/sensor/state.ves holds this module.

```
module Sensor::State {
    type SensorFault: choice -> u8 {
        Short
        Open
    }

    type Valve: choice -> u8 {
        Open
        Closed
    }
}
```

The file src/main.ves holds this.

```
limit: u16 = 1000
```

The build stops with V0202 at line 8 of src/sensor/state.ves.

## Records

### T0801 A record built with every field

```
type Gains: record {
    proportional: fraction16
    integral: fraction16
} ? integral <= proportional

gains: Gains = Gains { proportional = 0.5, integral = 0.25 }

check gains.integral == 0.25
check gains.proportional == 0.5
```

It builds, and every check holds.

### T0802 A record built with a field missing

```
type Gains: record {
    proportional: fraction16
    integral: fraction16
} ? integral <= proportional

gains: Gains = Gains { proportional = 0.5 }
```

The build stops with V0210 at line 6.

### T0803 A record built with a field twice

```
type Gains: record {
    proportional: fraction16
    integral: fraction16
} ? integral <= proportional

gains: Gains = Gains { proportional = 0.5, integral = 0.25, integral = 0.125 }
```

The build stops with V0210 at line 6.

### T0804 A record that breaks its rule

```
type Gains: record {
    proportional: fraction16
    integral: fraction16
} ? integral <= proportional

gains: Gains = Gains { proportional = 0.25, integral = 0.5 }
```

The build stops with V0412 at line 6.

### T0805 A record built across lines

```
type Gains: record {
    proportional: fraction16
    integral: fraction16
} ? integral <= proportional

gains: Gains = Gains {
    proportional = 0.5,
    integral = 0.25,
}

check gains.integral == 0.25
```

It builds, and every check holds.

## Generics and qualifiers

### T0901 A generic function used with two types

```
first_of(items: [T; ..8]) = Maybe<T> {
    when items {
        [] -> Nothing
        [head, ..] -> Some(head)
    }
}

readings: [u16; 3] = [7, 8, 9]
flags: [bool; 2] = [true, false]
first_reading: Maybe<u16> = first_of(readings)
first_flag: Maybe<bool> = first_of(flags)
```

It builds, with one copy of first_of for u16 and one for bool.

### T0902 A record with a type parameter

```
type Pair<T>: record {
    left: T
    right: T
}

point: Pair<u8> = Pair { left = 1, right = 2 }

check point.right == 2
```

It builds, and every check holds.

## Units and frames

### T1001 Values that carry units

```
unit rpm
unit mm
unit tick

target_speed: fixed32 of rpm = 1200
boost: fixed32 of rpm = 300
total_speed: fixed32 of rpm = target_speed + boost
feed_rate: fixed32 of mm per tick = 12

check total_speed == 1500
```

It builds, and every check holds.

### T1002 Values of two units added

```
unit rpm
unit volt

target_speed: fixed32 of rpm = 1200
supply: fixed32 of volt = 12
mixed: fixed32 of rpm = target_speed + supply
```

The build stops with V0610 at line 6.

### T1003 Values in one frame

```
frame body

pitch: fixed32 in body = 10
roll: fixed32 in body = 5
tilt: fixed32 in body = pitch + roll

check tilt == 15
```

It builds, and every check holds.

### T1004 Values of two frames mixed

```
frame body
frame world

pitch: fixed32 in body = 10
heading: fixed32 in world = 5
combined: fixed32 in body = pitch + heading
```

The build stops with V0611 at line 6.

### T1005 A fresh value passed as it arrives

```
type Speed: u16 ? 0..4000

throttle(speed: fresh<Speed, 5ms>) = u16 -> speed / 4

reactor Governor {
    var level: u16 = 0
    input speeds: Speed

    on input speeds(speed) {
        level = throttle(speed)
    }
}
```

It builds.

### T1006 A value older than its fresh limit

```
type Speed: u16 ? 0..4000

throttle(speed: fresh<Speed, 5ms>) = u16 -> speed / 4

reactor Governor {
    var recent: Speed = 0
    var level: u16 = 0
    input speeds: Speed

    on input speeds(speed) {
        recent = speed
    }

    on every 10ms {
        level = throttle(recent)
    }
}
```

The build stops with V0620 at line 15.

### T1007 A unit used before it is declared

```
distance: fixed32 of m = 12
```

The build stops with V0201 at line 1.

## Functions and modes

### T1101 A body after -> and a body in braces

```
double(value: u8) = u16 -> value * 2

triple(value: u8) = u16 {
    value * 3
} $ {
    stack 16
}

check double(4) == 8
check triple(4) == 12
```

It builds, and every check holds.

### T1102 A change parameter

```
record_hit(change counter: u32) = none {
    counter = counter +% 1
}

reactor Ticker {
    var hits: u32 = 0

    on every 10ms {
        record_hit(hits)
    }
}
```

It builds.

### T1103 One value passed as change twice

```
swap_values(change first: u8, change second: u8) = none {
    held = first
    first = second
    second = held
}

reactor Swapper {
    var level: u8 = 1

    on every 10ms {
        swap_values(level, level)
    }
}
```

The build stops with V0520 at line 11.

### T1104 A take parameter

```
pass_on(take level: u8) = u8 -> level

twice(take level: u8) = u16 {
    moved = pass_on(level)
    moved * 2
}

check twice(4) == 8
```

It builds, and every check holds.

### T1105 A name used after take moved it

```
pass_on(take level: u8) = u8 -> level

twice(take level: u8) = u16 {
    moved = pass_on(level)
    moved + level
}
```

The build stops with V0521 at line 5.

### T1106 A change parameter moved out and given back

```
pass_on(take level: u8) = u8 -> level

refresh(change level: u8) = none {
    held = pass_on(level)
    level = held
}
```

It builds.

### T1107 A change parameter left with no value

```
pass_on(take level: u8) = u8 -> level

drain(change level: u8) = u8 -> pass_on(level)
```

The build stops with V0522 at line 3.

### T1108 A function that belongs to a type

```
type Speed: u16 ? 0..4000

Speed::halved(speed: Speed) = Speed -> speed / 2

check Speed::halved(3000) == 1500
```

It builds, and every check holds.

### T1109 A long signature with one parameter on each line

```
average_of_three(
    first_reading_value: u16,
    second_reading_value: u16,
    third_reading_value: u16,
) = u16 {
    (first_reading_value + second_reading_value + third_reading_value) / 3
}

check average_of_three(3, 6, 9) == 6
```

It builds, and every check holds.

### T1110 A copy parameter changed inside the function

```
type Entry: record {
    start: u32
    length: u32
}

trimmed(copy entry: Entry) = Entry {
    entry.length = entry.length -| 4096
    entry
}

original: Entry = Entry { start = 0x1000, length = 10000 }
shorter: Entry = trimmed(original)

check shorter.length == 5904
check original.length == 10000
```

It builds, and every check holds, because trimmed changes its own copy while original keeps its
length.

### T1111 A large value passed as a plain parameter

```
type Table: record {
    values: [u32; 64]
}

as_count(index: u32) = u32 -> index

total_of(table: Table) = u64 -> sum(table.values)

counts: Table = Table { values = map(0..63, as_count) }

check total_of(counts) == 2016
```

It builds, and every check holds. total_of reads the caller's 256 bytes and gets no copy of its own.

### T1112 A linear value passed as copy

```
type Token: record {
    id: u8
} $ {
    linear
}

renumber(copy token: Token) = u8 -> token.id

hand_over(take token: Token) = Token {
    id = renumber(token)
    Log::info("token {id}")
    token
}
```

The build stops with V0703 at line 10, where token is passed as copy. This tests a choice not yet
confirmed.

### T1113 A value passed as change and again as another argument

```
add_to(change total: u32, step: u32) = none {
    total = total +% step
}

reactor Doubler {
    var total: u32 = 1

    on every 10ms {
        add_to(total, total)
    }
}
```

The build stops with V0523 at line 9.

### T1114 An assignment to a plain parameter

```
halve(level: u16) = u16 {
    level = level / 2
    level
}
```

The build stops with V0213 at line 2.

## Rules and promises

### T1201 A named rule that holds at every call

```
ordered(earlier: u32, later: u32) = bool -> later >= earlier

elapsed(earlier: u32, later: u32) = u32 ? ordered(earlier, later) -> later - earlier

check elapsed(1000, 2000) == 1000
```

It builds, and every check holds.

### T1202 A call whose known values break a rule

```
midpoint(low: u32, high: u32) = u32 ? low <= high ! low..high -> low + ((high - low) / 2)

middle: u32 = midpoint(40, 20)
```

The build stops with V0413 at line 3.

### T1203 A rule not proven at a call

```
midpoint(low: u32, high: u32) = u32 ? low <= high ! low..high -> low + ((high - low) / 2)

reactor Halfway {
    var middle: u32 = 0
    input lows: u32

    on input lows(low) {
        middle = midpoint(low, 1000)
    }
}
```

The build stops with V0410 at line 8.

### T1204 A rule proven inside a when row

```
midpoint(low: u32, high: u32) = u32 ? low <= high ! low..high -> low + ((high - low) / 2)

reactor Halfway {
    var middle: u32 = 0
    input lows: u32

    on input lows(low) {
        when low {
            0..1000 -> middle = midpoint(low, 1000)
            _ -> middle = 1000
        }
    }
}
```

It builds.

### T1205 A rule that names the result

```
capped(value: u32) = u32 ? result <= 100 -> value
```

The build stops with V0415 at line 1.

### T1206 Promises about the result

```
type Percent: u8 ? 0..100

headroom(level: Percent) = Percent ! result + level == 100 -> 100 - level

midpoint(low: u32, high: u32) = u32 ? low <= high ! low..high -> low + ((high - low) / 2)

middle: u32 = midpoint(20, 40)

check headroom(30) == 70
check middle == 30
```

It builds, and every check holds.

### T1207 A promise that does not name result

```
type Percent: u8 ? 0..100

headroom(level: Percent) = Percent ! level <= 100 -> 100 - level
```

The build stops with V0416 at line 3.

### T1208 A promise not proven at Timing

```
bump(value: u8) = u16 ! result <= value -> value + 1
```

The build stops with V0411 at line 1.

### T1209 A promise not proven at Errors

```
bump(value: u8) = u16 ! result <= value -> value + 1
```

It builds with proof = Errors in build.ves, and the promise is checked at run time.

### T1210 A public function with an inferred rule left unwritten

The file src/table/lookup.ves holds this module.

```
module Table::Lookup {
    pick(table: [u8; 8], index: usize) = u8 {
        table[index]
    } $ {
        public
    }
}
```

The file src/main.ves holds this.

```
use Table::Lookup
```

The build stops with V0414 at line 2 of src/table/lookup.ves.

## Purity

### T1301 A pure function run at build time

```
square(value: u8) = u16 -> value * value

squares: [u16; 16] = map(0..15, square)

check squares[15] == 225
check squares[0] == 0
```

It builds, and every check holds.

### T1302 A call to Log keeps a function pure

```
noisy_double(value: u8) = u16 {
    Log::info("doubling {value}")
    value * 2
}

doubled: u16 = noisy_double(21)

check doubled == 42
```

It builds, and every check holds.

### T1303 A value built from a call that takes a capability

```
rate_of(clock: Clock) = u32 -> Clock::hertz(clock)

rate: u32 = rate_of(core_clock)
```

The build stops with V0211 at line 3.

## Function arguments

### T1401 A named function as an argument

```
double(value: u8) = u16 -> value * 2

doubled: [u16; 4] = map(0..3, double)

check doubled[0] == 0
check doubled[3] == 6
```

It builds, and every check holds.

### T1402 An anonymous function whose parameters are patterns

```
pairs_total(first: [u8; 4], second: [u8; 4]) = u16 {
    reduce(zip(first, second), 0, (total, (left, right)) -> total +| left +| right)
}

check pairs_total([1, 2, 3, 4], [1, 1, 1, 1]) == 14
```

It builds, and every check holds.

### T1403 A parameter of function type

```
apply_twice(value: u8, step: (u8) -> u8) = u8 -> step(step(value))

halve(value: u8) = u8 -> value / 2

check apply_twice(40, halve) == 10
```

It builds, and every check holds.

### T1404 A function argument stored in a value

```
halve(value: u8) = u8 -> value / 2

keep_step(step: (u8) -> u8) = none {
    saved = step
    Log::info("kept")
}
```

The build stops with V0803 at line 4.

### T1405 An anonymous function that uses a port in scope

```
reactor Sender {
    var readings: [u8; 4] = [1, 2, 3, 4]
    output bytes: u8

    on every 10ms {
        each(readings, (reading) -> send(bytes, reading))
    }
}
```

It builds.

## Claims

### T1501 Limits and a region in a function's $ block

```
type Percent: u8 ? 0..100

scale(level: Percent, full: u16) = u16 ! 0..full {
    (full * level) / 100
} $ {
    region iram
    cycles 400
    stack 64
}

check scale(50, 4000) == 2000
```

It builds, and every check holds.

### T1502 An entry with no effect

```
double(value: u8) = u16 {
    value * 2
} $ {
    unroll 4
}
```

The build stops with V0422 at line 4.

### T1503 A reaction entry on a function

```
double(value: u8) = u16 {
    value * 2
} $ {
    priority 2
}
```

The build stops with V0423 at line 4.

### T1504 A value entry on a type

```
type Block: [u8; 32] $ {
    zeroed
}
```

The build stops with V0423 at line 2.

### T1505 Entries on a type and on a value

```
type Block: [u8; 64] $ {
    align 32
    region sram
}

var samples: [i16; 64] $ {
    zeroed
    linear
    little
}
```

It builds.

### T1506 A loop that vectorizes

```
total_of(values: [u16; ..64]) = u32 {
    sum(values)
} $ {
    vectorized
}
```

It builds.

### T1507 A loop that does not vectorize

```
total_of(values: [u16; ..64]) = u32 {
    for value in values, reduce total: u32 = 0 {
        Log::info("adding {value}")
        total +| value
    }
} $ {
    vectorized
}
```

The build stops with V0421 at line 7.

## When and patterns

### T1601 Rows that name range cases

```
type Celsius: choice ? -40..125 -> i16 {
    Cold ? -40..-21
    Normal ? -20..85
    Hot ? 86..125
}

severity(reading: Celsius) = u8 {
    when reading {
        Cold -> 2
        Normal -> 0
        Hot -> 3
    }
}

check severity(100) == 3
check severity(-30) == 2
```

It builds, and every check holds.

### T1602 Two rows that match one value

```
digit(nibble: u8) = u8 ? nibble <= 15 {
    when nibble {
        0..9 -> 0x30 + nibble
        9..15 -> 0x57 + nibble
    }
}
```

The build stops with V0301 at line 4.

### T1603 A value that no row matches

```
describe(level: u8) = u8 {
    when level {
        0..99 -> 0
        101..255 -> 1
    }
}
```

The build stops with V0302 at line 2.

### T1604 Case patterns nested in a tuple

```
type SensorFault: choice -> u8 {
    Short
    Open
}

describe(fault: Maybe<SensorFault>, level: u8) = u8 {
    when (fault, level) {
        (Nothing, 0..99) -> 0
        (Nothing, 100..255) -> 1
        (Some(Short), _) -> 2
        (Some(Open), _) -> 3
    }
}

check describe(Some(Open), 5) == 3
check describe(Nothing, 150) == 1
```

It builds, and every check holds.

### T1605 A row that matches a held value and a row that binds

```
classify(sequence: u8, last: u8) = u8 {
    when sequence {
        ^last -> 0
        other -> 1
    }
}

check classify(3, 3) == 0
check classify(4, 3) == 1
```

It builds, and every check holds.

### T1606 Array patterns

```
last_or_zero(bytes: [u8; ..8]) = u8 {
    when bytes {
        [] -> 0
        [.., last] -> last
    }
}

check last_or_zero([1, 2, 3]) == 3
```

It builds, and every check holds.

### T1607 A record pattern

```
type Window: record {
    low: u8
    high: u8
} ? low <= high

centre(window: Window) = u8 {
    when window {
        Window { low, high } -> low + ((high - low) / 2)
    }
}

check centre(Window { low = 20, high = 40 }) == 30
```

It builds, and every check holds.

### T1608 A pattern assignment proven to match

```
message_header() = u8 {
    message: [u8; 3] = [0x7E, 0x01, 0x02]
    [header, ..] = message
    header
}

check message_header() == 0x7E
```

It builds, and every check holds.

### T1609 A pattern assignment not proven at Timing

```
reactor Reader {
    var latest: u8 = 0
    input readings: Maybe<u8>

    on input readings(reading) {
        Some(value) = reading
        latest = value
    }
}
```

The build stops with V0306 at line 6.

### T1610 A pattern assignment not proven at Flow

```
reactor Reader {
    var latest: u8 = 0
    input readings: Maybe<u8>

    on input readings(reading) {
        Some(value) = reading
        latest = value
    }
}
```

It builds with proof = Flow in build.ves, and a reading of Nothing faults at run time.

## Repetition and recursion

### T1701 for with reduce and a when inside

```
count_large(values: [u16; ..32]) = usize {
    for value in values, reduce total: usize = 0 {
        when value > 1000 {
            true -> total +| 1
            false -> total
        }
    }
}

check count_large([5, 2000, 3000]) == 2
```

It builds, and every check holds.

### T1702 for with collect

```
doubled_all(values: [u8; 4]) = [u16; 4] {
    for value in values, collect {
        Log::info("value {value}")
        value * 2
    }
}

check doubled_all([1, 2, 3, 4])[3] == 8
```

It builds, and every check holds.

### T1703 for that runs actions

```
reactor Reporter {
    var readings: [u8; 4] = [1, 2, 3, 4]

    on every 100ms {
        for reading in readings {
            Log::info("reading {reading}")
            Log::info("next")
        }
    }
}
```

It builds.

### T1704 Library functions over an array

```
values: [u8; 5] = [3, 9, 1, 7, 5]
largest: u8 = max(values)
smallest: u8 = min(values)
has_nine: bool = any(values, (value) -> value == 9)
all_small: bool = all(values, (value) -> value < 10)
big_count: usize = count(values, (value) -> value > 4)
first_big: Maybe<u8> = find(values, (value) -> value > 8)
kept: Bounded<u8, 5> = keep(values, (value) -> value > 4)

check largest == 9
check smallest == 1
check has_nine == true
check all_small == true
check big_count == 3
```

It builds, and every check holds.

### T1705 for over a range of bare numbers

```
sum_to_ten() = usize {
    for index in 1..10, reduce total: usize = 0 {
        Log::info("index {index}")
        total +| index
    }
}

check sum_to_ten() == 55
```

It builds, and every check holds.

### T1706 Tail recursion with decreases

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

check fields_end([2, 9, 9, 1, 5], 2, 0) == 5
```

It builds, and every check holds.

### T1707 Recursion with no decreases

```
fields_end(bytes: [u8; ..64], fields: usize, start: usize) = usize {
    when fields {
        0 -> start
        left -> when start < length(bytes) {
            true -> fields_end(bytes, left - 1, start + 1 + bytes[start])
            false -> start
        }
    }
}
```

The build stops with V0801 at line 5.

### T1708 A recursive call that is not a tail call

```
depth(levels: usize) = usize {
    when levels {
        0 -> 0
        left -> clamp(1 + depth(left - 1), usize)
    }
} $ {
    decreases levels
}
```

The build stops with V0804 at line 4.

## Wait

### T1801 A wait with a limit in cycles

```
read_byte(change usart: USART in On) = Waited<untrusted u8> {
    when wait usart.status.received within 1000 cycles {
        Done(_) -> Done(usart.data)
        Late -> Late
    }
}
```

It builds.

### T1802 A field read before the wait it needs

```
read_now(change usart: USART in On) = untrusted u8 -> usart.data
```

The build stops with V0901 at line 1.

## Faults

### T1901 A reaction that faults and restarts

```
type Speed: u16 ? 0..4000

reactor Governor {
    var target: Speed = 0
    input requests: u16

    on input requests(request) {
        target = request as Speed
    }
}
```

It builds with proof = Flow in build.ves. When a request over 4000 arrives, the as faults, target
keeps its old value and Governor restarts under the faults policy in build.ves.

### T1902 A crash record sent from on start

```
reactor Reporter {
    owns uart: USART = uart_line
    owns clock: Clock = apb1_clock
    owns records: Region = noinit

    on start {
        uart = UART::start(uart, clock, 115_200)
        Crashlog::send(records, uart)
    }
}

uart_line: USART = usart2 $ {
    pins pa2, pa3
}
```

It builds. Crashlog::send takes a port in the state On, since a record sent into a port that is off
would be lost in silence.

## Layouts and registers

### T2001 Two read fields that overlap

```
type SensorStatus: layout {
    busy: bool at bit 2 read
    mode: u8 at bit 0 width 4 read
}
```

The build stops with V0910 at line 3.

### T2002 A write to a read field

```
mark_ready(change usart: USART) = none {
    usart.status.ready = true
}
```

The build stops with V0907 at line 2.

### T2003 A read of a write field

```
current_divisor(usart: USART) = u16 -> usart.baud
```

The build stops with V0908 at line 1.

### T2004 An acknowledge field read, changed and written

```
type PinLines: layout {
    first: bool at bit 0 acknowledge
}

flip_first(change lines: PinLines) = none {
    lines.first = not lines.first
}
```

The build stops with V0902 at line 6.

### T2005 A read that clears a consume field it never uses

```
type Status: layout {
    received: bool at bit 5 consume
    ready: bool at bit 7 read
}

ready_now(change status: Status) = bool -> status.ready
```

The build succeeds and warns with V0903 at line 6.

### T2006 A packet with a byte order and a checksum

```
type Packet: layout {
    kind: u8 at byte 0
    speed: u16 big at byte 1
    sequence: u8 at byte 3
    crc: u8 at byte 4 checksum crc8
}

parse(bytes: [u8; ..8]) = Maybe<Packet> {
    when Packet::view(bytes) {
        Ok(packet) -> Some(packet)
        Bad(_) -> Nothing
    }
}

check Packet::size == 5
```

It builds, and every check holds.

### T2007 Fields with no position and a field that holds a length

```
type Message: layout {
    kind: u8 at byte 0
    count: u8 length entries
    entries: [u8; ..16]
}

check Message::size == 18
```

It builds, and every check holds.

### T2008 A device written through a plain parameter

```
turn_on(usart: USART) = none {
    usart.control.enable = true
}
```

The build stops with V0909 at line 2.

### T2009 A read field and a write field that share a position

```
type SensorData: layout {
    incoming: untrusted u8 at byte 4 read
    outgoing: untrusted u8 at byte 4 write
    control: u8 at byte 8
}

echo_byte(change sensor: SensorData) = none {
    sensor.outgoing = sensor.incoming
}
```

It builds.

## States and placement

### T2101 A function that returns a device in a new state

```
baud_divisor(clock: Clock, baud: u32) = u16 ? baud > 0 -> clamp(Clock::hertz(clock) / baud, u16)

start_usart(take usart: USART in Off, clock: Clock) = USART in On {
    usart.baud = baud_divisor(clock, 115_200)
    usart.control.receive = true
    usart.control.enable = true
    usart
}

reactor Serial {
    owns usart: USART = usart_line
    owns clock: Clock = apb1_clock

    on start {
        usart = start_usart(usart, clock)
    }
}

usart_line: USART = usart2 $ {
    pins pa2, pa3
}
```

It builds.

### T2102 A device passed in the wrong state

```
baud_divisor(clock: Clock, baud: u32) = u16 ? baud > 0 -> clamp(Clock::hertz(clock) / baud, u16)

start_usart(take usart: USART in Off, clock: Clock) = USART in On {
    usart.baud = baud_divisor(clock, 115_200)
    usart.control.receive = true
    usart.control.enable = true
    usart
}

reactor Serial {
    owns usart: USART = usart_line
    owns clock: Clock = apb1_clock

    on start {
        usart = start_usart(usart, clock)
        usart = start_usart(usart, clock)
    }
}

usart_line: USART = usart2 $ {
    pins pa2, pa3
}
```

The build stops with V0905 at line 16.

### T2103 A layout state in small letters

```
type ValveControl: layout {
    enable: bool at bit 13
}

type Valve: layout {
    control: ValveControl at byte 12
} states {
    shut ? control.enable == false
    Open ? control.enable == true
}
```

The build stops with V0112 at line 8.

### T2104 A single register placed in the device map

This test places its own register at an address, so the file build.ves holds this version, which
names target = CortexM4 in place of board.

```
flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }
iram: Region = Region { start = 0x2001_C000, size = 12KiB }
noinit: Region = Region { start = 0x2001_F000, size = 4KiB }
ccm: Region = Region { start = 0x1000_0000, size = 64KiB }
scratch: Allocator = Allocator { region = sram, size = 16KiB }

build: Project = Project {
    entry = "src/main.ves",
    target = CortexM4,
    image = Image { format = ELF, region = flash },
    regions = [flash, sram, iram, noinit, ccm],
    energy = "boards/stm32f405.energy",
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
}
```

The file src/main.ves holds this.

```
reset_control: u32 at 0xE000_ED0C
```

It builds, because 0xE000_ED0C lies in the system range of the Cortex M4 device map.

## Addresses and raw memory

### T2202 A layout view of raw memory before a jump

```
type ImageHeader: layout {
    magic: u32 at byte 0
    size: u32 at byte 4
    version: u16 at byte 8
    checksum: u32 at byte 12
}

application: addr = 0x0800_8000
vectors: addr = 0x0800_8200

start_application(change core: Core, storage: Region) = never {
    when ImageHeader::view(Memory::read_bytes(storage, application, ImageHeader::size)) {
        Ok(_) -> leave(core, storage)
        Bad(_) -> Boot::halt(core)
    }
}

leave(change core: Core, storage: Region) = never {
    when Boot::entry(storage, vectors) {
        Some(entry) -> Boot::jump(core, entry)
        Nothing -> Boot::halt(core)
    }
}
```

It builds.

### T2203 An entry point checked against a region

```
launch(change core: Core, storage: Region, raw: addr) = never {
    when Boot::entry(storage, raw) {
        Some(entry) -> Boot::jump(core, entry)
        Nothing -> Boot::halt(core)
    }
}
```

It builds.

### T2204 Memory lent to a function argument

```
type WordCount: usize ? 1..1024

fold_words(words: untrusted [u32; ..1024]) = untrusted u32 {
    reduce(words, 0, (total, word) -> total ^ word)
}

image_check(storage: Region, body: addr, words: WordCount) = u32 {
    validate(Memory::view(storage, body, words, fold_words))
}
```

It builds.

### T2205 An addr outside every region and device

```
application: addr = 0x3000_0000
```

The build stops with V0906 at line 1.

## Pools

### T2301 A pool item taken and given back

```
type Frame: dma [u8; 64] $ {
    region sram
}

reactor Buffers {
    var frames: Pool<Frame, 8> = Pool()

    on every 10ms {
        when Pool::get(frames) {
            Some(frame) -> Pool::give(frames, frame)
            Nothing -> Log::warn("no frame")
        }
    }
}
```

It builds.

### T2302 A pool item still held when its row ends

```
type Frame: dma [u8; 64] $ {
    region sram
}

reactor Buffers {
    var frames: Pool<Frame, 8> = Pool()

    on every 10ms {
        when Pool::get(frames) {
            Some(frame) -> Log::info("got a frame")
            Nothing -> Log::warn("no frame")
        }
    }
}
```

The build stops with V0701 at line 10.

## Allocator

### T2401 Space from the allocator given back

```
open_session(change store: Allocator, size: usize) = Maybe<Region> -> Allocator::get(store, size)

close_session(change store: Allocator, take space: Region) = none -> Allocator::give(store, space)
```

It builds.

### T2402 Space from the allocator never given back

```
leak(change store: Allocator, size: usize) = none {
    when Allocator::get(store, size) {
        Some(space) -> Log::info("got space")
        Nothing -> Log::warn("no space")
    }
}
```

The build stops with V0701 at line 3.

## Linear values and release

### T2501 A release called where a path ends

```
type Token: record {
    id: u8
} $ {
    linear
}

type Lease: record {
    token: Token
} $ {
    linear
    release end_lease
}

end_lease(take lease: Lease) = Token -> lease.token

begin(take token: Token) = Lease -> Lease { token = token }

borrow_once(change token: Token) = none {
    lease = begin(token)
    Log::info("leased")
}
```

It builds, and the report lists one call of end_lease at the end of borrow_once.

### T2502 A release that cannot give its parts back

```
type Token: record {
    id: u8
} $ {
    linear
}

type Lease: record {
    token: Token
} $ {
    linear
    release end_lease
}

end_lease(take lease: Lease) = Token -> lease.token

begin(take token: Token) = Lease -> Lease { token = token }

fresh_token() = Token -> Token { id = 1 }

hold() = none {
    lease = begin(fresh_token())
    Log::info("leased")
}
```

The build stops with V0702 at line 23, where hold ends.

### T2503 A linear value still held when a row ends

```
type Token: record {
    id: u8
} $ {
    linear
}

keep_if(take token: Token, wanted: bool) = Maybe<Token> {
    when wanted {
        true -> Some(token)
        false -> Nothing
    }
}
```

The build stops with V0701 at line 10.

### T2504 A linear value copied

```
type Token: record {
    id: u8
} $ {
    linear
}

first_token: Token = Token { id = 1 }
second_token: Token = first_token
```

The build stops with V0703 at line 8.

## Stacks

### T2601 A function run on a stack capability

```
worker() = none {
    Log::info("worker running")
} $ {
    stack 1536
}

run_worker(change core: Core, stack: Stack) = none -> CPU::on_stack(core, stack, worker)
```

It builds.

### T2602 A stack carved in on start from a region a reactor owns

```
reactor Runner {
    owns memory: Region = sram
    var worker_stack: Stack

    on start {
        worker_stack = Stack::carve(memory, 2KiB)
    }

    on every 100ms {
        Log::info("tick")
    }
}
```

It builds.

### T2603 A stack carved outside a function

```
worker_stack: Stack = Stack::carve(sram, 2KiB)

worker() = none {
    Log::info("worker running")
} $ {
    stack 1536
}

run_worker(change core: Core, stack: Stack) = none -> CPU::on_stack(core, stack, worker)
```

It builds, and the build carves worker_stack from sram when it lays out memory.

## DMA

### T2701 A transfer that is waited on or aborted

```
type Frame: dma [u8; 64] $ {
    region sram
}

fill(change channel: DMAChannel, usart: USART in On, take frame: Frame) = Frame {
    token = DMA::start(channel, frame, ref usart.data, 5)
    when wait token within 2000 cycles {
        Done(bytes) -> bytes
        Late -> DMA::abort(token)
    }
}
```

It builds.

### T2702 A buffer used while a token holds it

```
type Frame: dma [u8; 64] $ {
    region sram
}

fill(change channel: DMAChannel, usart: USART in On, take frame: Frame) = Frame {
    token = DMA::start(channel, frame, ref usart.data, 5)
    head: u8 = frame[0]
    when wait token within 2000 cycles {
        Done(bytes) -> bytes
        Late -> DMA::abort(token)
    }
}
```

The build stops with V1001 at line 7.

### T2703 A DMA controller register used outside DMA

```
reactor Mover {
    owns channel: DMAChannel = dma2_stream5

    on start {
        channel.address = 0x2000_0000
    }
}
```

The build stops with V1002 at line 5.

### T2704 A circular transfer with half and full reactions

```
type Ring: dma [u8; 64] $ {
    region sram
}

receive_ring: Ring $ {
    zeroed
}

reactor Receiver {
    owns usart: USART = usart_line
    owns channel: DMAChannel = dma1_stream5
    owns ring: Ring = receive_ring
    var receive: DMAToken
    output bytes: untrusted u8

    on start {
        receive = DMA::circular(channel, ring, ref usart.data)
    }

    on dma half receive(lower) {
        each(lower, (byte) -> send(bytes, byte))
    }

    on dma full receive(upper) {
        each(upper, (byte) -> send(bytes, byte))
    }
}

usart_line: USART = usart2 $ {
    pins pa2, pa3
}
```

It builds.

### T2705 A dma reaction with no circular token

```
type Ring: dma [u8; 64] $ {
    region sram
}

receive_ring: Ring $ {
    zeroed
}

reactor Receiver {
    owns usart: USART = usart_line
    owns channel: DMAChannel = dma1_stream5
    owns ring: Ring = receive_ring
    var receive: DMAToken
    output bytes: untrusted u8

    on start {
        receive = DMA::start(channel, ring, ref usart.data, 64)
    }

    on dma half receive(lower) {
        each(lower, (byte) -> send(bytes, byte))
    }
}

usart_line: USART = usart2 $ {
    pins pa2, pa3
}
```

The build stops with V1003 at line 20.

## Information flow

### T2801 An untrusted value used as an index

```
type Slot: usize ? 0..3

table: [u8; 4] = [1, 2, 3, 4]

lookup(slot: untrusted Slot) = u8 -> table[slot]
```

The build stops with V1101 at line 5.

### T2802 A branch on an untrusted value

```
classify(byte: untrusted u8) = u8 {
    when byte {
        0 -> 0
        _ -> 1
    }
}
```

The build stops with V1104 at line 2.

### T2803 A branch on a validated value

```
classify(byte: untrusted u8) = u8 {
    when validate(byte) {
        0 -> 0
        _ -> 1
    }
}
```

It builds, and the report lists the validate.

### T2804 An untrusted value used as a size

```
open_session(change store: Allocator, size: untrusted usize) = Maybe<Region> {
    Allocator::get(store, size)
}
```

The build stops with V1103 at line 2.

### T2805 A branch on a secret

```
check_key(key: secret u8) = u8 {
    when key {
        0 -> 0
        _ -> 1
    }
}
```

The build stops with V1102 at line 2.

### T2806 A secret compared in constant time and declassified

```
tags_match(expected: secret [u8; 16], given: [u8; 16]) = secret bool {
    difference = reduce(zip(expected, given), 0, (total, (wanted, got)) -> total | (wanted ^ got))
    difference == 0
}

accept(key: secret [u8; 16], tag: [u8; 16]) = bool -> declassify(tags_match(key, tag))
```

It builds, and the report lists the declassify in accept.

## Reactors and interrupts

### T2901 Ports joined by connect

```
reactor Source {
    output levels: u8

    on every 10ms {
        send(levels, 5)
    }
}

reactor Sink {
    var latest: u8 = 0
    input levels: u8

    on input levels(level) {
        latest = level
    }
}

connect Source.levels -> Sink.levels
```

It builds.

### T2902 A connect between ports of different types

```
reactor Source {
    output levels: u8

    on every 10ms {
        send(levels, 5)
    }
}

reactor Sink {
    var latest: u16 = 0
    input levels: u16

    on input levels(level) {
        latest = level
    }
}

connect Source.levels -> Sink.levels
```

The build stops with V1504 at line 18.

### T2903 Two reactors that own one capability

```
reactor Reader {
    owns uart: USART = uart_line

    on every 10ms {
        Log::info("reading")
    }
}

reactor Writer {
    owns uart: USART = uart_line

    on every 10ms {
        Log::info("writing")
    }
}

uart_line: USART = usart1 $ {
    pins pb6, pb7
}

uart_line: USART = usart1 $ {
    pins pb6, pb7
}
```

The build stops with V1503 at line 10.

### T2904 A reaction that touches another reactor's state

```
reactor First {
    var count: u8 = 0

    on every 10ms {
        count = count +% 1
    }
}

reactor Second {
    var mirror: u8 = 0

    on every 10ms {
        mirror = First.count
    }
}
```

The build stops with V1501 at line 13.

### T2905 A reactor var read before on start sets it

```
reactor Counter {
    var total: u16

    on start {
        total = total +| 1
    }
}
```

The build stops with V0209 at line 5.

### T2906 An atomic value shared with a raw interrupt

```
pulses: atomic u32 = 0

interrupt usart2 {
    Atomic::add(pulses, 1)
} $ {
    priority 0
}

reactor Tachometer {
    var measured: u32 = 0

    on every 1ms {
        measured = Atomic::swap(pulses, 0)
    }
}
```

It builds.

### T2907 A raw interrupt that touches a plain value

```
var hits: u32 = 0

interrupt usart2 {
    hits = hits +% 1
} $ {
    priority 0
}
```

The build stops with V1502 at line 4.

### T2908 Claims on reactions

```
reactor Sampler {
    var count: u32 = 0
    var ticks: u32 = 0

    on interrupt usart2 {
        count = count +% 1
    } $ {
        priority 3
        gap 1ms
        overrun drop
    }

    on every 1ms {
        ticks = ticks +% 1
    } $ {
        priority 4
        deadline 500us
        overrun fault
        stack 64
    }
}
```

It builds. Both reactions belong to one reactor, so they never overlap, and the interrupt reaction
runs first when both are ready.

### T2909 A rule on a reactor's state with a ghost var

```
type Speed: u16 ? 0..4000

reactor Governor {
    var target: Speed = 0
    ghost var received: u32 = 0
    input requests: u16
    ? target <= 3000

    on input requests(request) {
        received = received +% 1
        when request {
            0..3000 -> target = request
            _ -> target = 3000
        }
    }
}
```

It builds, and received takes no bytes in the image.

### T2910 A reactor rule not proven after a reaction

```
type Speed: u16 ? 0..4000

reactor Governor {
    var target: Speed = 0
    ghost var received: u32 = 0
    input requests: u16
    ? target <= 3000

    on input requests(request) {
        received = received +% 1
        target = clamp(request, Speed)
    }
}
```

The build stops with V1505 at line 12, where the reaction ends.

### T2911 An owns line with no type

```
reactor Serial {
    owns usart = usart2

    on every 10ms {
        Log::info("tick")
    }
}
```

The build stops with V0207 at line 2.

### T2912 A reactor var whose first value uses a capability

```
reactor Runner {
    owns memory: Region = sram
    var worker_stack: Stack = Stack::carve(memory, 2KiB)

    on every 100ms {
        Log::info("tick")
    }
}
```

The build stops with V0212 at line 3.

## Journals

### T3001 A journal with a migration

```
type Speed: u16 ? 0..4000

type Settings: journal in flash version 2 {
    gain: fraction16 = 0.5
    limit: Speed = 2000
    migrate from 1 {
        limit = clamp(old.limit * 40, Speed)
    }
}

save_limit(change settings: Settings, change storage: Region, limit: Speed) = none {
    settings.limit = limit
    Settings::commit(settings, storage)
}
```

It builds.

### T3002 A journal recovered into a reactor var in on start

```
type Speed: u16 ? 0..4000

type Settings: journal in flash version 1 {
    limit: Speed = 2000
}

reactor Motor {
    owns storage: Region = flash
    var settings: Settings

    on start {
        settings = Settings::recover(storage)
    }

    on every 10ms {
        Log::info("limit {settings.limit}")
    }
}
```

It builds.

### T3003 A journal recovered in a reactor var's first value

```
type Speed: u16 ? 0..4000

type Settings: journal in flash version 1 {
    limit: Speed = 2000
}

reactor Motor {
    owns storage: Region = flash
    var settings: Settings = Settings::recover(storage)

    on every 10ms {
        Log::info("limit {settings.limit}")
    }
}
```

The build stops with V0212 at line 9.

## The CPU and asm

### T3101 Instructions as typed functions

```
reverse_bits(word: u32) = u32 -> Arm::rbit(word)

narrow(total: i32) = i16 -> Arm::ssat(total, 16)

sleep(change core: Core) = none -> Arm::wfi(core)

check reverse_bits(1) == 0x8000_0000
```

It builds, and every check holds.

### T3102 Reserved registers

```
reserve r10
reserve r9 as frame_base: addr
```

It builds, and no generated code uses r9 or r10.

### T3103 An asm block in a naked function

```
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

It builds.

### T3104 An asm block outside a naked function

```
stack_top: addr = 0x2001_C000

reset_stub() = never {
    asm touches sp {
        ldr sp, =stack_top
        b Boot::startup
    }
}
```

The build stops with V1202 at line 4.

### T3105 A C library that uses a reserved register

```
reserve r9 as frame_base: addr

extern c "libvendor.a" {
    vendor_crc(data: [u8; ..64], size: usize) = u32 $ {
        stack 312
    }
}
```

The build stops with V1201 at line 3.

### T3106 An asm block that writes a register it does not name

```
reset_stub() = never {
    asm touches sp {
        movs r0, #1
        b Boot::startup
    }
} $ {
    naked
}
```

The build stops with V1204 at line 3.

### T3107 A naked function the processor runs out of

```
reset_stub() = never {
    asm touches r0 {
        movs r0, #1
    }
} $ {
    naked
}
```

The build stops with V1202 at line 3.

### T3108 The name of a reserved register in an asm block

```
reserve r9 as frame_base: addr

reset_stub() = never {
    asm touches frame_base {
        mov frame_base, sp
        b Boot::startup
    }
} $ {
    naked
}
```

It builds.

## The GPU

### T3201 A kernel on a target with no GPU

```
type RGB: record {
    red: u8
    green: u8
    blue: u8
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

The build stops with V1401 at line 15.

## Build time, generators and checks

### T3301 Build time evaluation that runs out of fuel

```
count_down(left: u64, steps: u64) = u64 {
    when left {
        0 -> steps
        rest -> count_down(rest - 1, steps +| 1)
    }
} $ {
    decreases left
}

steps_taken: u64 = count_down(18_446_744_073_709_551_615, 0)
```

The build stops with V1702 at line 10.

### T3302 A generator that declares the function its caller names

```
type Reading: record {
    channel: u8
    value: u16
}

make_dump(function_name: name, shape: type) = code {
    quote {
        ~function_name(value: ~shape) = none {
            ~(map(fields(shape), (field) -> quote { Log::info("~field = {value.~field}") }))
        }
    }
}

~make_dump(dump_reading, Reading)
```

It builds, and build/gen holds the expansion that declares dump_reading.

### T3303 A generator that declares a name of its own

```
type Reading: record {
    channel: u8
    value: u16
}

make_reset(shape: type) = code {
    quote {
        reset_value(value: ~shape) = none -> Log::info("reset")
    }
}

~make_reset(Reading)
```

The build stops with V1701 at line 8.

### T3304 Check lines proven and tested

```
type Percent: u8 ? 0..100

scale(level: Percent, full: u16) = u16 -> (full * level) / 100

check scale(50, 4000) == 2000
check for every level: Percent { scale(level, 4000) <= 4000 }
check for every a: u32, b: u32 { (a +% b) -% b == a }
```

It builds. The report gives the check over Percent as proven and the check over two u32 values as
tested, with its count and seed.

### T3305 A check line that is false

```
type Percent: u8 ? 0..100

scale(level: Percent, full: u16) = u16 -> (full * level) / 100

check scale(50, 4000) == 2001
```

The build stops with V1703 at line 5.

### T3306 A consteval function called with values known at build time

```
type Percent: u8 ? 0..100

limit_for(percent: Percent) = u16 {
    percent * 40
} $ {
    consteval
}

top_limit: u16 = limit_for(90)

check top_limit == 3600
```

It builds, every check holds, and the image holds no code for limit_for.

### T3307 A consteval function called with a value known only at run time

```
type Percent: u8 ? 0..100

limit_for(percent: Percent) = u16 {
    percent * 40
} $ {
    consteval
}

reactor Limiter {
    var limit: u16 = 0
    input levels: Percent

    on input levels(level) {
        limit = limit_for(level)
    }
}
```

The build stops with V1704 at line 14.

### T3308 consteval on a function that is not pure

```
bump(change counter: u32) = none {
    counter = counter +% 1
} $ {
    consteval
}
```

The build stops with V1705 at line 4.

## Limits and proof levels

### T3401 Cycles over the limit

```
total_of(values: [u32; 256]) = u64 {
    sum(values)
} $ {
    cycles 10
}
```

The build stops with V0420 at line 4.

### T3402 Stack over the limit

```
extern c "libvendor.a" {
    vendor_crc(data: [u8; ..64], size: usize) = u32 $ {
        stack 312
    }
}

checked_crc(data: [u8; ..64]) = u32 {
    validate(vendor_crc(data, length(data)))
} $ {
    stack 64
}
```

The build stops with V0424 at line 10.

### T3403 Bytes over the limit

```
total_of(values: [u32; 256]) = u64 {
    sum(values)
} $ {
    bytes 2
}
```

The build stops with V0425 at line 4.

### T3404 Energy over the limit

```
total_of(values: [u32; 256]) = u64 {
    sum(values)
} $ {
    energy 0.001uJ
}
```

The build stops with V0426 at line 4.

### T3405 A deadline not met

```
var history: [u32; 1024] $ {
    zeroed
    linear
}

reactor Summer {
    owns samples: [u32; 1024] = history
    var total: u64 = 0

    on every 10ms {
        total = sum(samples)
    } $ {
        deadline 1us
    }
}
```

The build stops with V0427 at line 13.

## C

### T3501 A C function with a stack figure

```
extern c "libvendor.a" {
    vendor_crc(data: [u8; ..64], size: usize) = u32 $ {
        stack 312
    }
}

checked_crc(data: [u8; ..64]) = u32 -> validate(vendor_crc(data, length(data)))
```

It builds, and the report lists the call of vendor_crc and the validate.

### T3502 A C function with no stack figure

```
extern c "libvendor.a" {
    vendor_crc(data: [u8; ..64], size: usize) = u32
}
```

The build stops with V0802 at line 2.

### T3503 A branch on a value from C

```
extern c "libvendor.a" {
    vendor_crc(data: [u8; ..64], size: usize) = u32 $ {
        stack 312
    }
}

crc_is_zero(data: [u8; ..64]) = bool {
    when vendor_crc(data, length(data)) {
        0 -> true
        _ -> false
    }
}
```

The build stops with V1104 at line 8.

## Documentation tags

### T3601 Tags above a type, a value and a function

```
@type """
A motor speed in revolutions per minute.
"""
type Speed: u16 ? 0..4000

@doc """
The speed the motor starts at.
"""
cruise: Speed = 2000

@function """
Doubles a speed.
"""
double(value: Speed) = u16 -> value * 2
```

It builds.

### T3602 A function tag above a type

```
@function """
A motor speed in revolutions per minute.
"""
type Speed: u16 ? 0..4000
```

The build stops with V1301 at line 1.

### T3603 A doc tag above a function

```
@doc """
Doubles a value.
"""
double(value: u8) = u16 -> value * 2
```

The build stops with V1301 at line 1.

### T3604 Tags above a module, a reactor and a reaction

The file src/motor/limits.ves holds this module.

```
@module """
Limits for the motor board.
"""
module Motor::Limits {
    @type """
    A motor speed in revolutions per minute.
    """
    type Speed: u16 ? 0..4000 $ {
        public
    }
}
```

The file src/main.ves holds this.

```
@doc """
Counts ticks of the system timer.
"""
reactor Ticker {
    var hits: u32 = 0

    @doc """
    Runs every ten milliseconds.
    """
    on every 10ms {
        hits = hits +% 1
    }
}
```

It builds.

### T3605 A documented module that uses the chip's ADC

The file src/sensors/analog.ves holds this module.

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

The file src/main.ves holds this.

```
limit: u16 = 1000
```

It builds, and ves debug prints each doc beside its item for h Sensors::Analog.

## build.ves

### T3701 Two regions that overlap

The file build.ves holds this.

```
flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }
iram: Region = Region { start = 0x2001_B000, size = 12KiB }
noinit: Region = Region { start = 0x2001_F000, size = 4KiB }
ccm: Region = Region { start = 0x1000_0000, size = 64KiB }
scratch: Allocator = Allocator { region = sram, size = 16KiB }

build: Project = Project {
    entry = "src/main.ves",
    board = FeatherF405,
    image = Image { format = ELF, region = flash },
    regions = [flash, sram, iram, noinit, ccm],
    energy = "boards/stm32f405.energy",
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
}
```

The file src/main.ves holds this.

```
limit: u16 = 1000
```

The build stops with V1601 at line 3 of build.ves.

### T3702 An image that does not fit its region

The file build.ves holds this.

```
flash: Region = Region { start = 0x0800_0000, size = 64 }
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
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
}
```

The file src/main.ves holds this.

```
limit: u16 = 1000
```

The build stops with V1602 at line 11 of build.ves.

### T3703 An allocator that does not fit its region

The file build.ves holds this.

```
flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }
iram: Region = Region { start = 0x2001_C000, size = 12KiB }
noinit: Region = Region { start = 0x2001_F000, size = 4KiB }
ccm: Region = Region { start = 0x1000_0000, size = 64KiB }
scratch: Allocator = Allocator { region = sram, size = 200KiB }

build: Project = Project {
    entry = "src/main.ves",
    board = FeatherF405,
    image = Image { format = ELF, region = flash },
    regions = [flash, sram, iram, noinit, ccm],
    energy = "boards/stm32f405.energy",
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
}
```

The file src/main.ves holds this.

```
limit: u16 = 1000
```

The build stops with V1603 at line 6 of build.ves.

### T3704 The project power limit exceeded

The file build.ves holds this.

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
    power = Power { energy = 0.001uJ, period = 1ms },
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
}
```

The file src/main.ves holds this.

```
reactor Ticker {
    var hits: u32 = 0

    on every 1ms {
        hits = hits +% 1
    }
}
```

The build stops with V0428 at line 14 of build.ves.

### T3705 A Project with a field missing

The file build.ves holds this.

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
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
}
```

The file src/main.ves holds this.

```
limit: u16 = 1000
```

The build stops with V0210 at line 8 of build.ves.

### T3706 A Project with a watchdog and a core assignment

The file build.ves holds this.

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
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
    watchdog = Watchdog { period = 50ms, requires = [Ticker] },
    cores = [CoreAssignment { index = 0, reactors = [Ticker] }],
}
```

The file src/main.ves holds this.

```
reactor Ticker {
    var hits: u32 = 0

    on every 1ms {
        hits = hits +% 1
    }
}
```

It builds, the watchdog is fed only when Ticker ran in its period, and Ticker runs on core 0.

## Chips, boards and pins

### T3801 A chip module name declared again

```
usart2: u16 = 5
```

The build stops with V0202 at line 1.

### T3802 A pin set up as an output

```
status_led: Pin = pa5 $ {
    output
}

reactor Status {
    owns led: Pin = status_led

    on start {
        GPIO::high(led)
    }
}
```

It builds, and the build sets pa5 as an output at boot.

### T3803 A raw interrupt on a line a pin names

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

It builds, and the build sets pa0 as an input and enables the line tach for its rising edges.

### T3804 Reactions on pin lines for falling and both edges

```
button_pin: Pin = pa1 $ {
    input
    interrupt button falling
}

door_pin: Pin = pa2 $ {
    input
    interrupt door both
}

reactor Panel {
    var presses: u32 = 0
    var door_changes: u32 = 0

    on interrupt button {
        presses = presses +% 1
    }

    on interrupt door {
        door_changes = door_changes +% 1
    }
}
```

It builds, and button runs on falling edges of pa1 and door on both edges of pa2.

### T3805 A pin set up as an analog input

```
battery_pin: Pin = pa4 $ {
    analog
}

reactor Battery {
    owns sense: Pin = battery_pin

    on every 100ms {
        Log::info("battery tick")
    }
}
```

It builds, and the build sets pa4 to analog mode at boot.

### T3806 A program's own wiring of a UART and a PWM

```
baud_divisor(clock: Clock, baud: u32) = u16 ? baud > 0 -> clamp(Clock::hertz(clock) / baud, u16)

start_usart(take usart: USART in Off, clock: Clock) = USART in On {
    usart.baud = baud_divisor(clock, 115_200)
    usart.control.receive = true
    usart.control.enable = true
    usart
}

radio: USART = usart1 $ {
    pins pb6, pb7
}

motor_pwm: PWM = pwm1 $ {
    pins pa8
}

reactor Link {
    owns usart: USART = radio
    owns clock: Clock = core_clock
    owns pwm: PWM = motor_pwm

    on start {
        usart = start_usart(usart, clock)
        pwm.compare = 500
    }
}
```

It builds, and the build joins pb6 and pb7 to usart1 and pa8 to pwm1 at boot.

### T3807 A pin entry on a value that holds no pin

```
limit: u16 = 1000 $ {
    output
}
```

The build stops with V0423 at line 2.

### T3808 A pins entry on a value that holds a pin

```
status_led: Pin = pa5 $ {
    pins pa6
}
```

The build stops with V0423 at line 2.

### T3809 A transfer on an SPI bus

```
exchange(change bus: SPI) = u16 -> SPI::transfer(bus, 0x8F)
```

It builds.

## First path programs on the Feather STM32F405

### T3901 Blinky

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

It builds. On the board, Blinky flips the Feather's red LED on pc1 every 500 ms.

### T3902 Echo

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

It builds, and the build enables the usart3 interrupt line. On the board, Echo sends back each byte
on USART3, pins pb10 and pb11, at 115200 bits per second.

### T3903 Console

```
baud_divisor(clock: Clock, baud: u32) = u16 ? baud > 0 -> clamp(Clock::hertz(clock) / baud, u16)

start_usart(take usart: USART in Off, clock: Clock) = USART in On {
    usart.baud = baud_divisor(clock, 115_200)
    usart.control.receive = true
    usart.control.enable = true
    usart
}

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

It builds. On the board, Console receives console bytes by DMA into a ring and sends each on its
bytes port, while the build turns on the clock and pins of the console.

### T3904 Blinky written for a chip with no SVD file

This test places its own layouts at addresses, so the file build.ves holds this version, which names
target = CortexM4 in place of board.

```
flash: Region = Region { start = 0x0800_0000, size = 1MiB }
sram: Region = Region { start = 0x2000_0000, size = 112KiB }
iram: Region = Region { start = 0x2001_C000, size = 12KiB }
noinit: Region = Region { start = 0x2001_F000, size = 4KiB }
ccm: Region = Region { start = 0x1000_0000, size = 64KiB }
scratch: Allocator = Allocator { region = sram, size = 16KiB }

build: Project = Project {
    entry = "src/main.ves",
    target = CortexM4,
    image = Image { format = ELF, region = flash },
    regions = [flash, sram, iram, noinit, ccm],
    energy = "boards/stm32f405.energy",
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = ResetBoard },
}
```

The file src/main.ves holds this.

```
type Ahb1Clocks: layout {
    gpio_a: bool at bit 0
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
    pin5_mode: PinMode at bit 10 width 2
    output_levels: u16 at byte 20
}

clocks: Clocks at 0x4002_3800
port_a: Pins at 0x4002_0000

reactor Blinky {
    owns enables: Clocks = clocks
    owns port: Pins = port_a

    on start {
        enables.ahb1.gpio_a = true
        port.pin5_mode = Output
    }

    on every 500ms {
        port.output_levels = port.output_levels ^ 0x0020
    }
}
```

It builds. On the board, Blinky flips pin 5 of port A every 500 ms.

## The Linux target

Each test here gives its own build.ves. Unless a test says otherwise, it is the build.ves from
section 13.7 of the reference.

### T4001 The example program

This test gives its own build.ves for the Linux target. The file build.ves holds this.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The file src/main.ves holds this.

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

It builds an ELF program. Started with ves run, it prints 0000000000001234 and ends with exit
code 0.

### T4002 Linux::exit as a never value in a when row

This test gives its own build.ves for the Linux target. The file build.ves holds this.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The file src/main.ves holds this.

```
digit_byte(value: u8) = Maybe<u8> {
    when value {
        0..9 -> Some(0x30 + value)
        _ -> Nothing
    }
}

reactor Main {
    owns out: Stdout = stdout

    on start {
        byte: u8 = when digit_byte(7) {
            Some(found) -> found
            Nothing -> Linux::exit(2)
        }
        Linux::write(out, byte)
        Linux::exit(0)
    }
}
```

It builds, because a never value fits where the row needs a u8. Started with ves run, it prints 7
and ends with exit code 0.

### T4003 An x86 instruction a process may run

This test gives its own build.ves for the Linux target. The file build.ves holds this.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The file src/main.ves holds this.

```
crc_step(crc: u32, word: u32) = u32 -> X86::crc32c(crc, word)

reactor Main {
    on start {
        Linux::exit(0)
    }
}
```

It builds.

### T4004 An x86 instruction a process may not run

This test gives its own build.ves for the Linux target. The file build.ves holds this.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The file src/main.ves holds this.

```
beep(change ports: IOPorts) = none -> X86::outb(ports, 0x61, 3)

reactor Main {
    on start {
        Linux::exit(0)
    }
}
```

The build stops with V1203 at line 1 of src/main.ves.

### T4005 A reaction on an interrupt line

This test gives its own build.ves for the Linux target. The file build.ves holds this.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The file src/main.ves holds this.

```
reactor Main {
    var ticks: u32 = 0

    on interrupt usart1 {
        ticks = ticks +% 1
    }
}
```

The build stops with V1506 at line 4 of src/main.ves.

### T4006 A raw interrupt

This test gives its own build.ves for the Linux target. The file build.ves holds this.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The file src/main.ves holds this.

```
pulses: atomic u32 = 0

interrupt tick {
    Atomic::add(pulses, 1)
} $ {
    priority 0
}
```

The build stops with V1506 at line 3 of src/main.ves.

### T4007 A board named for the Linux target

This test gives its own build.ves, which adds a board field to the one from section 13.7. The file
build.ves holds this.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    board = FeatherF405,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The file src/main.ves holds this.

```
reactor Main {
    on start {
        Linux::exit(0)
    }
}
```

The build stops with V1605 at line 4 of build.ves.

### T4008 The Timing proof level on the Linux target

This test gives its own build.ves, which asks for proof = Timing in the one from section 13.7. The
file build.ves holds this.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Timing,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The file src/main.ves holds this.

```
reactor Main {
    on start {
        Linux::exit(0)
    }
}
```

The build stops with V1604 at line 5 of build.ves, because the kernel can stop a process at any
time.

### T4009 Log on the Linux target

This test gives its own build.ves for the Linux target. The file build.ves holds this.

```
build: Project = Project {
    entry = "src/main.ves",
    target = LinuxX86_64,
    image = Image { format = ELF },
    proof = Contracts,
    faults = Restart { limit = 3, within = 1s, then = Exit },
}
```

The file src/main.ves holds this.

```
reactor Main {
    on start {
        Log::info("starting")
        Linux::exit(0)
    }
}
```

It builds. Started with ves run, it writes the line starting to standard error, prints nothing to
standard output and ends with exit code 0.

## Not covered

`tests/reference` holds a case for each sentence of the reference that no case here covers, among
them the shifts, results past 64 bits, the escapes in a text, private linear types, parts of lists
and the checks at each proof level. These points have no case anywhere:

- V0507, which is out of use.
- V1006 and V1007, the faults of a DMA transfer. QEMU models no DMA controller for the STM32F405.
- Reasons of the user for Bad, the life of an addr made with ref, a layout field split into cases on
  a tag, validate on records and foreign rtos, which section 28 of the reference leaves open.
- Vector loops, page tables, DRAM and the other parts that section 28 lists
  as planned.
- Pull resistors, drive speed, open drain and the settings of the clock tree, which section 28
  leaves open.
- Whether a plain parameter is passed in registers or by its address, because the program cannot
  tell which.
