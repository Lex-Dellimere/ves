# Sensor

Sensor holds drivers for the sensors of machines that move. The MPU-6050 on I2C and the ICM-42688-P
on SPI measure turns and pushes, the BMP388 and the MS5611 the pressure of the air on either bus,
the QMC5883L and the QMC5883P the field of the Earth, and the AS5047P the angle of a shaft. Encoder
counts the steps of knobs, motors and measuring wheels. Its modules are in `stdlib/sensor`.

Say how the chip sits in the machine by two of its printed axes: the one that points to the front,
and the one that points to the ground. The build stops when both are the same.

`read` wakes the sensor, asks it ten times a second who it is, and wakes it again after a loss of
power. A broken wire gives `Nothing`, and never a machine that lies still.

```
use Flight::Motion
use Sensor::ICM42688P::Reading
use Sensor::Placing

@doc """
A chip that hangs below its board, with the Y that is printed on it to the front of the machine.
"""
hanging: Placing::Placing = Placing::Placing { forward = Y, down = Z }

@doc """
What the chip says when the machine lies still but leans to the right: a push of 0.17 g along its X
and of 0.98 g against its Z. The first two bytes are its warmth, and the last six its turns.
"""
bytes: Reading::Bytes = [
    0x03, 0xE8, 0x01, 0x64, 0x00, 0x00, 0xF8, 0x1F, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
]

find_thousandths(push: Motion::Push) = i32 -> clamp(push * 1000.0, i32)

reactor Main {
    on start {
        when Reading::is_dead(bytes) {
            true -> Log::info("a wire is broken")
            false -> {
                motion = Reading::turn_to_machine(hanging, bytes)
                forward = find_thousandths(motion.push[0])
                right = find_thousandths(motion.push[1])
                down = find_thousandths(motion.push[2])
                Log::info("forward {forward}, right {right}, down {down} thousandths of g")
            }
        }

        Linux::exit(0)
    }
}
```

An MPU-6050 sits at the address 0x68, or at 0x69 when its pin AD0 is high. When no measurement
comes, `sensor.trouble` says why: `NoAnswer` for a wire, the supply or the wrong address, and
`OtherChip` with what the chip calls itself. Many cheap boards carry copies. Lay the board flat and
see whether it feels 1 g.

Boards with the name GY-271 carry either compass chip, each with an address of its own. The driver
looks for both, so ask `find_address` before each order.

Beside motors and screws a compass is useless until it has learned what they do. Give each field to
`Learning::add` while you turn the machine around in all directions. `Learning::find_missing_side`
names the side that has to point to the ground next. `Correction::pack` makes ten numbers of the
result for a journal in flash.

A cart or a boat learns with `GroundLearning` in one turn on flat ground. Give it the angle between
the field and the ground at your place, which maps name. Its heading holds as long as it leans by a
few degrees only.

`Compass::find_heading` holds while the machine leans, since it knows where down is. For a machine
that moves, `Attitude::follow_heading` draws the yaw of the turning sensor to it, so that it no
longer drifts away.

An encoder with two outputs tells which way it turns by which of them changes first. Give both
levels to `Encoder::note` at each change, in an interrupt for both edges of both pins.
`examples/robot/square` does that for two wheels. The timers of the STM32F405 count by themselves,
so take `Encoder` of the chip there.

`find_order` says which bytes to send, `OverI2C::obey` or `OverSPI::obey` carries that out, and
`hear` takes the answer. So a driver needs no bus of its own, and a program can move the bytes
itself.

## Turns and pushes

### Sensor::MPU6050

The MPU-6050, a cheap sensor that measures turns and pushes over I2C.

```
usual_address: u8 = 0x68
```

The address while the pin AD0 is low or joined to nothing on the board.

```
other_address: u8 = 0x69
```

The address while AD0 is high.

```
type Trouble: choice -> u8 {
    NoAnswer
    OtherChip: u8
}
```

NoAnswer stands for a wire, the supply, or the other address. OtherChip holds what the chip says in
place of 0x68.

```
type Sensor: record {
    placing: Placing::Placing
    stage: Stage
    since: Time::Moment
    setting: SettingNumber
    trouble: Maybe<Trouble>
}
```

since is the moment in which the stage began, or in which the sensor last said that it is on.
trouble says why no measurement comes.

```
make_sensor(placing: Placing::Placing) = Sensor ? Placing::is_possible(placing)
```

placing says how the chip sits in the machine, such as Placing::flat.

```
find_order(sensor: Sensor, now: Time::Moment) = Order::Order
```

Says what to do on the bus. Give the answer to hear.

```
hear(change sensor: Sensor, answer: Order::Answer, now: Time::Moment) = Maybe<Motion::Motion>
```

Takes the answer to the last order. now has to be the moment that find_order got.

### Sensor::ICM42688P

The ICM-42688-P, a sensor for flight that measures turns and pushes 1000 times a second over SPI.

```
type Sensor: record {
    placing: Placing::Placing
    stage: Stage
    since: Time::Moment
    warmth: Maybe<Reading::Warmth>
}
```

since is the moment in which the stage began, or in which the sensor was last asked who it is.
warmth is that of the last measurement since then.

```
make_sensor(placing: Placing::Placing) = Sensor ? Placing::is_possible(placing)
```

placing says how the chip sits in the machine, such as Placing::flat.

```
read(
    change sensor: Sensor,
    change bus: SPI,
    change select: Pin,
    now: Time::Moment,
) = Maybe<Motion::Motion>
```

Call it once a millisecond. It wakes the sensor first, and again after a loss of power, and gives
Nothing until the sensor measures. The bus may run at up to 24 MHz.

## The way to north

### Sensor::Compass

The way that a machine looks, from the magnetic field around it. It holds while the machine leans.

```
type Heading: f32 ? 0.0..360.0
```

In degrees, from north by way of east.

```
type View: choice -> u8 {
    Toward: Heading
    Disturbed
    Unclear
}
```

Disturbed means that a magnet, iron or the wire of a motor is near. Nobody can tell when it turns
the field and leaves its strength and its angle to the ground as they are. Unclear means that the
nose points to the sky or to the ground, or that a magnetic pole is near.

```
find_heading(
    correction: Correction::Correction,
    field: Field::Field,
    down: Motion::Down,
) = View
```

down comes from Attitude::find_down, or from find_down while the machine rests.

```
type Declination: f32 ? -180.0..180.0
```

How far magnetic north lies east of true north, in degrees. Maps name it for each place, such as 4
in Berlin and -13 in New York.

```
find_true_heading(heading: Heading, declination: Declination) = Heading
```

The heading from true north, as maps and satellites count it.

```
find_down(push: [Motion::Push; 3]) = Maybe<Motion::Down>
```

Where down is for a machine that rests, from what pushes it. Gives nothing while it falls or is
thrown.

### Sensor::QMC5883

The QMC5883L and the QMC5883P, compass chips on I2C. Shops sell boards with either one under the
same name, GY-271, so the driver looks for both.

```
type Chip: choice -> u8 {
    L
    P
}
```

The last letter of the name.

```
type Address: u8 ? 0x0D..0x2C
```

```
type Trouble: choice -> u8 {
    NoAnswer
    OtherChip: u8
    TooStrong
}
```

NoAnswer stands for a wire or the supply. OtherChip holds what a chip says that has the address of a
compass and is none. TooStrong means that a magnet or the wire of a motor is so near that the chip
can't measure it.

```
type Sensor: record {
    placing: Placing::Placing
    chip: Chip
    stage: Stage
    since: Time::Moment
    setting: SettingNumber
    silences: u8 ? 0..2
    trouble: Maybe<Trouble>
}
```

since is the moment in which the stage began, or in which the last measurement came. silences counts
the addresses in a row where nobody answered. trouble says why no measurement comes.

```
make_sensor(placing: Placing::Placing) = Sensor ? Placing::is_possible(placing)
```

placing says how the chip sits in the machine, such as Placing::flat.

```
find_address(sensor: Sensor) = Address
```

The address for the next order. It changes while the driver looks for the chip.

```
find_order(sensor: Sensor, now: Time::Moment) = Order::Order
```

Says what to do on the bus. Give the answer to hear.

```
hear(change sensor: Sensor, answer: Order::Answer, now: Time::Moment) = Maybe<Field::Field>
```

Takes the answer to the last order, and gives each measurement once. Call both every 5 milliseconds
or more often.

### Sensor::Compass::Learning

Learns what a machine does to its compass, while somebody turns it around in all directions.
GroundLearning is for machines that nobody can lift.

```
type Learning: record {
    spread: Spread::Spread<Fit::needed>
    radius: Fit::Radius
    waited: Waited
}
```

When all places are taken, the gap between the points grows. So they spread over all directions.
waited counts the measurements since the last point.

```
type Share: u8 ? 0..99
```

In percent.

```
type Progress: choice -> u8 {
    Turning: Share
    Learned: Correction::Correction
    BeganAgain
    WrongPlacing
}
```

Turning says how much is done. BeganAgain means that iron moved near the machine, or that no new
side of it came for 6000 measurements. WrongPlacing means that the compass and the sensor of down
don't agree on where the front of the machine is, so look at the placing of both.

```
make_learning() = Learning
```

```
add(change learning: Learning, field: Field::Field, down: Motion::Down) = Progress
```

Takes one measurement, with where the ground is meanwhile. A person needs two or three minutes until
all sides of the machine have pointed to the ground. When it takes much longer, iron or a magnet
sits too near to the chip.

```
find_missing_side(learning: Learning) = Maybe<Side::Side>
```

The side that has to point to the ground next, while the machine turns around the line to the
ground.

### Sensor::Compass::GroundLearning

Learns what a cart or a boat does to its compass, while it turns around once on flat ground or calm
water. The heading holds then as long as it leans by a few degrees only.

```
type GroundLearning: record {
    spread: Spread::Spread<Ring::room>
    angle: Ring::GroundAngle
    empty: Ring::Arc
    waited: Waited
}
```

empty is the widest arc without a point, and waited counts the measurements since the last one.

```
make_learning(angle: Ring::GroundAngle) = GroundLearning
```

angle is the one between the field and the ground, which maps name for each place.

```
add(
    change learning: GroundLearning,
    field: Field::Field,
    down: Motion::Down,
) = Learning::Progress
```

Takes one measurement, with where the ground is meanwhile. What comes on a slope is left out.

### Sensor::Compass::Correction

What the iron and the magnets of a machine do to its compass, and how to take it out again.

```
type Correction: record {
    centre: Field::Field
    shape: Symmetric::Symmetric
    along: Along
}
```

centre is the field of the machine itself. shape makes the field of the Earth 1 long, whichever way
the machine looks, and along is how much of it points down. Learning finds all three. They hold
until a part of the machine moves or the machine goes to another country.

```
type Along: f32 ? -1.0..1.0
```

1.0 at the magnetic pole in the north, 0.0 at the equator, and below it in the south.

```
type EarthStrength: f32 ? 20.0..70.0
```

In microtesla.

```
type Angle: f32 ? -90.0..90.0
```

The angle between the field and the ground in degrees, above 0 where it goes down.

```
make_plain(strength: EarthStrength, angle: Angle) = Correction
```

For a chip with no iron near it. Maps name both for each place, such as 50 and 68 in Berlin, and 42
and -14 in Singapore.

```
correct(correction: Correction, field: Field::Field) = Symmetric::Row
```

Gives the field in lengths of that of the Earth.

```
find_along(field: Symmetric::Row, down: Motion::Down) = Symmetric::Cell
```

How much of a corrected field points down.

```
pack(correction: Correction) = [f32; 10]
```

Ten numbers that a journal can keep: the centre, the shape and along.

```
unpack(numbers: [f32; 10]) = Maybe<Correction>
```

Gives nothing for a journal in which ten zeros still stand.

### Sensor::Compass::Side

Which sides of a machine have pointed to the ground in a lesson, and which one has not.

```
type Side: choice -> u8 {
    Nose
    Tail
    Right
    Left
    Top
    Belly
}
```

```
find_missing(downs: [Motion::Down; Fit::needed], count: usize) = Maybe<Side>
```

The first count of downs hold a point.

## Pressure and height

### Sensor::BMP388

The BMP388 and the BMP390, barometers that measure 50 times a second over I2C or SPI. Over SPI they
send one byte before the first register.

```
usual_address: u8 = 0x76
```

The address while the pin SDO is low.

```
other_address: u8 = 0x77
```

The address while SDO is high.

```
type Trouble: choice -> u8 {
    NoAnswer
    OtherChip: u8
    Damaged
    Impossible
}
```

NoAnswer stands for a wire, the supply, or the other address. OtherChip holds what the chip says in
place of 0x50 or 0x60. Damaged means that its numbers from the factory can't be right, and
Impossible that the last value was one which no air has.

```
type Sensor: record {
    stage: Stage
    since: Time::Moment
    setting: SettingNumber
    numbers: Numbers::Numbers
    trouble: Maybe<Trouble>
}
```

since is the moment in which the stage began, or in which the last measurement came. trouble says
why none comes.

```
make_sensor() = Sensor
```

```
find_order(sensor: Sensor, now: Time::Moment) = Order::Order
```

Says what to do on the bus. Give the answer to hear.

```
hear(change sensor: Sensor, answer: Order::Answer, now: Time::Moment) = Maybe<Air::Air>
```

Takes the answer to the last order, and gives each measurement once. Call both every 10 milliseconds
or more often.

### Sensor::MS5611

The MS5611, a barometer that takes commands over I2C or SPI and measures 45 times a second.

```
usual_address: u8 = 0x77
```

The address while the pin CSB is high, as on most boards.

```
other_address: u8 = 0x76
```

The address while CSB is low.

```
type Trouble: choice -> u8 {
    NoAnswer
    Damaged
    Impossible
}
```

NoAnswer stands for a wire, the supply, or the other address. Damaged means that the sum over the
numbers from the factory is wrong, and Impossible that the last value was one which no air has. The
chip has no name that a program could ask for.

```
type Sensor: record {
    stage: Stage
    since: Time::Moment
    place: Numbers::WordNumber
    numbers: Numbers::Numbers
    warmth: Numbers::Raw
    trouble: Maybe<Trouble>
}
```

since is the moment in which the stage began. trouble says why no measurement comes.

```
make_sensor() = Sensor
```

```
find_order(sensor: Sensor, now: Time::Moment) = Order::Order
```

Says what to do on the bus. Give the answer to hear.

```
hear(change sensor: Sensor, answer: Order::Answer, now: Time::Moment) = Maybe<Air::Air>
```

Takes the answer to the last order, and gives each measurement once. Call both every millisecond or
two.

### Sensor::Air

The air around a barometer, and the height that its pressure stands for.

```
type Pressure: f32 ? 1000.0..130_000.0
```

In pascals. At sea level it is about 101,325, and at 16 kilometres about 10,000.

```
type Warmth: f32 ? -100.0..200.0
```

In degrees Celsius, of the chip.

```
type Air: record {
    pressure: Pressure
    warmth: Warmth
}
```

```
type Height: f32 ? -100_000.0..100_000.0
```

In metres.

```
find_height(pressure: Pressure, ground: Pressure) = Height
```

How far one place lies above another, by the pressure at both. These are the numbers of the standard
atmosphere, which hold up to 11 kilometres. On a hot day the true height is a few percent larger.

## Angle of a shaft

### Sensor::AS5047P

The AS5047P and the AS5048A, which feel how a magnet on the end of a shaft is turned, over SPI.

```
type Encoder: record {
    has_asked: bool
}
```

has_asked says that the last order asked for the angle, so the next answer holds one.

```
make_encoder() = Encoder
```

```
read(change encoder: Encoder, change bus: SPI, change select: Pin) = Maybe<Turn::Turn16>
```

Gives the angle that the shaft had at the last call, or Nothing when the sensor does not answer. The
bus has to run in mode 1, at 10 MHz at most.

### Sensor::Encoder

Counts the steps of an encoder with two outputs, A and B, as in knobs, motors and measuring wheels.
It is for chips without a counter of their own for that. The STM32F405 has one in Encoder.

```
type Encoder: record {
    count: i32
    phase: Phase
    skips: u32
}
```

count grows while A leads B, with four steps for each pulse of A. Most knobs make four steps from
one click to the next. skips counts how often both outputs changed at once, which means that a step
came too soon after another one.

```
make_encoder(first: bool, second: bool) = Encoder
```

Takes the levels of both outputs, as they are at the start.

```
note(change encoder: Encoder, first: bool, second: bool) = none
```

Takes the levels of A and B. Call it in an interrupt for both edges of each of them. The count goes
on from its other end when it runs over.

## How a chip sits

### Sensor::Placing

How a sensor sits in a machine, so that its axes become forward, right and down.

```
type Axis: choice -> u8 {
    X
    Y
    Z
    AgainstX
    AgainstY
    AgainstZ
}
```

An axis that is printed on the chip, or the way against it.

```
type Placing: record {
    forward: Axis
    down: Axis
}
```

How the chip sits in the machine: which axis points to the front, and which one to the ground.

```
flat: Placing = Placing { forward = X, down = AgainstZ }
```

A chip that lies on its back like on a table, with X to the front of the machine.

```
type Direction: [Part; 3]
```

How much of each axis of the chip points one way.

```
type Directions: [Direction; 3]
```

One way of the machine in each row: forward, right and down.

```
is_possible(placing: Placing) = bool
```

One axis can't point to the front and to the ground, or away from it, at once.

```
find_directions(placing: Placing) = Directions
```

## Bytes

### Sensor::Order

What a program sends to a sensor, and what comes back. A driver makes the orders, and OverI2C or
OverSPI carries them out.

```
type Place: record {
    first: u8
    count: Count
}
```

count bytes that begin at a register, or that follow a command.

```
type Order: choice -> u8 {
    Wait
    Write: [u8; 2]
    Read: Place
    Tell: u8
    Ask: Place
}
```

Write holds a register and its new value, Tell a command alone, and Ask a command with bytes behind
it.

```
type Bytes: [u8; 24]
```

Only the first bytes count, as many as the order asked for.

```
type Answer: choice -> u8 {
    Unasked
    Silent
    Taken
    Heard: Bytes
}
```

Unasked is the answer to Wait, and Silent says that nobody answered on the bus.

### Sensor::OverI2C

Carries the orders of a sensor over I2C.

```
obey(change bus: I2C in On, address: I2C::Address, order: Order::Order) = Order::Answer
```

24 bytes take 2.6 milliseconds at 100 kilobits a second.

### Sensor::OverSPI

Carries the orders of a sensor over SPI, in mode 0. The highest bit of a register says that it is
read.

```
type Lead: u8 ? 0..1
```

How many bytes a sensor sends before the first register: 1 for those of Bosch from the BMP388 on,
and 0 for most others.

```
obey(change bus: SPI, change select: Pin, order: Order::Order, lead: Lead) = Order::Answer
```

Nobody notices on this bus when the sensor is gone. The bytes are all ones or zeros then, and the
drivers look for that.

### Sensor::MPU6050::Reading

What the 14 bytes of a measurement say, and whether a sensor in order can have sent them.

```
type Bytes: [u8; 14]
```

```
is_dead(bytes: Bytes) = bool
```

True for a broken wire, and for a sensor that sleeps after a loss of power.

```
turn_to_machine(placing: Placing::Placing, bytes: Bytes) = Motion::Motion
```

The three pushes come first, then the warmth of the chip, and then the three turns.

### Sensor::ICM42688P::Reading

What the 14 bytes of a measurement say, and whether a sensor in order can have sent them.

```
type Bytes: [u8; 14]
```

The warmth of the chip, its three pushes and its three turns, with two bytes for each.

```
type Warmth: Axes::Word
```

132.48 steps for each degree, and 0 at 25 degrees Celsius.

```
is_dead(bytes: Bytes) = bool
```

True for a broken wire, and for a sensor that has restarted, which gives 0x8000 for each axis.

```
find_warmth(bytes: Bytes) = Warmth
```

```
is_in_place(warmth: Warmth, last: Maybe<Warmth>) = bool
```

False when the bytes come from other registers, as with a select line that is stuck to ground: then
the first two are not the warmth. last is that of the measurement before. Most of those registers
hold 0, which a chip at 25 degrees says only now and then.

```
turn_to_machine(placing: Placing::Placing, bytes: Bytes) = Motion::Motion
```

### Sensor::AS5047P::Answer

What an AS5047P says in the 16 bits of an answer.

```
find_angle(answer: u16) = Maybe<Turn::Turn16>
```

Gives the angle in steps of a 16,384th of a turn, or Nothing for a damaged answer and for a wire
that is cut, on which all bits are 1.

### Sensor::Axes

Turns the words of a sensor with six axes to the directions of its machine.

```
type Word: i32 ? -32_768..32_767
```

```
type Words: [Word; 3]
```

What the sensor says along X, Y and Z.

```
make_word(high: u8, low: u8) = Word
```

```
is_stuck(bytes: [u8; ..64]) = bool
```

A broken wire reads as all ones or all zeros, which a machine that flies level could believe.

```
turn_to_machine(placing: Placing::Placing, push: Words, turning: Words) = Motion::Motion
```

Takes 2048 steps for each g, and 16.4 steps for each degree a second. Those are the ranges of 16 g
and of 2000 degrees a second.

### Sensor::BMP388::Numbers

The numbers that each BMP388 got at the factory, and the sums of Bosch that turn a measurement into
pascals with them.

```
type Numbers: record {
    warmth: [Word; 3]
    pressure: [Word; 11]
}
```

By their place in the data sheet, which counts from 1.

```
unknown: Numbers = Numbers { warmth = map(0..2, (_) -> 0), pressure = map(0..10, (_) -> 0) }
```

```
type Raw: i64 ? 0..16_777_215
```

24 bits, as the converter of the chip gives them.

```
join_bytes(low: u8, middle: u8, high: u8) = Raw
```

```
read_numbers(bytes: Order::Bytes) = Maybe<Numbers>
```

Takes the 21 bytes that begin at register 0x31. A bus that drops out gives 21 bytes that are the
same.

```
convert(numbers: Numbers, pressure: Raw, warmth: Raw) = Maybe<Air::Air>
```

Gives Nothing outside of what the sensor can measure: 300 to 1250 hectopascals, and -40 to 85
degrees.

### Sensor::MS5611::Numbers

The numbers that each MS5611 got at the factory, and the sums of its data sheet that turn a
measurement into pascals with them.

```
type WordNumber: usize ? 0..7
```

```
type Numbers: [u16; 8]
```

Words 1 to 6 are C1 to C6 of the data sheet. The last 4 bits of word 7 are a code over all of them.

```
unknown: Numbers = map(0..7, (_) -> 0)
```

```
type Raw: i64 ? 0..16_777_215
```

24 bits, as the converter of the chip gives them.

```
join_bytes(high: u8, middle: u8, low: u8) = Raw
```

The highest byte comes first.

```
is_empty(numbers: Numbers) = bool
```

A wire that is cut reads as all ones or all zeros.

```
is_whole(numbers: Numbers) = bool
```

```
find_code(numbers: Numbers) = u8
```

The CRC of 4 bits from the application note AN520. The low byte of the last word counts as 0.

```
convert(numbers: Numbers, pressure: Raw, warmth: Raw) = Maybe<Air::Air>
```

Gives Nothing outside of what the sensor can measure: 10 to 1200 hectopascals, and -40 to 85
degrees.

### Sensor::Field

The magnetic field around a sensor.

```
type Strength: f32 ? -1100.0..1100.0
```

In microtesla. The Earth has 22 to 67 of them.

```
type Field: [Strength; 3]
```

How much of the field points forward, to the right and down, as seen from the machine.

### Sensor::Compass::Fit

Lays an ellipsoid through points. Without iron they would lie on a sphere around zero, and what the
machine adds moves it and stretches it.

```
needed: usize = 48
```

How many points a fit takes.

```
type Radius: f32 ? 0.1..2000.0
```

In microtesla, from the centre to the surface.

```
type Fit: record {
    correction: Correction::Correction
    radius: Radius
    worst: Fault
    aside: Fault
}
```

In parts of the radius. worst is how far one of the points lies beside the surface, and aside how
far their middle lies from the centre: 0 for a whole sphere, and 0.5 for half of one.

```
type Fault: f32 ? 0.0..1000.0
```

```
fit(points: [Field::Field; needed]) = Maybe<Fit>
```

Gives nothing for points that leave the shape open, as those of a machine that turns flat on the
ground do. fit_ring is for them.

```
fit_ring(points: [Field::Field; needed]) = Maybe<Fit>
```

Lays an ellipse through points on flat ground. The centre has their mean height, and the shape makes
the ring 1 wide.

### Sensor::Compass::Equations

Finds the nine numbers that fit many equations as well as they can, by the method of Gauss.

```
type Cell: f32 ? -1.0e9..1.0e9
```

```
type Equation: [Cell; 10]
```

What stands before each of the nine numbers, and then what they have to add up to.

```
type Numbers: [Cell; 9]
```

```
type Sums: [Equation; 9]
```

```
make_sums() = Sums
```

```
add(change sums: Sums, equation: Equation) = none
```

```
solve(sums: Sums) = Maybe<Numbers>
```

### Sensor::Compass::Symmetric

Matrices of three rows that are the same across their diagonal.

```
type Cell: f32 ? -1.0e6..1.0e6
```

```
type Row: [Cell; 3]
```

```
type Symmetric: [Cell; 6]
```

The cells XX, YY, ZZ, XY, XZ and YZ.

```
one: Symmetric = [1.0, 1.0, 1.0, 0.0, 0.0, 0.0]
```

```
scale(matrix: Symmetric, factor: Cell) = Symmetric
```

```
apply(matrix: Symmetric, row: Row) = Row
```

```
invert(matrix: Symmetric) = Maybe<Symmetric>
```

Gives nothing for a matrix that maps the space to a plane, or nearly so.

```
find_root(matrix: Symmetric) = Maybe<Symmetric>
```

The matrix that gives this one when it is applied twice, by the method of Newton. It is for a matrix
that stretches no direction more than four times as much as another.

### Sensor::Compass::Dip

How steeply the field of the Earth goes into the ground, from points whose down is known.

```
type Dip: record {
    along: Correction::Along
    scatter: Scatter
}
```

along is how much of the field points down, and scatter how far the points are from that on average,
both in lengths of the field. Every point says the same when the compass and the sensor of down
agree on where the front of the machine is.

```
find_dip(
    correction: Correction::Correction,
    points: [Field::Field; Fit::needed],
    downs: [Motion::Down; Fit::needed],
) = Dip
```

### Sensor::Compass::Spread

Points of a lesson that lie apart, so that a machine that stands still adds nothing.

```
type Point: record {
    field: Field::Field
    down: Motion::Down
}
```

down is where the ground was while the compass measured the field.

```
type Gap: f32 ? 3.0..200.0
```

In microtesla.

```
type Spread<room: usize>: record {
    points: Bounded<Point, room>
    gap: Gap
}
```

Any two points are at least gap apart.

```
make_spread() = Spread<room>
```

```
is_full(spread: Spread<room>) = bool
```

```
add(change spread: Spread<room>, point: Point) = bool
```

Tells whether the point lies apart from the others and was kept.

```
widen(change spread: Spread<room>) = none
```

Lets the gap grow by a tenth, and leaves out the points that are too near to others then.

```
list_fields(spread: Spread<room>) = [Field::Field; room] ? room > 0
```

Zeros stand in the places that are still empty.

```
list_downs(spread: Spread<room>) = [Motion::Down; room] ? room > 0
```

### Sensor::Compass::Ring

The ring that the field makes around a machine which turns on flat ground.

```
room: usize = 16
```

How many points a ring takes.

```
type Arc: f32 ? 0.0..360.0
```

In degrees.

```
type GroundAngle: f32 ? -80.0..80.0
```

The angle between the field and the ground in degrees, as maps name it for each place: 68 in Berlin,
and -14 in Singapore.

```
fit(points: [Field::Field; room], count: Count) = Maybe<Fit::Fit>
```

Lays an ellipse through the first count points. They fill the places of a fit several times.

```
type Count: usize ? 1..room
```

```
find_empty_arc(fit: Fit::Fit, points: [Field::Field; room], count: Count) = Arc
```

The widest arc without a point, as seen from the centre of a fit.

```
raise(fit: Fit::Fit, angle: GroundAngle) = Correction::Correction
```

A ring says nothing about the height of its centre. The angle to the ground does: the field of the
Earth is as much longer than the ring is wide as the angle asks for.
