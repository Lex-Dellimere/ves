# Motor

Motor drives motors with and without brushes. Drive holds the torque or the speed of a motor whose
three windings hang on your own bridge, with two current sensors and an encoder, and Survey measures
an unknown motor first. For motors with a speed controller of their own, Pulse and DShot make what
it understands. Ramp, Stepper and Home move a stepper motor from place to place, and Line several of
them together. Geared holds the speed of a motor with brushes and an encoder. Its modules are in
`stdlib/motor`.

Call `Drive::step` once in each period of the PWM. It gives how long each half bridge is on, or
`Nothing` when the whole bridge has to be off. `drive.reason` says why a motor has no power, and
after a fault it stays off until the order was `Rest` once.

Nothing but a check of the guard makes the permission that the bridge needs, and each permission is
good for one step. The build stops for a program that goes around it.

```
use Math::Turn
use Motor::Bridge
use Motor::Drive
use Motor::Field
use Motor::Guard
use Motor::Plate
use Motor::Rotor

settings: Drive::Settings = Drive::Settings {
    plate = Plate::Plate { resistance = 10.0, inductance = 0.003, kv = 40.0, pole_pairs = 7 },
    mounting = Rotor::Mounting { offset = 0, is_reversed = false },
    limits = Guard::Limits {
        current = 1.2,
        longest_hold = 2000,
        lowest_supply = 9.0,
        highest_supply = 15.0,
    },
    torque_limit = 0.6,
    pickup = 600.0,
}

supply: Field::Voltage = 12.0

type Push: f32 ? -2.0..2.0

@type """
The drive, and the amperes that flow from the second winding to the third one while the shaft is
held by hand.
"""
type Bench: record {
    drive: Drive::Drive
    push: Push
}

@function """
The current of a winding with 10 ohms and 3 millihenries, 50 microseconds later.
"""
follow_current(change bench: Bench, shares: Maybe<[Bridge::Share; 3]>) = none {
    bench.push = when shares {
        Some([_, second, third]) -> {
            volts: f32 = ((second as f32) - (third as f32)) * 6.93

            clamp(bench.push + (volts - bench.push * 10.0) * 0.016_667, Push)
        }
        Nothing -> 0.0
    }
}

take_steps(change bench: Bench, angle: Maybe<Turn::Turn16>, order: Drive::Order) = none {
    for _ in 1..200 {
        second = clamp(bench.push * 0.866, Field::Current)

        measured = Drive::Measured { currents = [0.0, second], angle = angle, supply = supply }

        shares = Drive::step(bench.drive, measured, order)
        follow_current(bench, shares)
    }

    tell(bench)
}

tell(bench: Bench) = none {
    reason = when bench.drive.reason {
        Some(reason) -> reason
        Nothing -> {
            milliamperes = clamp(bench.push * 1000.0, i32)
            Log::info("the motor pushes with {milliamperes} milliamperes")

            ret
        }
    }

    when reason {
        SwitchedOff -> Log::info("nobody asks for power")
        SwitchWasOn -> Log::info("the switch was on already")
        TooMuchCurrent -> Log::info("too much current")
        NoAngle -> Log::info("the encoder does not answer")
        SupplyTooLow -> Log::info("the supply is too low")
        SupplyTooHigh -> Log::info("the supply is too high")
        DoesNotFit -> Log::info("this is another motor")
        HeldFast -> Log::info("the shaft is held")
    }
}

@doc """
The first push of a motor: it gets no power before the switch was off, then pushes with half an
ampere, and stops when somebody pulls out the encoder.
"""
reactor Main {
    var bench: Bench = Bench { drive = Drive::make_drive(settings, 50us), push = 0.0 }

    on start {
        take_steps(bench, Some(0), Torque(0.5))
        take_steps(bench, Some(0), Rest)
        take_steps(bench, Some(0), Torque(0.5))
        take_steps(bench, Nothing, Torque(0.5))
        Linux::exit(0)
    }
}
```

Take the load off the shaft for a survey. It says `NotFree` when something still pulls. A machine
with a hanging load needs a brake, since every fault takes the power away.

Dead or crossed sensors, a slipping encoder and a held shaft end the power. A guard in software can
fail, so choose a bridge that limits its current itself.

Every speed controller takes long pulses. Send one in each 2.5 milliseconds from the start on, also
while the motor stands still.

DShot needs no calibration, and the controller drops a packet with a wrong bit. A PWM sends it by
DMA, one bit in each period.

A stepper motor follows its steps only when they come evenly. `Ramp::take_step` gives the pause
before each one, and `Stepper::update` makes the levels of both wires from a timer with `overrun
drop`, such as one of 20 microseconds. `examples/stepper/slider` does that.

Nobody notices when a stepper motor loses steps, or where it stands after its driver was without
power. So `Ramp::go_to` does nothing before `Home` has found the switch or `Ramp::stand_at` has
named the place, and a second search says how many steps were lost.

For a motor with brushes give the count of its encoder to `Geared::look` every 10 milliseconds, and
take the power from `Geared::hold`. `Geared::find_fault` tells when something holds the motor or two
wires are crossed. The count comes from `Sensor::Encoder`, or on the STM32F405 from the sum of what
`Encoder::moved` gives. `examples/robot/square` holds two wheels with it.

## Your own bridge

### Motor::Drive

Drives a brushless motor with an encoder: it holds a torque or a speed, and takes the power away
when something is wrong.

```
type Period: u32 ? 20_000..100_000
```

In nanoseconds from one step to the next. The windings are too quick for a slower loop.

```
type Settings: record {
    plate: Plate::Plate
    mounting: Rotor::Mounting
    limits: Guard::Limits
    torque_limit: Field::Current
    pickup: Steady::Pickup
}
```

Survey finds the mounting. No motor gets more current than torque_limit, which its windings have to
bear for long, and limits are where the guard takes the power away.

```
type Measured: record {
    currents: [Field::Current; 2]
    angle: Maybe<Turn::Turn16>
    supply: Field::Voltage
}
```

angle is Nothing when the encoder did not answer.

```
type Order: choice -> u8 {
    Rest
    Torque: Field::Current
    Speed: Rotor::Speed
}
```

Torque is in amperes. Above 0 the encoder counts up.

```
type Drive: record {
    guard: Guard::Guard
    field: Field::Field
    model: Model::Model
    health: Health::Health
    rotor: Rotor::Rotor
    steady: Steady::Steady
    shaft: Shaft
    torque_limit: Field::Current
    steps_of_round: Count
    count: Count
    held: u32
    way: fixed32
    wanted: Field::Pair
    reason: Maybe<Guard::Reason>
    has_speed: bool
}
```

count goes round once in about a millisecond. held counts the rounds in which the motor pushes with
all its torque, and way how far it turned in them, in thousandths of a turn.

```
make_drive(settings: Settings, period: Period) = Drive
```

```
step(change drive: Drive, measured: Measured, order: Order) = Maybe<[Bridge::Share; 3]>
```

Gives how long each half bridge is on in the next period, or Nothing when the whole bridge has to be
off. Call it once in each period of the PWM.

```
find_speed(drive: Drive) = Rotor::Speed
```

The speed in turns a second, above 0 when the encoder counts up.

### Motor::Survey

Turns an unknown motor slowly there and back and measures it: the resistance of a winding, its pairs
of poles, and how the encoder sits. The shaft has to be free, and turns twice at most.

```
type Found: record {
    resistance: Plate::Resistance
    pole_pairs: Plate::PolePairs
    mounting: Rotor::Mounting
}
```

```
nothing_found: Found = Found {
    resistance = 1.0,
    pole_pairs = 1,
    mounting = Rotor::Mounting { offset = 0, is_reversed = false },
}
```

What a survey has found before it begins.

```
type Trouble: choice -> u8 {
    NoCurrent
    WrongSensor
    NotTurning
    NotFree
    Refused: Guard::Reason
}
```

NoCurrent stands for a loose wire or a bridge that is off, WrongSensor for a second current sensor
that does not fit the first, NotTurning for a shaft that is held or an encoder that sits loose, and
NotFree for a belt or a load on the shaft, or an encoder that loses counts.

```
type Outcome: choice -> u8 {
    Waiting
    Measured: Found
    Failed: Trouble
}
```

```
type Survey: record {
    guard: Guard::Guard
    current: Field::Current
    steps_of_second: u32
    stage: Stage
    step: u32
    voltage: Field::Voltage
    field: Turn::Turn16
    last: Turn::Turn16
    moved: i32
    sum: i64
    second_sum: i64
    there: Turn::Turn16
    found: Found
    outcome: Outcome
    reason: Maybe<Guard::Reason>
}
```

The field presses along its own angle with voltage until current flows. moved adds up what the
encoder has turned, and step counts the steps of the stage. reason is why the motor has no power.

```
make_survey(limits: Guard::Limits, current: Field::Current, period: Drive::Period) = Survey
```

current is what the windings get, such as a third of what they bear for long.

```
step(
    change survey: Survey,
    measured: Drive::Measured,
    is_wanted: bool,
) = Maybe<[Bridge::Share; 3]>
```

Call it once in each period of the PWM until outcome is no longer Waiting. It takes about six
seconds. is_wanted has to be false first and then true, as for a drive.

### Motor::Plate

What has to be known of a brushless motor. Survey measures all of it but the inductance and KV.

```
type Resistance: f32 ? 0.001..50.0
```

In ohms: half of what a meter reads between two wires of the motor.

```
type Inductance: f32 ? 0.000_001..0.1
```

In henries, and also half of what a meter reads.

```
type KV: f32 ? 1.0..30_000.0
```

Turns a minute for each volt, as it stands on most motors of drones.

```
type PolePairs: u16 ? 1..50
```

Count the magnets of the rotor and take half of them.

```
type Plate: record {
    resistance: Resistance
    inductance: Inductance
    kv: KV
    pole_pairs: PolePairs
}
```

### Motor::Guard

Decides whether a motor may get power. Nothing else can make the value that Bridge::find_shares
needs.

```
type Permission: record {
    is_given: bool
}
```

Says that all checks held in this step. Only look makes one, and nobody can copy it.

```
type Limits: record {
    current: Field::Current
    longest_hold: u32 ? 1..60_000
    lowest_supply: Field::Voltage
    highest_supply: Field::Voltage
}
```

longest_hold is how many milliseconds the motor may push with all its torque and not turn. A machine
with a load that hangs needs a brake, since any fault lets the shaft go.

```
type Checks: record {
    is_wanted: bool
    has_angle: bool
    is_sound: bool
    held: u32
    currents: [Field::Current; 2]
    supply: Field::Voltage
}
```

has_angle means that the encoder answers, is_sound that the voltage is that of such a motor, and
held is for how many milliseconds it has pushed without turning.

```
type Reason: choice -> u8 {
    SwitchedOff
    SwitchWasOn
    TooMuchCurrent
    NoAngle
    SupplyTooLow
    SupplyTooHigh
    DoesNotFit
    HeldFast
}
```

```
type Look: choice -> u8 {
    MayDrive: Permission
    MustRest: Reason
}
```

```
type Guard: record {
    limits: Limits
    was_off: bool
    refusal: Reason
}
```

refusal is why the motor stands still, and stays until somebody switches off.

```
make_guard(limits: Limits) = Guard
```

```
look(change guard: Guard, checks: Checks) = Look
```

Call it in each step, before the bridge. A fault ends the power until the switch has been off.

## Speed controllers

### Motor::Pulse

The pulses that tell the speed controller of a brushless motor how fast to turn it.

```
type Power: i32 ? 0..1000
```

In thousandths of what the motor has.

```
type Length: u32 ? 1_000_000..2_000_000
```

Nanoseconds, from 1 to 2 milliseconds, as servos and every speed controller understand them.

```
type ShortLength: u32 ? 125_000..250_000
```

Nanoseconds, from 125 to 250 microseconds. Speed controllers for drones call it OneShot125.

```
pace: u64 = 2500us
```

The shortest time from one long pulse to the next that every speed controller takes.

```
find_length(power: Power) = Length
```

A power of 0 gives a pulse too, since a speed controller without pulses doesn't start.

```
find_short_length(power: Power) = ShortLength
```

### Motor::DShot

DShot, which tells the speed controller of a brushless motor its power as a number with a check, so
nothing has to be calibrated. A PWM sends a packet of 16 bits by DMA, one bit in each period.

```
dshot300: u32 = 3_333
```

The time of one bit in nanoseconds. DShot300 runs over longer wires than DShot600.

```
dshot600: u32 = 1_667
```

```
type Command: choice -> u8 {
    Beep = 1
    TurnNormal = 20
    TurnReversed = 21
    SaveSettings = 12
}
```

What a speed controller does while its motor stands still. It wants most of them ten times in a row,
and TurnNormal and TurnReversed take SaveSettings behind them.

```
type Value: u16 ? 0..2047
```

0 stops the motor, 1 to 47 are commands, and 48 to 2047 the power.

```
make_packet(power: Pulse::Power, wants_answer: bool) = u16
```

The packet for a power. wants_answer asks the controller for its temperature, voltage and current on
a wire of their own.

```
make_command(command: Command) = u16
```

```
type Place: usize ? 0..15
```

```
is_long(packet: u16, place: Place) = bool
```

Whether the bit at a place is a long pulse. The highest bit goes first, at place 0.

```
find_long(bit_time: u32) = u32
```

How long a pulse is, in nanoseconds: three quarters of the time of a bit, or three eighths.

```
find_short(bit_time: u32) = u32
```

## Stepper motors

### Motor::Ramp

Moves a stepper motor from place to place without losing a step: it works out the pause before each
step, so that the motor gets faster and slower evenly and stops on the wanted step.

```
type Place: i32 ? -1_000_000_000..1_000_000_000
```

In steps from the home place, or in microsteps when the driver makes them.

```
type Speed: u32 ? 1..50_000
```

In steps a second.

```
type Gain: u32 ? 10..10_000_000
```

By how many steps a second the motor gets faster in each second.

```
type Pause: u32 ? 20_000..2_000_000_000
```

Nanoseconds from one step to the next.

```
type Climb: u32 ? 0..200_000_000
```

How many steps the motor has climbed up its ramp. It needs as many to stop.

```
type Ramp: record {
    first: First
    fewest: Pause
    most: Climb
    climb: Climb
    place: Place
    target: Place
    is_forward: bool
    is_known: bool
}
```

first is the pause before the first step out of rest, fewest the pause at full speed, and most how
many steps it takes to get there. is_known says that place counts from the home place, which nobody
knows after the driver was without power.

```
type Step: record {
    pause: Pause
    is_forward: bool
}
```

The step comes after the pause. The wire for the direction has to be steady before it.

```
make_ramp(fastest: Speed, gain: Gain) = Ramp
```

```
set_fastest(change ramp: Ramp, fastest: Speed, gain: Gain) = none
```

Changes the full speed. A motor that turns faster than that comes down its ramp to it. gain stays
the one of make_ramp.

```
go_to(change ramp: Ramp, place: Place) = bool
```

Sends the motor to a place, also while it turns. Gives false when nobody knows where it is.

```
move_by(change ramp: Ramp, steps: Place) = none
```

Moves the motor by so many steps from where it is, with or without a known place.

```
halt(change ramp: Ramp) = none
```

Lets the motor come to rest as soon as its ramp allows.

```
is_resting(ramp: Ramp) = bool
```

```
stand_at(change ramp: Ramp, place: Place) = none
```

Says at which place the motor stands. Call it only while it rests.

```
forget_place(change ramp: Ramp) = none
```

Lets nobody send the motor to a place any more. It goes on as before.

```
let_go(change ramp: Ramp) = none
```

Call it when the driver loses its power. The motor falls into its nearest full step then, and an
axis that hangs falls down.

```
take_step(change ramp: Ramp) = Maybe<Step>
```

Gives the next step, or Nothing at the target. place counts it from then on.

```
type Scale: record {
    steps: u32 ? 1..10_000_000
    units: u32 ? 1..10_000_000
}
```

So many steps for so many units, such as 3200 steps for 40,640 micrometres.

```
find_place(scale: Scale, way: i32) = Place
```

The nearest step for a way in your own unit. Work out each place from its whole way, and no error
adds up over many moves.

### Motor::Stepper

The two wires to a driver for a stepper motor, such as the A4988, the DRV8825 or the TMC2209: one
edge for each step, and a level for the direction.

```
type Moment: u64
```

In nanoseconds, as Bare::time_now gives it.

```
type Levels: record {
    step: bool
    forward: bool
}
```

```
type Stepper: record {
    ramp: Ramp::Ramp
    stage: Stage
    due: Moment
    pause: Ramp::Pause
    is_forward: bool
}
```

due is when the next step belongs, or when the last one came.

```
make_stepper(fastest: Ramp::Speed, gain: Ramp::Gain) = Stepper
```

```
update(change stepper: Stepper, now: Moment) = Levels
```

Gives the levels of both wires. Call it from a timer with overrun drop, at least five times in each
pause at full speed. Each level lasts from one call to the next, so calls at least 2 microseconds
apart suit every driver.

```
is_resting(stepper: Stepper) = bool
```

Tells whether the motor stands at its target and the wire for the steps is low.

```
find_place(stepper: Stepper) = Ramp::Place
```

Where the motor is. The ramp counts a step as soon as its pause begins.

### Motor::Home

Finds the home place of a stepper motor with a switch at the lower end of its way. The switch is
closed at rest and opens when something presses it, so a broken wire looks like a pressed one.

```
type Way: i32 ? 1..500_000_000
```

In steps.

```
type Settings: record {
    longest: Way
    away: Way
    fast: Ramp::Speed
    slow: Ramp::Speed
    gain: Ramp::Gain
}
```

longest is more than the whole way of the motor, and away surely frees the switch again. The search
is fast at first and then slow, and gain is the one of the ramp. Two visits have to find the switch
within a sixteenth of away.

```
type Trouble: choice -> u8 {
    NoSwitch
    StuckSwitch
    NoisySwitch
}
```

NoSwitch means that nothing pressed the switch on the longest way, StuckSwitch that it stays pressed
although the motor has moved away, and NoisySwitch that two visits found it at two places.

```
type Stage: choice -> u8 {
    Listening
    Searching
    Stopping
    BackingOff
    Approaching
    Ending
    Found
    Failed
}
```

```
type Home: record {
    settings: Settings
    stage: Stage
    switch: Switch
    seen: Maybe<Ramp::Place>
    was_known: bool
    trouble: Maybe<Trouble>
    lost: Maybe<i32>
}
```

seen is where the visit before found the switch, and was_known whether the place was known before
this search. lost is how many steps the motor had missed since the last one.

```
make_search(settings: Settings) = Home
```

Begin with a motor that rests. A new search finds lost steps as well.

```
search(change home: Home, change stepper: Stepper::Stepper, is_pressed: bool) = none
```

Call it about once a millisecond with what the switch says, until the stage is Found or Failed.
Ramp::go_to does nothing meanwhile, and after a search that failed.

### Motor::Line

Moves several stepper motors along a straight line, so that all of them begin and arrive together,
as the axes of a plotter or a mill have to.

```
type Line<count: usize>: record {
    leader: Stepper::Stepper
    axes: [Axis; count]
    longest: Way
    is_known: bool
    clock: Stepper::Moment
    called_at: Stepper::Moment
}
```

There is one ramp for all motors, and it counts the steps of the one with the longest way. clock
goes on as long as the calls of update come in time, and stands still for a call that is late.

```
type Answer: choice -> u8 {
    Goes
    IsMoving
    IsUnknown
    TooFar
}
```

IsMoving means that the motors are still on a line, IsUnknown that nobody named their places, and
TooFar that one of them has more than a billion steps to go.

```
make_line(fastest: Ramp::Speed, gain: Ramp::Gain) = Line<count> ? count > 0
```

fastest and gain are those of the motor with the longest way, so each motor has to bear them.

```
stand_at(change line: Line<count>, places: [Ramp::Place; count]) = none ? count > 0
```

Says where the motors stand, as after a search of each one with Home. Call it while they rest.

```
let_go(change line: Line<count>) = none ? count > 0
```

Call it when a driver loses its power.

```
go_to(change line: Line<count>, places: [Ramp::Place; count]) = Answer ? count > 0
```

Sends all motors to their places on the shortest way.

```
halt(change line: Line<count>) = none
```

Lets the motors come to rest on their line as soon as the ramp allows.

```
is_resting(line: Line<count>) = bool
```

```
find_place(line: Line<count>, index: usize) = Ramp::Place ? index < count
```

```
update(change line: Line<count>, now: Stepper::Moment) = [Stepper::Levels; count] ? count > 0
```

Gives the levels for the wires of each motor. Call it at least five times in each pause at full
speed, as Stepper::update. With fewer calls no step is lost, and the line takes longer.

## Motors with brushes

### Motor::Geared

Holds the speed of a motor with brushes and an encoder, such as a geared one at a wheel, and notices
when it is held or joined the wrong way round.

```
type Power: i16 ? -1000..1000
```

In thousandths of what the motor has. Below zero it turns backward.

```
type Speed: f32 ? -1.0e7..1.0e7
```

In steps of the encoder a second. Below zero it turns backward.

```
type TopSpeed: f32 ? 1.0..1.0e7
```

```
type Lag: f32 ? 0.02..2.0
```

In seconds: 0.1 for a motor with a light load, and 0.6 for one that moves as much as it can bear.

```
type Kind: record {
    top_speed: TopSpeed
    lag: Lag
    play: History::Path
}
```

top_speed is that at full power, and lag the time until the motor comes close to its speed. play is
how many steps it can tremble within 300 milliseconds while something holds it. Rough numbers are
enough.

```
type Fault: choice -> u8 {
    Held
    Backward
}
```

Held means that the motor stands with much power on it. Backward means that the encoder counts
against the power, so the motor or the encoder has two wires crossed.

```
type Motor: record {
    kind: Kind
    loop: PID::Loop<Correction>
    history: History::History
    count: Maybe<i32>
    power: Power
    due: Speed
    before: History::Steps
    pushed: Ticks
    opposed: Ticks
}
```

count is what the encoder said last. pushed and opposed count the looks in a row with much power,
and with steps against it. before is what the last ten looks gave together one look ago. due is the
speed that a motor of its kind has reached by then.

```
make_motor(kind: Kind) = Motor
```

A heavy load follows the power late, and with a coarse encoder the speed comes late. Both need a
softer loop.

```
look(change motor: Motor, count: i32) = History::Turned
```

Gives how many steps the motor has turned since the last look. The count may run over its end. Call
it every 10 milliseconds, also while the motor has no power.

```
hold(change motor: Motor, speed: Speed) = Power
```

Gives the power that brings the motor to a speed. Call it right after look.

```
release(change motor: Motor) = none
```

Takes the power away and forgets how hard the motor was pushed. A motor that still rolls is held
again from the speed that it has.

```
find_fault(motor: Motor) = Maybe<Fault>
```

Call it after hold, and take the power away when it names a fault.

```
is_standing(motor: Motor) = bool
```

Whether the motor has stood for the last 100 milliseconds. A single step can come from one that
trembles.

### Motor::Geared::History

How a motor has turned in the last 300 milliseconds. A coarse encoder gives no step in most looks,
so one look alone says little.

```
type Turned: i32 ? -100_000..100_000
```

The steps of an encoder from one look to the next.

```
type History: record {
    looks: [Turned; room]
    next: Index
}
```

next is where the next look goes.

```
type Count: usize ? 1..room
```

```
type Steps: i32 ? -3_000_000..3_000_000
```

```
type Path: i32 ? 0..3_000_000
```

```
empty: History = History { looks = map(0..(room - 1), (_) -> 0), next = 0 }
```

```
add(change history: History, turned: Turned) = none
```

```
find_steps(history: History, looks: Count) = Steps
```

The steps of the last looks together.

```
find_path(history: History) = Path
```

All steps in the history, forward and back alike. They tell a motor that stands from one that has
turned round just then.

```
find_speed(history: History) = f32
```

In steps a second. The slower the motor or the coarser its encoder, the longer it looks back, up to
200 milliseconds.

## Parts of a drive

### Motor::Bridge

Turns the voltages of three windings into how long each half bridge is on.

```
type Share: fixed32 ? 0.0..1.0
```

The part of a period in which a winding lies at the supply.

```
type Pulse: u32 ? 0..1_000_000
```

Nanoseconds, at most a millisecond.

```
find_shares(
    take permission: Guard::Permission,
    voltages: [Field::Level; 3],
    supply: Field::Voltage,
) = [Share; 3]
```

Uses up a permission. The three windings float around the middle of the supply, which gives them a
seventh more voltage than a fixed middle would.

```
resting: [Share; 3] = [0.0, 0.0, 0.0]
```

All three windings at the same level, so no current is driven. It brakes a motor that turns, so turn
the bridge off as well.

```
find_pulse(share: Share, period: Pulse) = Pulse ! result <= period
```

### Motor::Field

Holds the current in the windings of a brushless motor as its turning rotor sees it, which is called
field oriented control.

```
type Current: fixed32 ? -200.0..200.0
```

In amperes.

```
type Voltage: fixed32 ? -60.0..60.0
```

```
type Level: fixed32 ? -800.0..800.0
```

```
type Pair: record {
    along: Level
    across: Level
}
```

Amperes or volts. along lies along the magnet of the rotor and makes no torque, and across makes all
of it.

```
type Field: record {
    along: PID::Loop<Voltage>
    across: PID::Loop<Voltage>
    proportional: fixed32
    limit: Voltage
    angle: Turn::Turn16
    seen: Pair
    given: Pair
}
```

seen is the current of the last step, given the voltage that it led to, and angle where the rotor
stood.

```
make_field(plate: Plate::Plate, period: PID::Period) = Field
```

period is the time from one step to the next. No gain has to be tuned, since the motor says them
all.

```
still: Pair = Pair { along = 0.0, across = 0.0 }
```

```
step(
    change field: Field,
    currents: [Current; 2],
    angle: Turn::Turn16,
    wanted: Pair,
    turning: Pair,
    supply: Voltage,
) = [Level; 3]
```

Takes the currents into the first two windings, and turning, the voltage that Model finds for a
motor that turns. Gives the voltages of the three windings around their middle.

```
forget_sums(change field: Field, angle: Turn::Turn16) = none
```

Forgets what the loops have gathered. Call it while the motor gets no power.

```
turn_to_rotor(currents: [Current; 2], angle: Turn::Turn16) = Pair
```

The third current is what the first two leave, since the windings meet in the middle.

```
turn_to_windings(pair: Pair, angle: Turn::Turn16) = [Level; 3]
```

### Motor::Health

Compares the voltage that a motor gets with the one that such a motor needs. A sensor that lies, a
wrong offset, an encoder that loses counts and wrong settings all make them differ.

```
type Health: record {
    sum: Sum
    steps: u32 ? 0..100
    bad_rounds: Rounds
    enough: Rounds
}
```

sum adds up the differences of a round of a millisecond, and enough bad rounds in a row end the
power.

```
make_health(plate: Plate::Plate) = Health
```

A step of the current upsets the rounds until it is over, which takes three times the inductance by
the resistance.

```
watch(
    change health: Health,
    given: Field::Pair,
    needed: Field::Pair,
    resisted: Field::Level,
) = none
```

Takes the voltage that the motor got, the one that it needs for its current, and the part of it that
the resistance takes, in each step.

```
end_round(change health: Health, limit: Field::Voltage) = none
```

Call it once in a millisecond, with the highest voltage that a winding can get.

```
is_sound(health: Health) = bool
```

```
forget(change health: Health) = none
```

### Motor::Model

Which voltage a motor needs for a current while it turns.

```
type Model: record {
    resistance: fixed32
    coupling: fixed32
    pull: fixed32
}
```

pull is what the magnet makes, in volts for each turn a second, and coupling what the inductance
makes, in volts for each ampere and turn a second.

```
make_model(plate: Plate::Plate) = Model
```

```
find_turning(model: Model, current: Field::Pair, speed: Rotor::Speed) = Field::Pair
```

The part that comes from turning alone.

```
find_resisted(model: Model, current: Field::Pair) = Field::Level
```

How much voltage the resistance takes from both parts of the current.

```
find_needed(model: Model, current: Field::Pair, speed: Rotor::Speed) = Field::Pair
```

All of it, for a current that stays as it is.

### Motor::Rotor

Where a rotor stands and how fast it turns, from an encoder on its shaft.

```
type Speed: fixed32 ? -480.0..480.0
```

Turns a second. A faster rotor would turn by half of a turn from one measurement to the next.

```
type Mounting: record {
    offset: Turn::Turn16
    is_reversed: bool
}
```

offset is the electric angle at which the encoder says 0, and is_reversed means that it counts down
while the field goes forward, as with two wires of the motor swapped.

```
type Rotor: record {
    pole_pairs: Plate::PolePairs
    mounting: Mounting
    last: Turn::Turn16
    speed: Speed
    turns_of_step: fixed32
}
```

```
make_rotor(pole_pairs: Plate::PolePairs, mounting: Mounting, period: PID::Period) = Rotor
```

period is the time from one measure_speed to the next, about a millisecond.

```
find_shaft(rotor: Rotor, angle: Turn::Turn16) = Turn::Turn16
```

The angle of the shaft in the direction in which the field goes forward.

```
find_electric(rotor: Rotor, shaft: Turn::Turn16) = Turn::Turn16
```

```
measure_speed(change rotor: Rotor, shaft: Turn::Turn16) = Speed
```

Takes the angle of the shaft at a steady pace.

```
start(change rotor: Rotor, shaft: Turn::Turn16) = none
```

Begins at an angle, so the first speed is that of a rotor that stood there.

### Motor::Steady

Holds the speed of a brushless motor by asking Field for more or less torque.

```
type Steady: record {
    loop: PID::Loop<Field::Current>
    limit: Field::Current
    goal: Rotor::Speed
    softness: fixed32
    proportional: fixed32
}
```

goal goes softly to the speed that is wanted, so the motor does not run past it.

```
type Pickup: f32 ? 0.01..100_000.0
```

How many turns a second faster the motor gets in a second with one ampere, with all that it turns.
Measure it with Torque.

```
make_steady(pickup: Pickup, period: PID::Period, limit: Field::Current) = Steady
```

The motor never gets more current than the limit, so one that is held fast pushes with that and no
more.

```
step(change steady: Steady, wanted: Rotor::Speed, speed: Rotor::Speed) = Field::Pair
```

Gives the current to ask for. Call it at the pace of measure_speed.

```
begin(change steady: Steady, speed: Rotor::Speed) = none
```

Begins at the speed that the motor has. Call it while it gets no power.
