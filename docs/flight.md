# Flight

Flight is the controller of a drone with four motors. It holds the angle that the sticks ask for,
comes down by itself when the radio falls silent, and stops the propellers when its sensor breaks.
It has flown only in a simulated air. Its modules are in `stdlib/flight`.

Take the propellers off before you try a machine, and tie it down for its first start.

Give it each measurement with `step`, once a millisecond, and the channels of the radio with `hear`.
`step` gives the power of the motors: front left, front right, rear left and rear right. Seen from
above, the first and the last one turn clockwise.

```
use Flight
use Flight::Motion
use RadioControl

@function """
Channels 3 and 5 are the throttle and the switch.
"""
make_channels(throttle: RadioControl::Channel, is_on: bool) = RadioControl::Channels {
    switch: RadioControl::Channel = when is_on {
        true -> 1811
        false -> 172
    }

    [992, 992, throttle, 992, switch, 992, 992, 992, 992, 992, 992, 992, 992, 992, 992, 992]
}

@function """
What a sensor says on a table: the push of the table, and a little noise.
"""
lie_still(now: u32) = Motion::Motion {
    noise: Motion::Rate = ((now % 7) as f32) * 0.01

    Motion::Motion { turning = [noise, 0.0, 0.0], push = [0.0, 0.0, -1.0] }
}

tell(flight: Flight::Flight) = none {
    reason = when flight.reason {
        Some(reason) -> reason
        Nothing -> {
            Log::info("the propellers turn")

            ret
        }
    }

    when reason {
        SwitchedOff -> Log::info("the switch is off")
        SwitchWasOn -> Log::info("the switch was on already")
        ThrottleIsUp -> Log::info("the throttle is up")
        NotLevel -> Log::info("the drone does not lie level")
        NoSensors -> Log::info("the sensor does not answer")
        NoRadio -> Log::info("no radio")
        TippedOver -> Log::info("the drone has tipped over")
        LooseWire -> Log::info("the wires of the sensor are loose")
    }
}

@doc """
A drone on a table that says why its propellers stand still, while somebody moves the throttle and
the switch, and at last pulls out the sensor.
"""
reactor Main {
    var flight: Flight::Flight = Flight::make_flight(Flight::usual, 1ms)
    var now: u32 = 0

    on start {
        pass_time(flight, now, make_channels(172, false), true)
        pass_time(flight, now, make_channels(900, true), true)
        pass_time(flight, now, make_channels(172, false), true)
        pass_time(flight, now, make_channels(172, true), true)
        pass_time(flight, now, make_channels(172, true), false)
        Linux::exit(0)
    }
}

pass_time(
    change flight: Flight::Flight,
    change now: u32,
    channels: RadioControl::Channels,
    has_sensor: bool,
) = none {
    for _ in 1..400 {
        Flight::hear(flight, channels)

        _ = when has_sensor {
            true -> Flight::step(flight, Some(lie_still(now)), now)
            false -> Flight::step(flight, Nothing, now)
        }

        now = now +% 1
    }

    tell(flight)
}
```

The propellers turn only after the radio has said that the switch is off and then that it is on,
with the throttle down, a machine that lies still and level, and a sensor that answers. `reason`
tells what is missing.

Most sensors send no check with their bytes, so a loose wire turns them into any number. A turning
that changes by more than `largest_jump` in a millisecond counts as no answer. When that happens on
the ground, `reason` is `LooseWire` for three seconds.

Without a radio for half a second the machine comes down level. It has no sensor for its height, so
once a second it takes some power away for a moment: in the air it feels lighter then, and on the
ground it does not. After three such seconds on the ground the propellers stop.

`Hold::usual` fits a machine of about half a kilogram whose motors stand 11 centimetres from its
middle. In simulated gusts it landed 96 of 96 times without a radio, at up to 6.7 metres a second.

## The controller

### Flight

A flight controller for a machine with four motors: from its sensor and its radio to the motors.

```
type Settings: record {
    pilot: Pilot::Settings
    hold: Hold::Settings
    largest_jump: Motion::Rate
}
```

largest_jump is by how many degrees a second the turning can change in a millisecond at most. Full
power on one side of a drone of half a kilogram makes 21, and propellers that are out of balance
shake the sensor by up to 170.

```
type Period: u64 ? 125us..5ms
```

The time from one step to the next. A slower loop can't hold a machine in the air.

```
type Flight: record {
    settings: Settings
    seconds: Attitude::Period
    sensing: Sensing
    listening: Listening
    attitude: Attitude::Attitude
    ground: Ground::Ground
    arming: Arming::Arming
    hold: Hold::Hold
    motors: Motors::Motors
    reason: Maybe<Arming::Reason>
}
```

reason tells why the propellers stand still.

```
usual: Settings = Settings {
    pilot = Pilot::usual,
    hold = Hold::usual,
    largest_jump = 300.0,
}
```

```
make_flight(settings: Settings, period: Period) = Flight
```

period is the time from one step to the next, as in on every 1ms.

```
hear(change flight: Flight, channels: RadioControl::Channels) = none
```

Takes the channels of the radio. The next step notes when they came.

```
step(
    change flight: Flight,
    motion: Maybe<Motion::Motion>,
    now: Time::Moment,
) = [Mixer::Power; 4]
```

Takes a measurement, or Nothing when the sensor did not answer, and gives the power of each motor.
Call it at the pace of make_flight, and hand the power to the pulses. now is in milliseconds.

### Flight::Pilot

What the machine shall do: what the sticks of the radio say, or a level descent without them.

```
type Settings: record {
    most_lean: Lean
    most_turn: f32 ? 0.0..720.0
    hover: Hover
    patience: Time::Span
    sinking: Time::Span
}
```

What a stick at its end does, in degrees and in degrees a second. hover is about the throttle that
holds the height. After patience a silent radio is lost, and sinking ends a descent.

```
type Hover: i32 ? 100..900
```

```
type Lean: f32 ? 0.0..60.0
```

```
type Angle: f32 ? -60.0..60.0
```

```
type Turn: f32 ? -720.0..720.0
```

```
type Order: record {
    is_wanted: bool
    throttle: Mixer::Throttle
    roll: Angle
    pitch: Angle
    yaw: Turn
}
```

The angles to hold, in degrees, and the turn around the vertical axis in degrees a second.

```
usual: Settings = Settings {
    most_lean = 30.0,
    most_turn = 180.0,
    hover = 400,
    patience = 500,
    sinking = 300_000,
}
```

Calm settings: 30 degrees, half a turn in a second, and after half a second of silence a descent
that ends on the ground, or after five minutes.

```
off: Order = Order { is_wanted = false, throttle = 0, roll = 0.0, pitch = 0.0, yaw = 0.0 }
```

```
read_order(channels: RadioControl::Channels, settings: Settings) = Order
```

Channels 1 to 4 are roll, pitch, throttle and yaw, and channel 5 is the switch that lets the
propellers turn. A pitch stick that is pushed forward lowers the nose.

```
sink(hover: Mixer::Throttle, share: Descent::Share) = Order
```

The order for a descent without a radio: level, with a part of the throttle that holds the height.
The last word of the sticks counts for nothing, since it may have been far from that.

### Flight::Hold

Holds the angles that the pilot asks for: a missing angle becomes a turn, and a missing turn a push.

```
type Stiffness: f32 ? 0.0..30.0
```

```
type Settings: record {
    lean: PID::Gains
    yaw: PID::Gains
    stiffness: Stiffness
    calm: Smoothing::Hertz
}
```

stiffness is the turn in degrees a second for each degree that is missing, and calm the shaking that
the loops still follow.

```
type Hold: record {
    roll: PID::Loop<Mixer::Turn>
    pitch: PID::Loop<Mixer::Turn>
    yaw: PID::Loop<Mixer::Turn>
    stiffness: Stiffness
    smoothing: Smoothing::Smoothing
}
```

```
usual: Settings = Settings {
    lean = PID::Gains { proportional = 2.0, integral = 5.0, derivative = 0.015 },
    yaw = PID::Gains { proportional = 2.0, integral = 2.0, derivative = 0.0 },
    stiffness = 7.0,
    calm = 60.0,
}
```

For a machine of about half a kilogram whose motors stand 11 centimetres from its middle. Try
another one without propellers first, and then on a string.

```
make_hold(settings: Settings, period: PID::Period) = Hold
```

period is the time from one step to the next, as in on every 1ms.

```
forget_sums(change hold: Hold) = none
```

Forgets what the loops have gathered. Call it while the propellers stand still.

```
find_wish(
    change hold: Hold,
    order: Pilot::Order,
    angles: Attitude::Angles,
    turning: [Motion::Rate; 3],
) = Mixer::Wish
```

### Flight::Motion

What a flight sensor measures, in the axes of the machine: forward, to the right, and down.

```
type Rate: f32 ? -4000.0..4000.0
```

Degrees a second. Roll to the right, pitch up and yaw to the right are above zero.

```
type Push: f32 ? -64.0..64.0
```

In g. A machine that stands still is pushed up by the ground, so it measures -1 downward.

```
type Part: f32 ? -1.0..1.0
```

```
type Down: [Part; 3]
```

How much of each axis of the machine points to the ground. Together they are 1 long.

```
type Motion: record {
    turning: [Rate; 3]
    push: [Push; 3]
}
```

## Why it does not turn

### Flight::Arming

Decides whether the propellers may turn. Nothing else can make the value that Motors::spin needs.

```
type Permission: record {
    given_at: Time::Moment
}
```

Says that all checks held a moment ago. Only look makes one, and nobody can copy it.

```
type Checks: record {
    is_wanted: bool
    is_throttle_down: bool
    is_level: bool
    is_sound: bool
    has_tipped: bool
    has_sensors: bool
    has_radio: bool
}
```

is_level means that the machine leans less than its limit for the start, is_sound that the sensor
has said nothing impossible for a while, has_tipped that the machine lies on its side, and
has_sensors that they answer and have found their rest values.

```
type Reason: choice -> u8 {
    SwitchedOff
    SwitchWasOn
    ThrottleIsUp
    NotLevel
    NoSensors
    NoRadio
    TippedOver
    LooseWire
}
```

Why the propellers stand still, so a light or a display can say it.

```
type Look: choice -> u8 {
    MayTurn: Permission
    MustRest: Reason
}
```

```
type Arming: record {
    is_armed: bool
    was_off: bool
    refusal: Reason
}
```

was_off means that the radio has said off since the last flight. refusal is why the last start or
flight ended, and stays until the switch goes off, so a person can read it.

```
make_arming() = Arming
```

```
look(change arming: Arming, checks: Checks, now: Time::Moment) = Look
```

Call it in each round of the loop. In the air only the switch, the sensors and a machine on its side
count: one that has lost its radio lands first, and a program says so with is_wanted.

## Its parts

### Flight::Attitude

How a machine lies in the air, from what turns it and from where down is (the filter of Mahony).

```
type Attitude: record {
    real: Part
    turn: [Part; 3]
    drift: [Drift; 3]
}
```

The turn from the ground to the machine as a quaternion, which has no angle where it fails.

```
type Angle: f32 ? -180.0..180.0
```

```
type Angles: record {
    roll: Angle
    pitch: Angle
    yaw: Angle
}
```

In degrees. A roll to the right, a nose above the horizon and a turn to the right are above 0.

```
type Heading: f32 ? 0.0..360.0
```

In degrees, from north by way of east, as a compass gives it.

```
type Period: f32 ? 0.0001..0.05
```

The time from one measurement to the next, in seconds.

```
make_attitude() = Attitude
```

```
follow(change attitude: Attitude, motion: Motion::Motion, period: Period) = none
```

Takes one measurement. The push says where down is only while the machine is neither thrown nor
falling, so it counts from 0.85 to 1.15 g.

```
settle(change attitude: Attitude, push: [Motion::Push; 3]) = none
```

Points the machine to where the push says that down is, at once. Call it with the mean of a machine
that stands still, before the first follow.

```
look_to(change attitude: Attitude, heading: Heading) = none
```

Turns the machine on the spot until its nose has this heading. Call it once, with the first heading
that comes.

```
follow_heading(change attitude: Attitude, heading: Heading, period: Period) = none
```

Draws the yaw to a heading, and leaves roll and pitch as they are. Call it with each heading. period
is the time since the last one, or the longest one when that is longer.

```
find_down(attitude: Attitude) = Motion::Down
```

Where the ground is, seen from the machine.

```
find_angles(attitude: Attitude) = Angles
```

```
is_within(attitude: Attitude, cosine: Part) = bool
```

Tells whether the machine leans less than an angle whose cosine this is, such as 0.9 for 26 degrees.

### Flight::Mixer

The power of four motors in an X, from the throttle and three turns.

```
type Throttle: i32 ? 0..1000
```

In thousandths of what the motors have together.

```
type Turn: i32 ? -500..500
```

How strongly to turn. Roll to the right, pitch up and yaw to the right are above zero.

```
type Power: i32 ? 0..1000
```

```
type Wish: record {
    throttle: Throttle
    roll: Turn
    pitch: Turn
    yaw: Turn
}
```

```
idle: i32 = 50
```

A motor in the air never stands below this, since a propeller that has stopped starts too late.

```
mix(wish: Wish) = [Power; 4]
```

Front left, front right, rear left, rear right, of which the first and the last turn right. When the
motors can't do it all, yaw gives way first, then the height, and at last roll and pitch.

```
find_power(throttle: Throttle) = Power
```

What each motor gets for a throttle while nothing turns the machine.

```
find_throttle(power: Power) = Throttle
```

The throttle for which find_power gives this power, or 0 for one below the idle.

### Flight::Motors

What the motors get. They stop by themselves unless somebody has looked at the checks a moment ago.

```
type Motors: record {
    power: [Mixer::Power; 4]
    given_at: Time::Moment
}
```

```
make_motors() = Motors
```

```
spin(
    change motors: Motors,
    take permission: Arming::Permission,
    power: [Mixer::Power; 4],
    now: Time::Moment,
) = none
```

Uses up a permission. One that is older than 50 milliseconds counts for nothing.

```
stop(change motors: Motors) = none
```

```
update(change motors: Motors, now: Time::Moment) = [Mixer::Power; 4]
```

Gives the power for each motor at this moment. Hand it to the pulses in each round.

### Flight::Rest

What a flight sensor says while the machine lies still, as the mean of 256 measurements in a row.

```
type Rest: record {
    count: u16 ? 0..256
    turning: [Sum; 3]
    push: [Sum; 3]
    lowest: [Motion::Rate; 3]
    highest: [Motion::Rate; 3]
}
```

lowest and highest are the ends of what has come since the count began.

```
make_rest() = Rest
```

```
add(change rest: Rest, motion: Motion::Motion) = Maybe<Motion::Motion>
```

Takes one measurement. Gives the means with the last one that is needed, and begins again when the
machine moves.

```
correct(motion: Motion::Motion, means: Motion::Motion) = Motion::Motion
```

Takes the rest values of the turning axes out of a measurement. Those of the push stay, since they
are the weight of the machine.

### Flight::Ground

What the sensor says about the ground: whether it carries the machine, and how the machine lies.

```
type Ground: record {
    weight: Motion::Push
    belly: Motion::Push
    upright_at: Time::Moment
    has_lifted: bool
}
```

weight is the push straight up and belly the one against the underside, both in g over the last 50
milliseconds. has_lifted means that the throttle has been up since the propellers turn.

```
make_ground(now: Time::Moment) = Ground
```

```
feel(
    change ground: Ground,
    push: [Motion::Push; 3],
    attitude: Attitude::Attitude,
    period: Attitude::Period,
    now: Time::Moment,
) = none
```

```
is_carried(ground: Ground) = bool
```

Tells whether something carries the machine. With little throttle that can only be the ground, or
the air after some seconds of falling.

```
has_tipped(ground: Ground, now: Time::Moment) = bool
```

### Flight::Descent

Comes down without a radio. Once a second the motors give less for a moment, and a machine that
feels no lighter then has landed.

```
type Descent: record {
    second: u32
    full: Window
    less: Window
    agreed: u8 ? 0..3
    lift: Lift::Lift
}
```

full and less are what came with the usual power and with less. agreed counts the seconds in a row
in which the machine felt the same in both.

```
type Share: i32 ? 0..1000
```

A part of the throttle that holds the height, in thousandths.

```
make_descent(hover: Mixer::Throttle) = Descent
```

hover is about the throttle that holds the height.

```
feel(
    change descent: Descent,
    weight: Motion::Push,
    powers: [Mixer::Power; 4],
    late: u32,
) = none
```

Takes what the machine feels, in g, and the powers that its motors have had, so many milliseconds
after the descent has begun.

```
find_share(descent: Descent, late: u32) = Share
```

A tenth less than what holds the height, and a fortieth more each 10 seconds, since find_hover may
give too much. At the end of each second it is a fifth less, or a third near the ground.

```
find_hover(descent: Descent) = Mixer::Throttle
```

The throttle that holds the height, as far as the descent has found it.

```
may_be_down(descent: Descent) = bool
```

Tells whether the last second felt like the ground.

```
has_landed(descent: Descent) = bool
```

### Flight::Lift

Finds the throttle that holds the height, from how much lighter a machine feels with less power.

```
type Square: f32 ? 0.0..1.0
```

The mean of the squares of the four powers. The thrust of a propeller grows with that square.

```
type Difference: f32 ? -100.0..100.0
```

```
type Lift: record {
    lighter: Difference
    weaker: Difference
}
```

How much weight, in g, and how much power the last seconds took away. Older ones count less.

```
make_lift(hover: Mixer::Throttle) = Lift
```

```
find_square(powers: [Mixer::Power; 4]) = Square
```

```
is_same(lift: Lift, lighter: Difference, weaker: Difference) = bool
```

Tells whether a machine felt no lighter with less power, as on the ground.

```
learn(change lift: Lift, lighter: Difference, weaker: Difference) = none
```

Takes what one second of a descent has shown. A gust or the touchdown can spoil it, and a machine
that believed it at once would lift off again, or fall.

```
find_hover(lift: Lift) = Mixer::Throttle
```

The power whose square takes away the whole weight carries it.

### Flight::Smoothing

Takes the shaking of the propellers out of the turn rates, before the loops make power of it.

```
type Hertz: f32 ? 10.0..500.0
```

Shaking above this many turns a second fades, to a tenth at three times as many.

```
type Smoothing: record {
    share: Share
    first: [Motion::Rate; 3]
    second: [Motion::Rate; 3]
}
```

Two low passes for each axis, one behind the other.

```
make_smoothing(limit: Hertz, period: PID::Period) = Smoothing
```

```
smooth(change smoothing: Smoothing, turning: [Motion::Rate; 3]) = [Motion::Rate; 3]
```

### Flight::Jumps

Refuses turns that no machine can make. A loose wire between the sensor and the chip gives such
ones, since most sensors send no check with their bytes.

```
type Jumps: record {
    mean: [Motion::Rate; 3]
    refused: [Motion::Rate; 3]
    alike: Alike
    last: [Motion::Rate; 3]
    repeats: [Repeats; 3]
}
```

mean is that of the last turnings that counted, so one wrong turning which was just possible does
not refuse the right ones after it. refused is the last one that did not count, and alike how many
of those in a row were close to each other. last is the measurement before this one, and repeats how
often in a row each axis has said the same.

```
make_jumps() = Jumps
```

```
is_possible(change jumps: Jumps, turning: [Motion::Rate; 3], largest: Motion::Rate) = bool
```

largest is by how much the turning may change from one measurement to the next.
