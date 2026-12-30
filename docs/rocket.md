# Rocket

Rocket is the computer of a hobby rocket. It knows the parts of a flight, finds the highest point,
and releases a small parachute there and a large one low above the ground. It does not steer. Its
modules are in `stdlib/rocket`.

Call `step` 1000 times a second with what the push sensor and the barometer say. It gives the
outputs for both charges. `rocket.reason` says why a rocket on the pad is not ready.

No charge fires on the word of one sensor. The barometer, the sum of the push and a clock are three
witnesses, and two have to agree. A launch needs a second sign as well, since people stand beside a
rocket on its pad.

```
use Flight::Motion
use Rocket
use Rocket::Charges
use Sensor::Air

settings: Rocket::Settings = Rocket::Settings {
    opening_height = 150.0,
    falling_speed = 20.0,
    earliest = 3000,
    latest = 12_000,
}

type Size: f32 ? -10_000.0..10_000.0

@type """
A rocket that flies straight up, in metres and seconds. felt is its push in g, and brake how fast it
falls under its parachute.
"""
type Model: record {
    height: Size
    speed: Size
    felt: Size
    brake: Size
}

@function """
The motor burns from the third second on, for 1.4 seconds.
"""
move(change model: Model, now: u32) = none {
    model.felt = when now {
        0..2999 -> 1.0
        3000..4399 -> 7.6
        _ -> 0.0
    }

    when model.brake > 0.0 or (now > 5000 and model.height <= 0.0) {
        true -> {
            model.felt = 1.0
            model.speed = clamp(0.0 - model.brake, Size)
        }
        false -> none
    }

    gain: f32 = (model.felt - 1.0) * 9.806_65
    model.speed = clamp(model.speed + gain * 0.001, Size)
    model.height = clamp(max([model.height + model.speed * 0.001, 0.0]), Size)
}

@function """
Both sensors have a little noise. A metre of air weighs about 11.5 pascals.
"""
measure(model: Model, now: u32) = Rocket::Measured {
    noise: f32 = ((now % 7) as f32) * 0.001
    pressure: f32 = 98_000.0 - model.height * 11.5 + noise * 100.0

    motion = Motion::Motion {
        turning = [0.1, 0.0, 0.0],
        push = [noise, 0.0, clamp(0.0 - model.felt, Motion::Push)],
    }

    Rocket::Measured {
        motion = Some(motion),
        air = when now % 20 {
            0 -> Some(Air::Air { pressure = clamp(pressure, Air::Pressure), warmth = 20.0 })
            _ -> Nothing
        },
        has_charges = true,
        is_on = true,
    }
}

open_parachutes(change model: Model, outputs: Charges::Outputs, now: u32) = none {
    metres = clamp(model.height, u32)

    when outputs.first and model.brake == 0.0 {
        true -> {
            Log::info("at {now} ms the small parachute opens, {metres} metres high")
            model.brake = 20.0
        }
        false -> none
    }

    when outputs.second and model.brake > 10.0 {
        true -> {
            Log::info("at {now} ms the large one opens, {metres} metres high")
            model.brake = 6.0
        }
        false -> none
    }
}

@doc """
Flies a model of a hobby rocket on this computer, lets the flight computer open its parachutes, and
writes the greatest height.
"""
reactor Main {
    var model: Model = Model { height = 0.0, speed = 0.0, felt = 1.0, brake = 0.0 }
    var rocket: Rocket::Rocket = Rocket::make_rocket(settings, 1ms)

    on start {
        for now in 0..80_000 {
            move(model, now)
            outputs = Rocket::step(rocket, measure(model, now), now)
            open_parachutes(model, outputs, now)
        }

        highest = clamp(rocket.greatest_height, u32)
        Log::info("the greatest height was {highest} metres")

        when rocket.stage {
            Landed -> Log::info("and the rocket knows that it has landed")
            _ -> none
        }

        Linux::exit(0)
    }
}
```

A sensor that is silent, or repeats one number, counts as broken, and the others go on without it. A
push sensor may reach the end of its range while the motor burns.

The barometer needs a bay with a hole to the air. Near the speed of sound its pressure is wrong, so
it is left out above 200 metres a second.

Put `Restart::Pages` in a region named `noinit` and call `Restart::note` after each step. Then a
computer that starts again in the air goes on with the flight.

A switch in a wire of the program can fail. Let the same switch cut the battery of the charges.

## The computer

### Rocket

The computer of a hobby rocket: it knows the parts of a flight, finds the highest point, and
releases a small parachute there and a large one low above the ground. It does not steer.

```
type Settings: record {
    opening_height: Climb::Height
    falling_speed: f32 ? 1.0..100.0
    earliest: Time::Span
    latest: Time::Span
}
```

opening_height is where the large parachute opens, in metres above the pad, and falling_speed how
fast the rocket comes down under the small one, in metres a second, rather too fast than too slow.
No charge fires before earliest, which is longer than the motor burns. At latest the clock says that
the rocket is past its highest point: the time that a simulation of your rocket gives, and two
seconds more. Both count from the launch.

```
type Stage: choice -> u8 {
    OnPad
    Boosting
    Coasting
    FallingFast
    FallingSlowly
    Landed
}
```

```
type Reason: choice -> u8 {
    SwitchedOff
    NoPush
    NoAir
    NotStill
    NotUpright
    NoCharge
}
```

Why a rocket on the pad is not ready. With NoPush, NoAir or NoCharge it still does what it can when
somebody launches it, since one parachute is better than none.

```
type Measured: record {
    motion: Maybe<Motion::Motion>
    air: Maybe<Air::Air>
    has_charges: bool
    is_on: bool
}
```

The axes are those of a machine that stands on its fins, so down points out of its motor.
has_charges says that both charges let a small current through.

```
type Rocket: record {
    settings: Settings
    seconds: Attitude::Period
    stage: Stage
    reason: Maybe<Reason>
    pushing: Pushing::Pushing
    pressing: Pressing::Pressing
    climb: Climb::Climb
    fall: Fall::Fall
    charges: Charges::Charges
    launched_at: Time::Moment
    greatest_height: Climb::Height
    resting_height: Climb::Height
    resting_since: Time::Moment
    has_height: bool
    is_confirmed: bool
}
```

is_confirmed says that a second sign has shown the launch. has_height is false until climb and fall
have begun at a measured height, and resting_height and resting_since watch for the landing.

```
type Period: u64 ? 200us..5ms
```

```
make_rocket(settings: Settings, period: Period) = Rocket
```

period is the time from one step to the next.

```
step(change rocket: Rocket, measured: Measured, now: Time::Moment) = Charges::Outputs
```

Takes what the sensors say, or Nothing from one that has nothing new, and gives the outputs for the
charges. Call it at the pace of make_rocket. now is in milliseconds.

### Rocket::Restart

Lets a rocket go on after its computer has started again in the air, as a weak battery or the
watchdog can bring about.

```
type Page: record {
    turn: u32
    stage: u32
    age: u32
    ground: u32
    greatest: u32
    first: u32
    second: u32
    since_first: u32
    sum: u32
}
```

Plain numbers, since memory holds any bits after the power was off. turn is 0 on a page without a
flight. ground is in hundredths of a pascal, or 0 for a barometer that never spoke, and greatest is
a height in centimetres.

```
type Pages: record {
    pages: [Page; 2]
}
```

Put it in a region named noinit. note writes the older page, so a restart in the middle of that
leaves the other one whole.

```
blank: Page = Page {
    turn = 0,
    stage = 0,
    age = 0,
    ground = 0,
    greatest = 0,
    first = 0,
    second = 0,
    since_first = 0,
    sum = 0,
}
```

```
note(change pages: Pages, rocket: Rocket::Rocket, now: Time::Moment) = none
```

Call it after each step. A rocket that does not fly leaves nothing behind.

```
go_on(
    change pages: Pages,
    change rocket: Rocket::Rocket,
    is_on: bool,
    now: Time::Moment,
) = bool
```

Call it once at the start, before the first step. Gives true when the rocket flies. With the switch
off somebody stands beside it, and it forgets the flight.

## Who decides

### Rocket::Witnesses

Decides whether a charge may fire. Nothing else can make the value that Charges::fire needs, and no
sensor can bring it about alone.

```
type Permission: record {
    is_given: bool
}
```

Says that the witnesses agreed in this step. Only this module makes one, and nobody can copy it.

```
type Words: record {
    is_flying: bool
    air: bool
    push: bool
    clock: bool
}
```

Who says that the rocket is past its highest point: the barometer, the push alone, and a clock that
counts from the launch. is_flying says that a second sign has confirmed the launch, since a clock
that a wrong push has started is no witness.

```
type Descent: record {
    since_first: Time::Span
    longest_fall: Time::Span
    height: Maybe<Climb::Height>
    opening_height: Climb::Height
}
```

height is Nothing while the barometer is silent. The rocket is low after longest_fall, whatever the
barometer says.

```
allow_first(words: Words) = Maybe<Permission>
```

Two of the three have to agree, so one sensor that lies fires nothing, and one that is dead keeps no
parachute in the rocket.

```
allow_second(descent: Descent) = Maybe<Permission>
```

The large parachute opens low, so the wind does not carry the rocket away. Without a barometer it
opens soon after the first one.

### Rocket::Charges

The two charges that release the parachutes. Each one gets current for a second, and never both at
the same time, since a small battery can't fire two.

```
type Charges: record {
    first: Charge
    second: Charge
}
```

```
type Outputs: record {
    first: bool
    second: bool
}
```

Which outputs have to be on.

```
type Past: record {
    first: u32
    second: u32
    since_first: u32
}
```

Both charges as numbers, for a computer that starts again in the air.

```
make_charges() = Charges
```

```
fire_first(change charges: Charges, take permission: Witnesses::Permission) = none
```

Uses up a permission. A charge that has fired stays as it is.

```
fire_second(change charges: Charges, take permission: Witnesses::Permission) = none
```

```
update(change charges: Charges, now: Time::Moment) = Outputs
```

Call it in each step, and hand the result to the pins.

```
has_first_fired(charges: Charges) = bool
```

```
count_since_first(charges: Charges, now: Time::Moment) = Time::Span
```

Milliseconds since the first charge began to burn, or 0 before that.

```
note_past(charges: Charges, now: Time::Moment) = Past
```

```
take_up(past: Past, now: Time::Moment) = Charges
```

A charge that burned as the computer stopped gets current once more. It gets none a third time,
since a weak battery stops the computer with each try.

## Parts of a flight

### Rocket::Pushing

What the push sensor of a rocket tells: how hard something pushes it upward, and how fast it climbs
by the sum of that.

```
type Pushing: record {
    rest: Rest::Rest
    means: Maybe<Motion::Motion>
    attitude: Attitude::Attitude
    speed: Climb::Speed
    fastest: Climb::Speed
    gain: Climb::Gain
    hearing: Hearing
    feeling: Feeling
}
```

means is what the sensor says at rest, and Nothing until that is known or after a silence. speed is
the sum of the push since the launch, and fastest the most that it has been.

```
type Hearing: record {
    push: [Motion::Push; 3]
    changed_at: Time::Moment
    is_heard: bool
}
```

changed_at is when the sensor last said another push than before.

```
type Feeling: record {
    heavy_at: Time::Moment
    moving_at: Time::Moment
}
```

heavy_at is when the rocket last felt half of its weight or more, and moving_at when something last
pushed it out of its rest.

```
leaving_gain: f32 = 5.0
```

A push above the weight from which on a rocket is no longer at rest.

```
make_pushing() = Pushing
```

```
feel(
    change pushing: Pushing,
    motion: Maybe<Motion::Motion>,
    is_on_pad: bool,
    seconds: Attitude::Period,
    now: Time::Moment,
) = none
```

On the pad the sensor learns what it says at rest. In the air only its turning tells where up is,
since a rocket that coasts feels no weight.

```
is_known(pushing: Pushing) = bool
```

Tells whether the sensor speaks and knows its rest.

```
is_weightless(pushing: Pushing, now: Time::Moment) = bool
```

```
is_thrown(pushing: Pushing, now: Time::Moment) = bool
```

Tells whether the push looks like that of a whole launch: a high speed, and then two seconds without
weight.

```
forget_speed(change pushing: Pushing) = none
```

Begins the sum of the push again.

```
is_calm(pushing: Pushing, now: Time::Moment) = bool
```

Tells whether the rocket has felt its weight for a while and nothing else.

### Rocket::Pressing

What the barometer of a rocket tells: how high it is above the pad.

```
type Pressing: record {
    ground: Maybe<Air::Pressure>
    before: [Air::Pressure; 2]
    height: Climb::Height
    heard: u8 ? 0..2
    same: u8 ? 0..10
    higher: u8 ? 0..5
    heard_at: Time::Moment
}
```

ground is the pressure at the pad. same counts how many pressures in a row were alike, higher how
many heights in a row were those of a rocket that flies, and heard those since a silence.

```
make_pressing(ground: Maybe<Air::Pressure>) = Pressing
```

```
hear(
    change pressing: Pressing,
    air: Maybe<Air::Air>,
    is_on_pad: bool,
    now: Time::Moment,
) = Maybe<Climb::Time>
```

Gives the seconds since the last height when there is a new one. Each height comes from the middle
one of three pressures, so a single wrong number does nothing.

```
is_heard(pressing: Pressing) = bool
```

```
is_high(pressing: Pressing) = bool
```

Tells whether five heights in a row were those of a rocket that flies.

### Rocket::Climb

How high a rocket is and how fast it climbs. The push tells every change at once, and the barometer
keeps the sum of it from drifting away.

```
type Height: f32 ? -100_000.0..100_000.0
```

In metres above the pad.

```
type Speed: f32 ? -5000.0..5000.0
```

In metres a second, above 0 on the way up.

```
type Gain: f32 ? -2000.0..2000.0
```

By how many metres a second the climb gets faster in a second.

```
type Time: f32 ? 0.0..10.0
```

In seconds.

```
type Climb: record {
    height: Height
    speed: Speed
    fault: Fault
}
```

fault is what the push says too much, as from a sensor that sits a little askew.

```
begin_climb(height: Height) = Climb
```

```
rise(change climb: Climb, gain: Gain, seconds: Time) = none
```

Goes on by the push alone.

```
believe(change climb: Climb, height: Height, seconds: Time) = none
```

Takes a height of the barometer. seconds is the time since the last one.

### Rocket::Fall

Tells from the barometer alone that a rocket is past its highest point.

```
type Fall: record {
    mean: Climb::Height
    highest: Climb::Height
    lower: Lower
}
```

mean smooths the noise of the barometer, and lower counts how many heights in a row were below the
highest mean.

```
begin_fall(height: Climb::Height) = Fall
```

```
add(change fall: Fall, height: Climb::Height) = none
```

```
is_falling(fall: Fall) = bool
```
