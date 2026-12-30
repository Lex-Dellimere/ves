# Appliance

Appliance holds what machines with a door, a heater and a panel need, such as ovens and washing
machines. A program that heats without a fresh look at the door does not build.
`examples/appliance/microwave` is the whole firmware of a microwave oven on a Pico 2.

`Door::look` gives a `Shut` only while both switches are shut. `Heater::keep_on` uses it up, so each
step of heating needs a new look, and the output goes off by itself 100 milliseconds after the last
one.

Nothing here waits. Call each part from `on every`, with the time in milliseconds.

```
use Appliance::Door
use Appliance::Heater

upper_switch: Pin = gp18 $ {
    input
}

lower_switch: Pin = gp19 $ {
    input
}

relay_pin: Pin = gp21 $ {
    output low
    fault low
}

@doc """
Heats while the door is shut. Each switch joins its pin to the ground then.
"""
reactor Main {
    owns upper: Pin = upper_switch
    owns lower: Pin = lower_switch
    owns relay: Pin = relay_pin
    var door: Door::Door = Door::make_door(false, 0)
    var heater: Heater::Heater = Heater::make_heater()

    on every 10ms {
        now = wrap(Bare::time_now() / 1_000_000, u32)

        when Door::look(door, not GPIO::read(upper), not GPIO::read(lower), now) {
            IsShut(shut) -> Heater::keep_on(heater, shut, now)
            IsOpen -> Heater::turn_off(heater)
            IsBroken -> Heater::turn_off(heater)
        }

        when Heater::update(heater, now) {
            true -> GPIO::high(relay)
            false -> GPIO::low(relay)
        }
    }
}
```

These modules don't replace the switches that cut the power by themselves in a machine that is sold.

## Heat and power

### Appliance::Door

The two switches behind the door of a machine that must not run while it is open.

```
type Shut: record {
    seen_at: Time::Moment
}
```

Says that both switches were shut a moment ago. Only look makes one, and nobody can copy it, so each
step of heating needs a fresh look.

```
type Door: record {
    is_broken: bool
    was_opened: bool
    differs: bool
    differs_since: Time::Moment
}
```

is_broken stays until repair clears it, so keep it in a journal. was_opened says that the door has
been open since the last call of forget_opening.

```
type Look: choice -> u8 {
    IsShut: Shut
    IsOpen
    IsBroken
}
```

IsBroken means that the switches did not agree for a second, as when one sticks.

```
make_door(is_broken: bool, now: Time::Moment) = Door
```

Takes is_broken from the journal that has kept it.

```
look(change door: Door, is_first_shut: bool, is_second_shut: bool, now: Time::Moment) = Look
```

Takes the state of both switches. Call it before each step of heating.

```
forget_opening(change door: Door) = none
```

Call it when a run ends. The next one waits until the door was open, as food has to be taken out.

```
repair(change door: Door, now: Time::Moment) = none
```

For the person who has mended the switches.

### Appliance::Heater

An output that goes off by itself unless somebody has looked at the door a moment ago.

```
type Heater: record {
    is_on: bool
    kept_at: Time::Moment
}
```

is_on is the level for the pin. Give the pin fault low as well, so a fault turns it off.

```
make_heater() = Heater
```

```
turn_off(change heater: Heater) = none
```

```
keep_on(change heater: Heater, take shut: Door::Shut, now: Time::Moment) = none
```

Turns the output on, or keeps it on for another 100 milliseconds. A look that is older than that
counts for nothing.

```
update(change heater: Heater, now: Time::Moment) = bool
```

Gives the level for the pin. Call it at least every 10 milliseconds.

### Appliance::Mains

When the voltage of the mains crosses zero, and when a relay has to be asked to switch there.

```
type Moment: u32
```

A clock that counts microseconds and wraps after 71 minutes.

```
type Mains: record {
    counted_from: Moment
    half_wave: u32
    shaking: u32
    count: u8
}
```

half_wave is the mean time between two crossings in microseconds, such as 10,000 at 50 hertz.
counted_from is where the crossing before the last one belongs by that mean. So it lies in the past,
also when the last edge came early or an interrupt noted it after somebody read the clock. shaking
is 16 times the mean distance of the last edges from their place.

```
make_mains() = Mains
```

```
note_crossing(change mains: Mains, at: Moment) = bool
```

Takes an edge of the detector. Gives false for one that is noise.

```
is_known(mains: Mains, now: Moment) = bool
```

Tells whether crossings come. Three that are missing mean that the mains or the detector are gone.

```
find_tenths_of_hertz(mains: Mains, now: Moment) = Maybe<u32>
```

Gives 50 or 60 hertz, rounded to tenths of a hertz.

```
type Place: choice -> u8 {
    AtZero
    AtPeak
}
```

Where in the wave a relay moves. AtZero spares the contacts of a heating wire, and those that open.
AtPeak turns on a transformer or a motor, which take the least current there.

```
find_switch_time(mains: Mains, now: Moment, delay: u32, place: Place) = Maybe<Moment>
```

Gives the next moment to ask a relay that needs so many microseconds to move, so that its contacts
move at that place of the wave.

### Appliance::Power

A part of the full power, by whole waves of the mains or by long periods of a relay.

```
type Percent: u8 ? 0..100
```

```
type Waves: record {
    due: u8 ? 0..99
}
```

Spreads whole waves evenly, so 25 percent is one wave in four. A whole wave has as much current in
one direction as in the other, which a transformer needs.

```
type Period: record {
    length: Time::Span
    warm_up: Time::Span
    least: Time::Span
}
```

A part that is slow to begin, such as a magnetron, heats from the end of warm_up on. least is the
shortest time that a relay stays on or off.

```
make_waves() = Waves
```

```
take_wave(change waves: Waves, percent: Percent) = bool
```

Call it at the start of each whole wave. Gives whether this one goes through.

```
find_time_on(period: Period, percent: Percent) = Time::Span
```

Gives how long the relay stays on in each period. No power is never on, and full power never off.
Between the longest time with a pause and always on it takes the nearer one.

```
is_on(period: Period, percent: Percent, passed: u32) = bool
```

Tells whether the relay is on after so much of the whole time.

## The panel

### Appliance::Keypad

Keys in rows and columns, where one row is read at a time.

```
type Rows: usize ? 1..8
```

```
type Row: record {
    held: u8
    seen: u8
    count: u8
}
```

held has a bit for each key of a row that is down, and seen what the last reading said.

```
type Keypad<rows: Rows>: record {
    lines: [Row; rows]
    row: usize
}
```

row is the one to connect before the next reading.

```
type Key: u8 ? 0..63
```

The row in the upper bits and the column in the lower three.

```
type News: choice -> u8 {
    NoNews
    Pressed: Key
    Released: Key
}
```

```
make_keypad() = Keypad<rows>
```

```
read(change keypad: Keypad<rows>, columns: u8) = News
```

Takes the columns of the present row, with a bit for each key that is down, and goes on to the next
row. Connect that one, and give it a few microseconds before the next reading. With four rows and a
reading each millisecond a key counts after 12 milliseconds.

```
is_down(keypad: Keypad<rows>, key: Key) = bool
```

### Appliance::Digits

Digits of seven segments that share their pins, so one of them is lit at a time.

```
type Segments: u8
```

The bits 0 to 6 are the segments a to g, and bit 7 is the point.

```
type Places: usize ? 1..8
```

```
type Display<count: Places>: record {
    places: [Segments; count]
    lit: usize
}
```

```
type Lit: record {
    place: usize
    segments: Segments
}
```

Turn all digits off, set the segments, and then turn this digit on.

```
point: Segments = 0x80
```

```
make_display() = Display<count>
```

```
light_next(change display: Display<count>) = Lit
```

Goes on to the next digit. At a call each millisecond four digits light up 250 times a second, which
no eye sees.

```
clear(change display: Display<count>) = none
```

```
show_text(change display: Display<count>, text: [u8; ..count]) = none
```

Shows a text from the left. A letter that seven segments can't show leaves its place dark.

```
show_number(change display: Display<count>, number: u32) = none
```

Shows a number at the right, without zeros in front. One that is too long shows lines.

```
show_time(change display: Display<4>, seconds: u32) = none
```

Shows minutes and seconds on four digits, with the point of the second digit for the colon.

```
find_segments(letter: u8) = Segments
```

### Appliance::Beeper

Short tones in a row, without waiting for them.

```
type Tones: record {
    count: u8
    tone: Time::Span
    pause: Time::Span
}
```

So many tones, each this long, with a pause behind each.

```
type Beeper: record {
    tones: Tones
    since: Time::Moment
}
```

```
make_beeper() = Beeper
```

```
play(change beeper: Beeper, tones: Tones, now: Time::Moment) = none
```

Begins at once, in the place of tones that still sound.

```
update(change beeper: Beeper, now: Time::Moment) = bool
```

Tells whether the buzzer sounds at this moment. Call it at least every few milliseconds.
