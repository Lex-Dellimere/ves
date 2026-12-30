# Signal

Signal works on the samples of a converter: 16 bits each, at a fixed pace. It calculates in whole
numbers only. Its modules are in `stdlib/signal`.

```
use Math::Fraction16
use Math::Turn
use Signal::Biquad
use Signal::Design
use Signal::Period

rate: u32 = 2000

limits: Period::Limits = Period::Limits { low = -500, middle = 0 }

@function """
What a sensor at a fan gives: 25 turns in a second, and a hum of 300 on top.
"""
make_sample(place: u32) = i16 {
    fan = Turn::shorter_32((Design::find_pitch(25, rate) as Turn::Turn32) *% place)
    hum = Turn::shorter_32((Design::find_pitch(300, rate) as Turn::Turn32) *% place)

    bits(Fraction16::cosine(fan), i16) / 8 + bits(Fraction16::cosine(hum), i16) / 8
}

@doc """
Takes the hum away and measures how fast the fan turns.
"""
reactor Main {
    on start {
        filter = Design::design_low_pass(Design::find_pitch(60, rate), Design::flattest)
        var state: Biquad::State = Biquad::begin_at_rest()
        var meter: Period::Meter = Period::at_rest
        var turn: Period::Steps = 0

        for place in 1..rate {
            sample = Biquad::step(state, filter, make_sample(place))

            when Period::step(meter, limits, sample) {
                Some(steps) -> turn = steps
                Nothing -> none
            }
        }

        frequency = Period::find_frequency(turn, rate)
        Log::info("the fan makes {frequency} turns in 1000 seconds")

        Linux::exit(0)
    }
}
```

## Levels

### Signal::Level

The least, the greatest and the middle of a run of samples, and how strong the change in it is.

```
type Level: record {
    least: i16
    greatest: i16
    mean: i16
    effective: u16
}
```

effective is the root mean square (RMS) of the distances from the mean, so a sine with the height
1000 around any level has 707.

```
measure(samples: [i16; ..65_536]) = Maybe<Level>
```

Gives Nothing for an empty run.

### Signal::Scale

Turns the steps of a converter into a unit, by two points or a table (calibration, interpolation).

```
type Raw: i32 ? -8_388_608..8_388_607
```

The steps of a converter with up to 24 bits.

```
type Value: i32 ? -1_073_741_824..1_073_741_823
```

```
type Point: record {
    raw: Raw
    value: Value
}
```

```
find_on_line(first: Point, second: Point, raw: Raw) = Value
```

The value on the straight line through both points, also outside of them, to the nearest whole
number. Two points with the same raw give the value of the first one.

```
find_in_table(points: [Point; ..256], raw: Raw) = Maybe<Value>
```

The value between the two points of a table around raw. The points stand in the order of raw, and a
raw before the first or behind the last one gives the value of that point.

### Signal::Edge

Turns a level into edges with two limits (hysteresis), so noise around one of them makes no edge.

```
type Limits<T>: record {
    low: T
    high: T
    hold: u16
}
```

A level is high above high and low below low. hold is how many samples in a row have to say so,
which debounces a button, and 0 counts as 1.

```
type State: record {
    is_high: bool
    count: u16
}
```

count is how many samples in a row have said the opposite of is_high.

```
type Change: choice -> u8 {
    Still
    Rose
    Fell
}
```

```
low: State = State { is_high = false, count = 0 }
```

Where a level begins, before the first sample. Another one can begin high.

```
step(change state: State, limits: Limits<T>, sample: T) = Change
```

## Filters

### Signal::Design

Works out the weights of a Biquad from a frequency (Bristow-Johnson, Audio EQ Cookbook).

```
type Pitch: Turn::Turn32 ? 0x0001_0000..0x7FFF_0000
```

A frequency as the part of a turn that it goes on from one sample to the next.

```
type Quality: fixed32 ? 0.1..1000.0
```

How sharp a filter is. 0.707 is the flattest low pass, and more rings.

```
flattest: Quality = 0.70710678
```

```
find_pitch(frequency: u32, rate: u32) = Pitch ? rate > 0
```

The pitch of a frequency at this many samples each second. A frequency has to stay below half of
them.

```
design_low_pass(pitch: Pitch, quality: Quality) = Biquad::Biquad
```

```
design_high_pass(pitch: Pitch, quality: Quality) = Biquad::Biquad
```

```
design_band_pass(pitch: Pitch, quality: Quality) = Biquad::Biquad
```

Lets the pitch pass as it is, and less of all others.

```
design_notch(pitch: Pitch, quality: Quality) = Biquad::Biquad
```

Takes the pitch away, and lets all others pass. A greater quality takes less around it.

### Signal::Biquad

A filter of the second order: a low pass, a high pass, a band pass or a notch.

```
type Weight: i32
```

A number from -2 up to 2 in steps of 2^-30.

```
one: i64 = 0x4000_0000
```

```
type Biquad: record {
    ahead: [Weight; 3]
    back: [Weight; 2]
}
```

ahead weighs the last three samples, the newest one first, and back the last two results.

```
type Fine: i32 ? -134_217_728..134_217_727
```

A sample in steps of 1/256, with room for a filter that rings.

```
type State: record {
    samples: [Fine; 2]
    results: [Fine; 2]
    rests: [i64; 2]
}
```

rests are what the last two results have lost, in steps of 2^-30 of a Fine. They go into the next
ones in the form of the filter itself, so no pitch makes much of them.

```
is_stable(back: [Weight; 2]) = bool
```

Says whether a filter with these weights comes to rest when its samples do.

```
make_filter(ahead: [Weight; 3], back: [Weight; 2]) = Biquad ? is_stable(back)
```

A filter from weights that another program has worked out, with a leading weight of 1 for the result
itself.

```
make_nearest(ahead: [i64; 3], back: [i64; 2]) = Biquad
```

The stable filter that is nearest to these weights, for weights that a program works out itself.

```
begin_at_rest() = State
```

The state of a filter that has seen only zeros.

```
begin_at_level(sample: i16) = State
```

The state of a filter that has seen this sample for long and lets a level pass.

```
step(change state: State, filter: Biquad, sample: i16) = i16
```

Takes one sample and gives one result, the whole number that is nearest to the exact filter.

```
raise(sample: i16) = Fine
```

```
lower(fine: Fine) = i16
```

```
pass(change state: State, filter: Biquad, sample: Fine) = Fine
```

Like step, for filters one behind the other, so nothing is rounded between them.

### Signal::Weights

Works out the weights of a FIR filter from a frequency, by a sinc in a Blackman window.

```
design_low_pass(pitch: Design::Pitch) = [FIR::Weight; size]
```

Lets all below the pitch pass, and a level as it is. The edge is about 5.5 / size of the samples
each second wide, and what lies behind it gets about 66 dB weaker.

```
design_high_pass(pitch: Design::Pitch) = [FIR::Weight; size] ? size % 2 == 1
```

Lets all above the pitch pass, and takes a level away. The size has to be odd.

### Signal::FIR

Weighs the last size samples, and keeps the form of a signal. Equal weights make a moving average.

```
type Weight: i16
```

A weight in steps of 1/32768.

```
type Size: usize ? 3..512
```

```
type State<size: Size>: record {
    samples: [i16; size]
    place: usize ? 0..(size - 1)
}
```

place is where the oldest sample stands, and the next one goes there.

```
begin_at_level(sample: i16) = State<size>
```

The state of a filter that has seen this sample for long.

```
step(change state: State<size>, weights: [Weight; size], sample: i16) = i16
```

Takes one sample and gives one result, to the nearest whole number.

### Signal::Thinner

Makes fewer samples each second without false tones: a decimator with a CIC filter.

```
type Thinner<factor: u32>: record {
    sums: [u32; 3]
    last: [u32; 3]
    count: u32
}
```

A comb of the third order (Hogenauer, 1981). It adds and subtracts only, and the numbers wrap in
both halves alike, so no error stays.

```
begin() = Thinner<factor> ? factor >= 2 and factor <= 32
```

```
add(change thinner: Thinner<factor>, sample: i16) = Maybe<i16>
```

Takes one sample, and gives one for each factor of them. The first two after the begin are too low.

## Frequencies

### Signal::Period

Measures how long a signal takes for one turn, between two samples as well, by its zero crossings.

```
type Steps: u32
```

A time in steps of 1/256 of the time between two samples.

```
type Limits: record {
    low: i16
    middle: i16
}
```

The signal has to go below low before it can rise through middle again.

```
type Meter: record {
    last: i16
    age: Steps
    is_ready: bool
    has_begun: bool
}
```

age is the time since the signal has gone through the middle.

```
at_rest: Meter = Meter { last = 0, age = 0, is_ready = false, has_begun = false }
```

Where a meter begins, before the first sample.

```
step(change meter: Meter, limits: Limits, sample: i16) = Maybe<Steps>
```

Takes one sample, and gives the time of a turn when one has ended.

```
find_frequency(turn: Steps, rate: u32) = u32
```

How often a turn of this time fits into a second, in steps of 1/1000.

### Signal::Tone

How strong one frequency is and where in its turn it stands, as by a Goertzel filter.

```
type Tone: record {
    phase: Turn::Turn32
    across: i64
    up: i64
    count: Count
}
```

phase is the place in the turn of the tone, which goes on by one pitch with each sample. across and
up are the sums of the samples times its cosine and its sine.

```
silence: Tone = Tone { phase = 0, across = 0, up = 0, count = 0 }
```

Where a tone begins, before the first sample.

```
add(change tone: Tone, pitch: Turn::Turn32, sample: i16) = none
```

Takes one sample. pitch is the part of a turn from one sample to the next.

```
find_height(tone: Tone) = u16
```

The height of the tone. It is exact over whole turns, and other tones that make whole turns in the
same time count for nothing. A pitch of 0 or half a turn gives twice the height.

```
find_angle(tone: Tone) = Maybe<Turn::Turn32>
```

How far the tone is ahead of a cosine that began with the first sample, and Nothing for silence.

### Signal::Spectrum

All frequencies of a run of samples at once, by a fast Fourier transform (FFT) in whole numbers.

```
type Pair: record {
    across: i32
    up: i32
}
```

The sums of the samples times the cosine and the sine of one frequency.

```
is_size(size: usize) = bool
```

```
lay(change pairs: [Pair; size], samples: [i16; size]) = none ? is_size(size)
```

Lays the samples into a list of pairs. A run of whole turns needs nothing more, and any other one
goes through soften next.

```
soften(change pairs: [Pair; size]) = none ? is_size(size)
```

Lets the run begin and end softly, so a tone between two places stays near them (Hann window). Every
height becomes half as large.

```
transform(change pairs: [Pair; size]) = none ? is_size(size)
```

Turns the samples into frequencies in the same memory. Place 0 holds the level, and place n the tone
that turns n times in the run, up to size / 2. The others repeat them.

```
find_height(pairs: [Pair; size], place: usize) = u32 ? is_size(size) and place < size
```

How high the tone at one place is, in samples. Place 0 gives the level, without its sign. A run that
was softened gives half of all.

## Peaks

### Signal::Peak

Finds the peaks of a signal while its samples come in.

```
type Rule: record {
    least: i16
    fall: u16
    distance: u32
}
```

A peak is at least as high as least, and the signal falls by fall behind it before it rises by fall
again. A lower fall finds smaller peaks. distance is how many samples lie between two.

```
type Peak: record {
    height: i16
    age: u32
}
```

A peak that is certain. age is how many samples ago it was.

```
type Finder: record {
    best: i16
    age: u32
    since_peak: u32
    is_rising: bool
}
```

best is the greatest sample since the last valley, or the least one since the last peak.

```
nothing_yet: Finder = Finder {
    best = 32_767,
    age = 0,
    since_peak = 0xFFFF_FFFF,
    is_rising = false,
}
```

Where a finder begins, before the first sample.

```
step(change finder: Finder, rule: Rule, sample: i16) = Maybe<Peak>
```
