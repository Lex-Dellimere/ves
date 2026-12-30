# NMEA

NMEA reads what receivers of GPS, Galileo, GLONASS and BeiDou say over a serial line, mostly at
9,600 baud, and what instruments on boats say. It gives the place, the time, the height and the
speed in whole numbers. `examples/nmea/satellite_place` runs on a Pico 2.

A place is there only while the receiver knows one. Ask `is_measured` too: receivers also send
places that they have guessed, that somebody typed in, or that are simulated.

Some receivers count weeks in 10 bits. After 1,024 weeks, which is 19.6 years, their date goes back
by that time. Where it counts, compare it with the date of the build.

```
use NMEA

@doc """
Reads the place out of a sentence that comes byte by byte, as from a serial port.
"""
reactor Main {
    var receiver: NMEA::Receiver = NMEA::make_empty()

    on start {
        for byte in "$GPRMC,123519,A,4807.038,N,01131.000,E,022.4,084.4,230394,003.1,W*6A\r\n" {
            when NMEA::receive(receiver, byte) {
                Moved(track) -> when track.place {
                    Some(place) if track.is_measured -> Log::info(
                        "latitude {place.latitude}, longitude {place.longitude}",
                    )
                    _ -> Log::info("no satellites yet")
                }
                Damaged -> Log::info("a damaged sentence")
                _ -> none
            }
        }

        Linux::exit(0)
    }
}
```

`write` makes commands for a receiver, such as `PMTK220,200`.

Sentences that begin with `!`, such as those of ships over AIS, are passed over without news.

## A line

### NMEA

Reads the sentences of satellite receivers and of instruments on boats (NMEA 0183).

```
longest: usize = 120
```

The most letters between $ and *. The standard has 79, and many receivers send more.

```
type Receiver: record {
    text: Bounded<u8, 120>
    stage: Stage
    sum: u8
    told_sum: u8
}
```

text holds the newest sentence without its $ and its sum, until the next one begins. Zeroed memory
is a receiver that waits for its first sentence.

```
type News: choice -> u8 {
    NoNews
    Located: Position::Position
    Moved: Track::Track
    Other
    Damaged
}
```

Other stands for a whole sentence of another kind, whose fields NMEA::Fields reads.

```
make_empty() = Receiver
```

```
receive(change receiver: Receiver, byte: untrusted u8) = News
```

Takes one byte from the line. A sentence without a sum counts as damaged, and so does one with a
field that can't be read.

```
write(change line: Bounded<u8, room>, text: [u8; ..120]) = bool
```

Adds a sentence to a line, with its $, its sum and the end of the line. text stands between $ and *.
Gives false, and adds nothing, when it does not fit or holds a letter that it may not.

## Sentences

### NMEA::Position

The sentence GGA: where the receiver is, and how good that is.

```
type Quality: choice -> u8 {
    Unknown
    Measured
    Corrected
    Military
    Precise
    AlmostPrecise
    Guessed
    Typed
    Simulated
}
```

How a place was found. Precise and AlmostPrecise use a station on the ground (RTK). Only the first
five after Unknown come from satellites.

```
type Position: record {
    time: Maybe<Clock::TimeOfDay>
    place: Maybe<Place::Place>
    quality: Quality
    satellites: u8
    dilution: Maybe<u32>
    height: Maybe<i32>
}
```

place is Nothing while the receiver does not know it. height is in millimetres above the sea.
dilution is in hundredths: up to 200 is good, and above 1000 a place says little.

```
is_measured(position: Position) = bool
```

Tells whether satellites have measured the place now.

```
read(text: [u8; ..120]) = Maybe<Position>
```

Gives Nothing when a field can't be read.

### NMEA::Track

The sentence RMC: where the receiver is, when that was, and where it goes how fast.

```
type Track: record {
    midnight: Maybe<Date::Seconds>
    time: Maybe<Clock::TimeOfDay>
    place: Maybe<Place::Place>
    speed: Maybe<u32>
    course: Maybe<u32>
    is_measured: bool
}
```

speed is in millimetres a second, and course in hundredths of a degree from north by east. A
receiver that stands still often leaves it out. is_measured says that satellites gave all of it.

```
read(text: [u8; ..120]) = Maybe<Track>
```

Gives Nothing when a field can't be read.

```
find_seconds(track: Track) = Maybe<Date::Seconds>
```

Gives the seconds since 1970 when the sentence holds a date and a time.

## Fields

### NMEA::Place

Places on the earth. A sentence writes 48 degrees and 7.038 minutes north as 4807.038,N.

```
type Latitude: i32 ? -900_000_000..900_000_000
```

In ten millionths of a degree, which is about a centimetre: 481_173_000 for 48.1173 degrees north.
South is below 0.

```
type Longitude: i32 ? -1_800_000_000..1_800_000_000
```

In ten millionths of a degree. East is above 0, and west below.

```
type Place: record {
    latitude: Latitude
    longitude: Longitude
}
```

```
type Reading: choice -> u8 {
    Empty
    Known: Place
    Wrong
}
```

```
read(text: [u8; ..120], number: u8) = Reading
```

Reads four fields: a latitude, N or S, a longitude, and E or W.

### NMEA::Clock

The time of day and the date in a sentence, which are UTC.

```
type TimeOfDay: u32 ? 0..86_399_999
```

Milliseconds since midnight.

```
read_time(text: [u8; ..120], number: u8) = Maybe<TimeOfDay>
```

Reads a time such as 123519.25. The second 60 of a leap second counts as 59.

```
read_date(text: [u8; ..120], number: u8) = Maybe<Date::Seconds>
```

Reads a date such as 230394, the day first. The years 80 to 99 are those before 2000.

### NMEA::Fields

The fields of a sentence, which stand between commas. Field 0 is the name of the sentence.

```
type Span: record {
    first: usize
    end: usize
}
```

Where a field stands in its sentence.

```
type Number: choice -> u8 {
    Empty
    Whole: i64
    Wrong
}
```

Empty is a field that holds nothing, or that the sentence does not have.

```
type Places: u8 ? 0..9
```

```
find(text: [u8; ..120], number: u8) = Span
```

```
is_kind(text: [u8; ..120], kind: [u8; ..3]) = bool
```

Tells whether a sentence is of a kind such as "GGA", from any system of satellites.

```
read_single(text: [u8; ..120], number: u8) = u8
```

Gives the single letter of a field, or 0 when it holds none or several.

```
is_wrong(number: Number) = bool
```

```
find_count(number: Number) = Maybe<u32>
```

Gives a number that can't be below 0, or Nothing for a field that holds none.

```
count_or_zero(number: Number) = u32
```

```
read_number(text: [u8; ..120], number: u8, places: Places) = Number
```

Reads a decimal number as a whole one with this many places behind the point: 4500 for "4.5" with 3
places. More places are left out, and more than 9 digits before the point are wrong.
