# Lidar

Lidar reads sensors that measure distances with light: the LD19 and LD06, which turn, and the TF-
Luna and TFmini, which look at one spot. It gathers what a turning one sees and says whether the way
is free. Its modules are in `stdlib/lidar`.

Black cloth, glass and mirrors may give no light back, and neither does a wall out of reach.
`Surroundings::look` says `Hidden` then, and never `Free`. When it sees a thing as well, it says
`Blocked` with `may_hide`. Indoors turn away as from a thing. On an open field drive slowly, since a
black post looks the same.

`Unknown` says that nobody has looked everywhere for a quarter of a second, so stop then. One lost
packet does no harm.

```
use Lidar
use Lidar::Surroundings
use Lidar::TFLuna

@doc """
Something at 1.23 metres.
"""
luna_frame: [u8; 9] = [0x59, 0x59, 0x7B, 0x00, 0xF4, 0x01, 0xC8, 0x08, 0xF2]

@function """
What a lidar sees that turns once around: a wall at 3 metres, a post ahead at 800 millimetres, and
a black one on the right that sends no light back.
"""
see(angle: Lidar::Angle) = Lidar::Sight {
    when angle {
        1_000..1_500 -> Seen(800)
        9_000..9_300 -> Unseen
        _ -> Seen(3_000)
    }
}

tell(way: Surroundings::Way) = none {
    when way {
        Free -> Log::info("the way is free")
        Blocked(thing) -> {
            distance = thing.distance
            Log::info("something stands {distance} mm ahead")
        }
        Hidden -> Log::info("something may stand there that sends no light back")
        Unknown -> Log::info("nobody knows, so stop")
    }
}

@doc """
Asks whether there is a metre of room ahead, to the right and behind, in 60 degrees each. Then it
reads a frame of a TF-Luna, which looks at one spot only.
"""
reactor Main {
    var around: Surroundings::Surroundings = Surroundings::make_surroundings()
    var luna: TFLuna::Reader = TFLuna::make_reader()

    on start {
        tell(Surroundings::look(around, 33, 6, 1_000, 0))

        for index in 0..449 {
            angle: Lidar::Angle = index * 80
            point = Lidar::Point { angle = angle, sight = see(angle) }
            Surroundings::add(around, point, 0)
        }

        tell(Surroundings::look(around, 33, 6, 1_000, 100))
        tell(Surroundings::look(around, 6, 6, 1_000, 100))
        tell(Surroundings::look(around, 15, 6, 1_000, 100))
        tell(Surroundings::look(around, 15, 6, 1_000, 900))

        for byte in luna_frame {
            when TFLuna::receive(luna, byte) {
                Measured(Seen(distance)) -> Log::info("the TF-Luna sees something at {distance} mm")
                Measured(Unseen) -> Log::info("the TF-Luna sees nothing")
                _ -> none
            }
        }

        Linux::exit(0)
    }
}
```

The sensor looks along one flat plane. Stairs, the edge of a table and all that is lower than the
sensor stay unseen.

## What a lidar sees

### Lidar

What a lidar sees, the same for each kind of sensor.

```
type Distance: u16 ? 1..65_535
```

In millimetres.

```
type Angle: u16 ? 0..35_999
```

In hundredths of a degree, clockwise from the front of the sensor.

```
type Sight: choice -> u8 {
    Unseen
    Seen: Distance
}
```

Unseen says that no light came back, or too little or too much. A black or a shining thing may stand
there, or nothing at all, so it never means that the way is free.

```
type Point: record {
    angle: Angle
    sight: Sight
}
```

### Lidar::Surroundings

What stands around a machine: the nearest thing in each part of the circle, and where the sensor
could not see. The sensor has to give a point at least every 2 degrees.

```
type Part: usize ? 0..35
```

Parts of 10 degrees each. Part 0 is the one from the front to 10 degrees to the right.

```
type Surroundings: record {
    sectors: [Sector; 36]
    part: Part
    was_dark: bool
}
```

was_dark says that the last point sent no light back.

```
type Thing: record {
    distance: Lidar::Distance
    may_hide: bool
}
```

The nearest thing that was seen. With may_hide some of the light did not come back, so a black or a
shining thing may stand nearer.

```
type Way: choice -> u8 {
    Free
    Blocked: Thing
    Hidden
    Unknown
}
```

Blocked says that something was seen nearer than asked. Hidden says that nothing was, but that some
of the light did not come back, from a black or a shining thing or from too far away. Unknown says
that nobody has looked everywhere for too long, so stop as before a thing.

```
make_surroundings() = Surroundings
```

```
add(change surroundings: Surroundings, point: Lidar::Point, now: Time::Moment) = none
```

Takes one point. The points have to come in the order in which the sensor turns.

```
look(
    change surroundings: Surroundings,
    first: Part,
    count: PartCount,
    distance: Lidar::Distance,
    now: Time::Moment,
) = Way
```

Looks at so many parts from the first one on, clockwise, for things nearer than the distance.

```
type PartCount: usize ? 1..36
```

## Sensors

### Lidar::LD19

The LD19 and the LD06, which turn 10 times a second and measure 4500 points in it, on a serial port
at 230,400 baud. They send by themselves, and nothing has to be sent to them.

```
type Reader: record {
    bytes: Bounded<u8, 47>
}
```

bytes are the packet that is coming in. Zeroed memory is a reader that waits for its first one.

```
type Sweep: record {
    speed: u16
    points: [Lidar::Point; 12]
}
```

speed is in degrees a second, and the points stand in the order in which the sensor turns.

```
type News: choice -> u8 {
    NoNews
    Swept: Sweep
    Damaged
}
```

```
make_reader() = Reader
```

```
receive(change reader: Reader, byte: untrusted u8) = News
```

### Lidar::TFLuna

The TF-Luna, the TFmini and their kin, which look at one spot 100 times a second, on a serial port
at 115,200 baud. They send by themselves.

```
type Reader: record {
    bytes: Bounded<u8, 9>
}
```

```
type News: choice -> u8 {
    NoNews
    Measured: Lidar::Sight
    Damaged
}
```

```
make_reader() = Reader
```

```
receive(change reader: Reader, byte: untrusted u8) = News
```
