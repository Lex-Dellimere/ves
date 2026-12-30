# RadioControl

RadioControl reads the receivers of model planes, cars and drones: CRSF, as ExpressLRS and Crossfire
speak it, and SBUS. It takes one byte at a time from a serial port and gives sticks and switches.
Its modules are in `stdlib/radio_control`.

CRSF needs a port at 420,000 baud. SBUS needs one at 100,000 baud with an even parity and two stop
bits, and its line is inverted, so a transistor stands before the pin.

A receiver that has lost its radio sends nothing over CRSF, so keep the time of the last frame. Over
SBUS it goes on sending sticks that nobody moves, and those come as `LostRadio`.

```
use RadioControl
use RadioControl::CRSF

@doc """
One frame of an ExpressLRS receiver: roll half to the right, a quarter of the throttle, and the
switch on.
"""
frame: [u8; 26] = [
    0xC8, 0x18, 0x16, 0x79, 0x05, 0x5F, 0x91, 0xC0, 0x37, 0x71, 0xF0, 0x81, 0x0F, 0x7C, 0xE0, 0x03,
    0x1F, 0xF8, 0xC0, 0x07, 0x3E, 0xF0, 0x81, 0x0F, 0x7C, 0x4A,
]

tell(channels: RadioControl::Channels) = none {
    roll = RadioControl::read_stick(channels[0])
    throttle = RadioControl::read_lever(channels[2])
    Log::info("roll {roll}, throttle {throttle}")

    when RadioControl::read_switch(channels[4]) {
        High -> Log::info("the switch is on")
        _ -> Log::info("the switch is off")
    }
}

@doc """
Reads the sticks out of a frame that comes byte by byte, as from a serial port at 420,000 baud.
"""
reactor Main {
    var reader: CRSF::Reader = CRSF::make_reader()

    on start {
        for byte in frame {
            when CRSF::receive(reader, byte, 0) {
                Sticks(channels) -> tell(channels)
                Damaged -> Log::info("a damaged frame")
                _ -> none
            }
        }

        Linux::exit(0)
    }
}
```

## Sticks and switches

### RadioControl

What the sticks and switches of a radio say, the same for each kind of receiver.

```
type Channel: u16 ? 0..2047
```

A channel as it comes over the air: 172 at one end, 992 in the middle and 1811 at the other end.

```
type Channels: [Channel; 16]
```

Most radios send roll, pitch, throttle and yaw in the first four, and switches behind them.

```
type Stick: i16 ? -1000..1000
```

A stick that springs back to its middle, in thousandths of its way.

```
type Lever: u16 ? 0..1000
```

A lever that stays where it is, such as the throttle, in thousandths of its way.

```
type Switch: choice -> u8 {
    Low
    Middle
    High
}
```

```
type Pulse: u16 ? 880..2159
```

The length of the pulse that a servo would get, in microseconds.

```
read_stick(channel: Channel) = Stick
```

Counts a stick within a hundredth of its middle as 0, since no hand and no spring is exact.

```
read_lever(channel: Channel) = Lever
```

```
read_switch(channel: Channel) = Switch
```

```
find_pulse(channel: Channel) = Pulse
```

```
unpack(bytes: [u8; 22]) = Channels
```

Takes 16 channels of 11 bits out of 22 bytes, the lowest bit first. CRSF and SBUS both pack them
this way.

## Receivers

### RadioControl::CRSF

Receivers that speak CRSF, such as Crossfire and ExpressLRS, on a serial port at 420,000 baud.

```
type Reader: record {
    frame: Bounded<u8, 64>
    heard_at: Time::Moment
}
```

A frame that is coming in. Zeroed memory is a reader that waits for its first one.

```
type Link: record {
    quality: u8
    strength: i16
    noise_distance: i8
}
```

How well the receiver hears the radio. quality is the part of the frames that arrive, in percent,
and strength is in dBm, such as -60.

```
type News: choice -> u8 {
    NoNews
    Sticks: RadioControl::Channels
    LinkState: Link
    Damaged
}
```

```
make_reader() = Reader
```

```
receive(change reader: Reader, byte: untrusted u8, now: Time::Moment) = News
```

Takes one byte from the serial port. now is in milliseconds.

```
write_battery(
    change line: Bounded<u8, room>,
    millivolts: u32,
    milliamperes: u32,
    used: u32,
    percent: u8,
) = bool
```

Writes a frame for the radio, which shows the battery to the pilot. Send it right behind the sticks.
The line needs room for 12 bytes.

```
write_frame(change line: Bounded<u8, room>, kind: u8, payload: [u8; ..60]) = bool
```

Gives false, and writes nothing, when the line has no room.

### RadioControl::SBUS

Receivers that speak SBUS, such as those of Futaba and FrSky, at 100,000 baud on an inverted line.

```
type Reader: record {
    frame: Bounded<u8, 25>
    heard_at: Time::Moment
}
```

```
type Sticks: record {
    channels: RadioControl::Channels
    first_switch: bool
    second_switch: bool
    is_lost: bool
}
```

is_lost says that the receiver has missed this frame and repeats the last one.

```
type News: choice -> u8 {
    NoNews
    Came: Sticks
    LostRadio
    Damaged
}
```

A receiver that has lost its radio goes on sending sticks, which are its own invention. They come as
LostRadio, so nobody flies by them.

```
make_reader() = Reader
```

```
receive(change reader: Reader, byte: untrusted u8, now: Time::Moment) = News
```

Takes one byte from the serial port, which has 8 bits, an even parity and two stop bits. now is in
milliseconds.
