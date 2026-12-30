# Telemetry

Telemetry packs the values of a record by the ranges of their types and says when each one is worth
sending. It gives bytes to the program, which sends them over any line. Its modules are in
`stdlib/telemetry`.

```
use Telemetry
use Telemetry::BitReader
use Telemetry::BitWriter
use Telemetry::Changes

type Drone: record {
    height: u32 ? 0..500_000
    battery: u16 ? 0..5000
}

~Telemetry::share(note_drone, read_drone, Drone)

@doc """
A new height goes out ten times a second at most, and the battery when it has lost 100 millivolts.
"""
rules: [Changes::Rule; 2] = [
    Changes::Rule { step = 50, shortest = 100, longest = 5000 },
    Changes::Rule { step = 100, shortest = 1000, longest = 5000 },
]

@doc """
Lets a drone climb for a second, and reads on the ground what it sends.
"""
reactor Main {
    on start {
        var changes: Changes::Changes<2> = Changes::make_changes(rules)
        var drone: Drone = Drone { height = 0, battery = 4200 }
        var known: Drone = drone
        var writer: BitWriter::Writer<16> = BitWriter::make_empty()
        var reader: BitReader::Reader<16> = BitReader::make_empty()

        for step in 0..50 {
            drone.height = (step * 20) as u32
            now: u32 = (step * 20) as u32

            when note_drone(changes, drone, now) {
                true -> {
                    BitWriter::clear(writer)
                    Changes::write(writer, changes, now)
                    BitReader::open(reader, writer.bytes)
                    _ = read_drone(reader, known)
                    size = length(writer.bytes)
                    Log::info("{size} bytes: height {known.height}, battery {known.battery}")
                }
                false -> none
            }
        }

        Linux::exit(0)
    }
}
```

## Records

### Telemetry

Writes the functions that pack a record by the ranges of its types, for each record of a program.

```
pack(write_name: name, read_name: name, describe_name: name, shape: type) = code
```

Writes three functions for a record: one packs it, one reads it back and one describes it. Its
module has to use Telemetry::BitWriter, Telemetry::BitReader and Telemetry::Description.

```
share(note_name: name, read_name: name, shape: type) = code
```

Writes two functions for a record: one notes its values and says whether a field is due, and one
reads what has come. Its module has to use Telemetry::BitReader and Telemetry::Changes.

### Telemetry::Changes

Sends the fields of a record that have moved, each with a bit in front that says so.

```
type Rule: record {
    step: u64
    shortest: Time::Span
    longest: Time::Span
}
```

When a field goes out again: once shortest has passed and it is step away from what was sent, or
once longest has passed. A longest of 0 sends only what has moved.

```
type Field: record {
    number: u64
    sent: u64
    sent_at: Time::Moment
    size: Width::Bits
    has_sent: bool
    is_due: bool
}
```

The newest number of a field and the one that was sent last. Each counts from the lowest value of
its type, and size is how many bits it takes.

```
type Changes<count: usize>: record {
    rules: [Rule; count]
    fields: [Field; count]
    place: usize
}
```

A record of up to 32 fields. place counts them while a generated function goes through them. Zeroed
memory sends each field as soon as it moves.

```
type Seen: u32
```

A bit for each field, the lowest one for the first.

```
make_changes(rules: [Rule; count]) = Changes<count> ? count > 0
```

A record that has never been sent.

```
send_again(change changes: Changes<count>) = none ? count > 0
```

Lets every field go out again, as for somebody who begins to listen.

```
has_due(changes: Changes<count>) = bool
```

```
begin(change changes: Changes<count>) = none
```

```
look_at(change changes: Changes<count>, value: T, now: Time::Moment) = none
```

Notes the value of the field at place and whether it is due, and goes on to the next one.

```
write(
    change writer: BitWriter::Writer<room>,
    change changes: Changes<count>,
    now: Time::Moment,
) = none ? count > 0
```

Writes a bit for each field, and those that are due. One that has no room stays due.

```
read_next(
    change reader: BitReader::Reader<room>,
    change seen: Seen,
    change bit: Seen,
    change value: T,
) = none
```

Reads one field into value when it was sent, and adds its bit to seen. Then bit is the one of the
next field.

### Telemetry::Description

The names and kinds of the fields of a record, for a reader without its type.

```
type Page<room: usize>: record {
    bytes: Bounded<u8, room>
    count: u16
    is_full: bool
}
```

Each field: the size of its name, the name, a letter for its kind, its width in bits, its bits
behind the point, and its lowest whole number as eight bytes, the highest first.

```
clear(change page: Page<room>) = none
```

```
add(change page: Page<room>, value: T, name: [u8; ..255]) = none
```

## Frames

### Telemetry::Frame

Frames that carry the values of several channels, each with its number and its size.

```
type Front: record {
    start: u8
    count: u16
    time: Time::Moment
}
```

start is another number after each start of the sender, count goes up with each frame, and time is
in milliseconds.

```
type Number: u8 ? 0..63
```

The number of a channel. 0 ends a frame.

```
type Size: u16 ? 0..1023
```

How many bits the value of one channel takes.

```
type Entry: record {
    number: Number
    size: Size
}
```

The value of a channel that comes next in a frame.

```
begin(change writer: BitWriter::Writer<room>, front: Front) = none
```

```
add_entry(change writer: BitWriter::Writer<room>, entry: Entry) = bool
```

Announces a value, whose bits follow. Gives false, and changes nothing, when the frame has no room
for all of it.

```
open(change reader: BitReader::Reader<room>, bytes: [u8; ..65_535]) = Maybe<Front>
```

Gives Nothing for bytes that are no frame of this version.

```
read_entry(change reader: BitReader::Reader<room>) = Maybe<Entry>
```

Gives Nothing at the end of the frame, and when the rest of it is damaged.

### Telemetry::Listener

Counts what is missing in the frames of one sender.

```
type News: choice -> u8 {
    FirstOfStart
    InOrder
    Missing: u16
    Old
}
```

What a frame was. Missing holds how many frames before it have not come. Old means that it is no
newer than the last one, so its values are out of date.

```
type Listener: record {
    starts: Starts::Starts
    count: u16
    time: Time::Moment
    heard: u32
    missing: u32
}
```

count and time are those of the newest frame. heard and missing count the frames.

```
nobody: Listener = Listener {
    starts = Starts::nobody,
    count = 0,
    time = 0,
    heard = 0,
    missing = 0,
}
```

A listener that has heard nobody yet.

```
clear(change listener: Listener) = none
```

```
take_front(change listener: Listener, front: Frame::Front) = News
```

### Telemetry::Starts

Tells whether a sender has started again since it was heard last.

```
type Starts: record {
    has_heard: bool
    current: u8
    has_previous: bool
    previous: u8
    doubts: u8
}
```

The number of the start that is heard now, and that of the one before it. doubts counts what has
come from the one before since then.

```
type Verdict: choice -> u8 {
    First
    Same
    Next
    Late
}
```

First: nobody was heard before. Late: this was on its way since before the last start.

```
nobody: Starts = Starts {
    has_heard = false,
    current = 0,
    has_previous = false,
    previous = 0,
    doubts = 0,
}
```

```
take_start(change starts: Starts, start: u8) = Verdict
```

### Telemetry::Channel

The newest value of one thing, and when it has to be sent again.

```
type Pace: record {
    shortest: Time::Span
    longest: Time::Span
}
```

A value that has moved is sent once shortest has passed since the last one, and any value once
longest has passed. A longest of 0 sends only what has moved, known as report by exception.

```
type Channel<T>: record {
    value: T
    sent: T
    sent_at: Time::Moment
    has_value: bool
    has_sent: bool
}
```

```
set(change channel: Channel<T>, value: T) = none
```

```
is_due(channel: Channel<T>, pace: Pace, now: Time::Moment, has_moved: (T, T) -> bool) = bool
```

has_moved compares the value that was sent last with the newest one.

```
note_sent(change channel: Channel<T>, now: Time::Moment) = none
```

```
send_again(change channel: Channel<T>) = none
```

Lets the value go out again, as for somebody who begins to listen.

```
is_apart(one: T, other: T, step: u32) = bool
```

Tells whether a number has gone at least step away from another one.

## Events

### Telemetry::Events

Keeps what has happened until the other end says that it has it.

```
type Event<T>: record {
    count: u16
    oldest: u16
    time: Time::Moment
    value: T
}
```

What happened, with its count and its time. oldest is the count of the first event that is still
kept, so a reader knows which ones will never come.

```
type Events<T, kept: usize>: record {
    waiting: Bounded<Event<T>, kept>
    next_count: u16
    sent: usize
    waits_since: Time::Moment
    dropped: u32
}
```

sent counts the events, from the first one on, that are on their way since waits_since. dropped
counts those that newer ones pushed out.

```
clear(change events: Events<T, kept>) = none
```

```
add(change events: Events<T, kept>, value: T, now: Time::Moment) = none
```

Adds an event. The oldest one is lost when there is no room.

```
take_next(
    change events: Events<T, kept>,
    patience: Time::Span,
    now: Time::Moment,
) = Maybe<Event<T>>
```

The event to send now. All that wait begin again when the other end has said nothing for as long as
patience.

```
confirm(change events: Events<T, kept>, count: u16, now: Time::Moment) = none
```

Lets go of all events up to this count. A count of an event that was never sent changes nothing.

### Telemetry::EventOrder

Lets each event of a sender through once and in order, and counts those that will never come.

```
type Order: record {
    starts: Starts::Starts
    expected: u16
    heard_at: Time::Moment
    lost: u32
}
```

The count of the event that comes next, the time of the youngest one that was heard, and how many
are lost for good since the first one.

```
type News: choice -> u8 {
    New
    Known
    Early
}
```

New: take it. Known: it came before. Early: one before it is still missing.

```
nothing_yet: Order = Order { starts = Starts::nobody, expected = 0, heard_at = 0, lost = 0 }
```

```
clear(change order: Order) = none
```

```
take_event(change order: Order, start: u8, event: Events::Event<T>) = News
```

start is another number after each start of the sender. The first event that is heard tells where
the count begins, and what was before it doesn't count as lost.

```
find_last(order: Order) = u16
```

The count to confirm: the last event that has come in order.

## A line for many channels

### Telemetry::Plan

Shares one line between several channels by weight and by the bytes that it carries.

```
type Plan<count: usize>: record {
    weights: [u16; count]
    waited: [u32; count]
    credit: u64
    filled_at: Time::Moment
}
```

weights says how much each channel matters, and waited grows by it for as long as the channel is
due. credit is in thousandths of a byte.

```
type Place<count: usize>: usize ? 0..(count - 1)
```

```
type Budget: record {
    speed: u32
    burst: u32
}
```

The budget of a token bucket. speed is in bytes each second. burst is the most that may leave at
once after a quiet time, and has to be as long as the longest frame.

```
clear(change plan: Plan<count>, weights: [u16; count], now: Time::Moment) = none
```

```
pass_time(
    change plan: Plan<count>,
    budget: Budget,
    is_due: [bool; count],
    now: Time::Moment,
) = none
```

Counts the time that has passed. Call it at a steady pace, with what is due now.

```
choose_place(plan: Plan<count>) = Maybe<Place<count>>
```

The channel that has waited longest by its weight, or Nothing when none is due.

```
may_send(plan: Plan<count>, size: usize) = bool
```

```
note_sent(change plan: Plan<count>, place: Place<count>, size: usize) = none
```

size is what the value of this channel took of the frame, in bytes.

## Formats of others

### Telemetry::CCSDS

Packets as spacecraft and their ground stations use them (CCSDS 133.0-B-2, Space Packet Protocol).

```
type Source: u16 ? 0..2047
```

Which part of the craft a packet belongs to. 2047 is for packets that only fill a line.

```
filling: Source = 2047
```

```
type Count: u16 ? 0..16_383
```

The count of the packets of one source, which begins again at 0.

```
type Front: record {
    is_command: bool
    has_time: bool
    source: Source
    count: Count
}
```

A command goes to the craft, and telemetry comes from it. has_time says that the data begins with a
second front, which most crafts use for the time.

```
type Packet: record {
    front: Front
    first: usize
    size: usize
    behind: usize
}
```

A packet in a list of bytes: size bytes of data from first on. behind is where the next one begins.

```
front_size: usize = 6
```

```
write(change list: Bounded<u8, room>, front: Front, data: [u8; ..65_536]) = bool
```

Adds a packet to a list. Gives false, and adds nothing, for no data and when it has no room.

```
read(bytes: [u8; ..65_542], place: usize) = Maybe<Packet>
```

Reads the packet that begins at place. Gives Nothing for a cut one, for another version, and for one
that holds only a part of its data.

```
find_next_count(count: Count) = Count
```

### Telemetry::MAVLink

Frames of MAVLink 2, which drones and their ground stations speak.

```
type Speaker: record {
    system: u8
    component: u8
}
```

Who speaks: the number of a craft, and the part of it, such as 1 for the autopilot.

```
type Message: u32 ? 0..16_777_215
```

```
type Frame: record {
    speaker: Speaker
    count: u8
    message: Message
    data: Bounded<u8, 255>
}
```

A frame that has come whole. The data of a message ends with zeros that the sender leaves out, so
read_byte gives 0 behind its end.

```
type Reader: record {
    bytes: Bounded<u8, 280>
    damaged: u32
}
```

Collects the bytes of a line. damaged counts the frames with a wrong sum.

```
longest: usize = 267
```

The longest frame without a signature.

```
make_empty() = Reader
```

```
write(
    change line: Bounded<u8, room>,
    speaker: Speaker,
    count: u8,
    message: Message,
    extra: u8,
    data: [u8; ..255],
) = bool
```

Adds a frame to a line. extra is the byte that MAVLink gives each message (CRC_EXTRA). Gives false,
and adds nothing, when the line has no room.

```
receive(
    change reader: Reader,
    byte: untrusted u8,
    extra_of: (Message) -> Maybe<u8>,
) = Maybe<Frame>
```

Takes a byte and gives the next frame, when there is one. extra_of gives the extra byte of a
message, and Nothing for one that the program doesn't know, which is passed over.

```
read_data(frame: Frame, place: usize) = u8
```

A byte of the data of a frame, and 0 for one that the sender has left out.

### Telemetry::SenML

Measurements with a name and a unit, as brokers and clouds know them (SenML in CBOR, RFC 8428).

```
begin(change writer: CBOR::Writer<room>, count: u32, who: [u8; ..128], seconds: u64) = none
```

Begins a list of count measurements. who stands before the name of each one, such as
urn:dev:mac:0024befffe804ff1/, and seconds is the time of the list since 1970, or 0 for none.

```
write_number(
    change writer: CBOR::Writer<room>,
    own_name: [u8; ..64],
    own_unit: [u8; ..16],
    measured: f32,
) = none
```

Adds a number. The unit is one of RFC 8428, section 12.1, such as Cel, V or %RH.

```
write_truth(change writer: CBOR::Writer<room>, own_name: [u8; ..64], is_so: bool) = none
```

## Bits

### Telemetry::BitWriter

Writes whole numbers of any width into bytes without gaps, the highest bit first.

```
type Writer<room: usize>: record {
    bytes: Bounded<u8, room>
    free: u8 ? 0..8
    is_full: bool
}
```

free counts the bits of the last byte that hold nothing. is_full says that a number had no room, and
then nothing is written any more.

```
make_empty() = Writer<room>
```

```
clear(change writer: Writer<room>) = none
```

```
has_room_for(writer: Writer<room>, count: usize) = bool
```

```
write_bits(change writer: Writer<room>, number: u64, width: Width::Bits) = none
```

Writes the lowest bits of a number.

```
write(change writer: Writer<room>, value: T) = none
```

Writes a value in as many bits as its type needs. A type with parts stops the build with V0510.

### Telemetry::BitReader

Reads whole numbers of any width out of bytes, the highest bit first.

```
type Reader<room: usize>: record {
    bytes: Bounded<u8, room>
    place: usize
    is_wrong: bool
}
```

place counts bits. is_wrong says that the bytes ended too early or that no value has a number, and
then nothing more is read.

```
make_empty() = Reader<room>
```

A reader without bytes, before the first open.

```
open(change reader: Reader<room>, bytes: [u8; ..65_535]) = none
```

Begins to read bytes. More than the reader has room for are wrong.

```
has_bits(reader: Reader<room>, count: usize) = bool
```

```
skip(change reader: Reader<room>, count: usize) = none
```

Passes over a value that nobody wants, such as that of an unknown channel.

```
read_bits(change reader: Reader<room>, width: Width::Bits) = u64
```

```
read(change reader: Reader<room>, change value: T) = none
```

Reads into value. A number that no value of its type has is wrong, and leaves value as it was.

### Telemetry::Width

How many bits a whole number needs, by the range of its type.

```
type Bits: u8 ? 0..64
```

```
type Step: u8 ? 0..8
```

How many bits one byte gives or takes.

```
make_mask(step: Step) = u8
```

A byte whose lowest bits are 1, as many as step says.

```
count_bits(span: u64) = Bits
```

The bits for a number from 0 to span, which is 0 when there is only one.

```
find_span(value: T) = u64
```

The largest number that a value of this type gives. That of a float is the pattern of its bits, and
the lowest float has the largest one.

```
find_width(value: T) = Bits
```
