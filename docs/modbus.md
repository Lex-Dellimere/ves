# Modbus

Modbus asks and answers in the language of industrial sensors, drives and meters, over a serial line
or a stream of TCP. It takes and gives bytes, so it runs over any port. Its modules are in
`stdlib/modbus`.

```
use Modbus::Device
use Modbus::Line
use Modbus::Question
use Modbus::Reply

@function """
Setting 0 of the heater is the wanted temperature in tenths of a degree. It takes no more than 30
degrees.
"""
may_set(place: u16, value: u16) = bool -> place == 0 and value <= 300

@function """
What the heater with the address 5 does with the bytes of a serial line. Its answer goes back on the
same line.
"""
serve(change heater: Device::Device<1, 1>, change ear: Line::Reader, now: u32) = Bounded<u8, 256> {
    var line: Bounded<u8, 256> = Bounded()
    var answer: Bounded<u8, 253> = Bounded()

    when Line::take_frame(ear, now, 4) {
        Some(frame) -> when frame.address {
            5 -> {
                _ = Device::answer(
                    heater,
                    frame.message,
                    answer,
                    (place, value) -> may_set(place, value),
                )

                _ = Line::write(line, 5, answer)
            }
            _ -> none
        }
        Nothing -> none
    }

    line
}

@doc """
Sets a heater to 21.5 degrees, and then to 99, which it refuses.
"""
reactor Main {
    on start {
        var ear: Line::Reader = Line::make_empty()

        var heater: Device::Device<1, 1> = Device::Device {
            switches = [false],
            inputs = [false],
            settings = [180],
            readings = [0],
        }

        temperatures: [u16; 2] = [215, 990]

        for wanted in temperatures {
            question = Question::set_setting(0, wanted)
            var line: Bounded<u8, 256> = Bounded()
            _ = Line::write(line, 5, question)
            each(line, (byte) -> Line::receive(ear, byte, 0))
            back = serve(heater, ear, 10)
            each(back, (byte) -> Line::receive(ear, byte, 20))

            when Line::take_frame(ear, 30, 4) {
                Some(frame) -> when Reply::look_at(question, frame.message) {
                    Fits -> Log::info("the heater is set to {wanted}")
                    Refused(_) -> Log::info("the heater refuses {wanted}")
                    Wrong -> Log::info("the answer is damaged")
                }
                Nothing -> none
            }
        }

        Linux::exit(0)
    }
}
```

## A device

### Modbus::Device

A device that others read and set, as its answers to their questions.

```
type Device<truths: Size, numbers: Size>: record {
    switches: [bool; truths]
    inputs: [bool; truths]
    settings: [u16; numbers]
    readings: [u16; numbers]
}
```

Tables with truths places for truths and numbers places for numbers. The program changes inputs and
readings, and others change switches and settings.

```
type Size: usize ? 1..65_536
```

```
type News: choice -> u8 {
    Read
    Set: Job::Range
    Refused: Job::Refusal
}
```

What a question was. Set names the places that have a new value.

```
answer(
    change device: Device<truths, numbers>,
    question: [u8; ..253],
    change answer: Bounded<u8, room>,
    may_set: (u16, u16) -> bool,
) = News ? room >= Bytes::longest
```

Fills answer, which needs room for 253 bytes. may_set says whether a setting takes a number. When it
refuses one, no setting changes.

### Modbus::Job

What one device asks of another one (Modbus Application Protocol 1.1b3, 6).

```
type Table: choice -> u8 {
    Switches
    Inputs
    Settings
    Readings
}
```

Switches (coils) and Settings (holding registers) can be set by others. Inputs (discrete inputs) and
Readings (input registers) can only be read. The first of each pair holds truths.

```
type Range: record {
    table: Table
    first: u16
    count: u16
}
```

count places of a table, from first on.

```
type Refusal: choice -> u8 {
    UnknownJob
    UnknownPlace
    WrongValue
    Failed
    Busy
    Other: u8
}
```

Why a device refuses. Busy means that it has to be asked again later.

```
find_code(refusal: Refusal) = u8
```

```
find_refusal(code: u8) = Refusal
```

```
refused_bit: u8 = 0x80
```

The bit in the number of a job that says that the device refuses it.

```
set_one_switch: u8 = 5
```

```
set_one_setting: u8 = 6
```

```
set_switches: u8 = 15
```

```
set_settings: u8 = 16
```

```
find_reading_job(table: Table) = u8
```

```
find_table(job: u8) = Maybe<Table>
```

```
holds_truths(table: Table) = bool
```

```
find_most_read(table: Table) = u16
```

How many places fit into one answer.

```
most_switches_set: u16 = 1968
```

```
most_settings_set: u16 = 123
```

## Asking a device

### Modbus::Question

Writes the questions to a device, without what a line or a network puts around them.

```
read(range: Job::Range) = Maybe<Bounded<u8, 253>>
```

Gives Nothing when no place or more than Job::find_most_read places are asked for.

```
set_switch(place: u16, value: bool) = Bounded<u8, 253>
```

```
set_setting(place: u16, value: u16) = Bounded<u8, 253>
```

```
set_switches(first: u16, values: [bool; ..2000]) = Maybe<Bounded<u8, 253>>
```

Gives Nothing for no value, and for more than one message carries.

```
set_settings(first: u16, values: [u16; ..200]) = Maybe<Bounded<u8, 253>>
```

Gives Nothing for no value, and for more than one message carries.

### Modbus::Reply

Reads what a device has answered.

```
type Finding: choice -> u8 {
    Fits
    Refused: Job::Refusal
    Wrong
}
```

Fits: the device has done what the question asks. Wrong: the answer belongs to another question or
is damaged.

```
look_at(question: [u8; ..253], answer: [u8; ..253]) = Finding
```

```
read_number(answer: [u8; ..253], place: usize) = u16
```

A number of an answer that fits, counted from 0.

```
read_truth(answer: [u8; ..253], place: usize) = bool
```

### Modbus::Asker

Asks the devices on a serial line one after the other, and asks again when nobody answers.

```
type Pace: record {
    patience: Time::Span
    silence: Time::Span
    rest: Time::Span
    tries: u8
}
```

patience, the timeout, has to be longer than the slowest answer, since a late one names no question.
Where that is not known, a rest of twice the patience lets late answers pass by.

```
type Stage: choice -> u8 {
    Idle
    Waiting
    Asked
}
```

```
type Asker: record {
    stage: Stage
    address: Line::Address
    question: Bounded<u8, 253>
    answer: Bounded<u8, 253>
    reader: Line::Reader
    asked_at: Time::Moment
    tries: u8
    rests_since: Time::Moment
    rest: Time::Span
}
```

The line rests from rests_since on, so late answers to the last question pass by. Zeroed memory is
an asker without a question.

```
type News: choice -> u8 {
    NoNews
    Answered: Reply::Finding
    Told
    Silent
}
```

Answered: the answer is in asker.answer. Told: a question to everybody has gone out. Silent: the
device has not answered after all tries.

```
ask(change asker: Asker, address: Line::Address, question: [u8; ..253]) = bool
```

Gives false while another question has no answer yet.

```
transmit(
    change asker: Asker,
    now: Time::Moment,
    change line: Bounded<u8, room>,
) = bool ? room >= Line::longest
```

Adds the question to a line when it is due. Behind a question that went out more than once or had no
answer, it waits for the rest.

```
receive(change asker: Asker, byte: untrusted u8, now: Time::Moment) = none
```

```
look(change asker: Asker, pace: Pace, now: Time::Moment) = News
```

Says what has become of the question. Call it often.

## Lines and networks

### Modbus::Line

Messages on a serial line, each with the address of a device in front and a sum behind (Modbus RTU).

```
type Address: u8 ? 0..247
```

The address of a device. 0 means all of them, and nobody answers then.

```
everybody: Address = 0
```

```
longest: usize = 256
```

The longest frame: an address, a message and a sum.

```
type Reader: record {
    bytes: Bounded<u8, 256>
    heard_at: Time::Moment
    is_long: bool
}
```

Zeroed memory is a reader that waits for its first frame.

```
make_empty() = Reader
```

```
clear(change reader: Reader) = none
```

Forgets what has come so far.

```
type Frame: record {
    address: u8
    message: Bounded<u8, 253>
}
```

```
write(change line: Bounded<u8, room>, address: Address, message: [u8; ..253]) = bool
```

Adds a frame to a line, and leaves it as it was when it has no room.

```
receive(change reader: Reader, byte: untrusted u8, now: Time::Moment) = none
```

Takes a byte from the line.

```
take_frame(change reader: Reader, now: Time::Moment, silence: Time::Span) = Maybe<Frame>
```

Gives the frame that has ended, since a pause of silence is the only mark between two. It is the
time of 3.5 bytes: 4 milliseconds at 9600 bits a second, and 2 from 19,200 on.

### Modbus::Packet

Messages in a stream of TCP to port 502, each with its length in front (Modbus TCP).

```
port: u16 = 502
```

```
longest: usize = 260
```

The longest packet: 7 bytes in front and a message.

```
type Reader: record {
    bytes: Bounded<u8, 260>
    is_broken: bool
    is_whole: bool
}
```

Collects the bytes of a stream. is_broken says that they are no Modbus, and then the stream has to
be closed.

```
type Packet: record {
    number: u16
    unit: u8
    message: Bounded<u8, 253>
}
```

number is the same in a question and its answer. unit names a device behind a gateway.

```
make_empty() = Reader
```

```
clear(change reader: Reader) = none
```

```
write(change list: Bounded<u8, room>, number: u16, unit: u8, message: [u8; ..253]) = bool
```

Adds a packet to a list, and leaves it as it was when it has no room.

```
receive(change reader: Reader, byte: untrusted u8) = Maybe<Packet>
```

Takes a byte, and gives the packet that it ends.

### Modbus::Bytes

Puts numbers into a message and takes them out, the high byte first.

```
longest: usize = 253
```

The longest message without what a line or a network puts around it.

```
put(change list: Bounded<u8, room>, byte: u8) = none
```

```
put_word(change list: Bounded<u8, room>, word: u16) = none
```

```
read_byte(bytes: [u8; ..512], place: usize) = u8
```

Gives 0 behind the end.

```
read_word(bytes: [u8; ..512], place: usize) = u16
```

```
count_bytes(count: u16) = u16
```

```
read_truth(bytes: [u8; ..512], first: usize, number: usize) = bool
```

The lowest bit of the first byte stands for the first truth.

```
put_truths(change list: Bounded<u8, room>, truths: [bool; ..2000]) = none
```
