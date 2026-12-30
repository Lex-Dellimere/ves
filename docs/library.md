# The library

Written by `tests/library/reference.lisp` from the sources. The basic types and functions that need no module,
such as `Bounded`, `wrap` and `map`, stand in the [reference](reference.md), and the cryptography in
[crypto_reference.md](crypto_reference.md). These modules have pages of their own: [Net](net.md),
[HTTP](http.md), [MQTT](mqtt.md), [TLS](tls.md), [Link](link.md), [Readings](readings.md), [Alph](alph.md), [Flight](flight.md),
[RadioControl](radio_control.md), [Rocket](rocket.md), [Motor](motor.md), [Lidar](lidar.md), [Sensor](sensor.md)
and [Appliance](appliance.md) for the doors, heaters, mains, keys and digits of ovens and washing machines.
[Telemetry](telemetry.md), [Signal](signal.md), [Encoding](encoding.md), [Modbus](modbus.md), [Pattern](pattern.md)
and [NMEA](nmea.md) carry and read data, and [the card logger](../examples/card_logger) shows how to use an SD card.
[Crypto](crypto.md) tells which function fits which job. The [Pico 2](pico_2.md) and the [Pico](pico.md) have a page each.

## On every target

### Atomic

Reads and changes of atomic values, each in one step that no interrupt can split.

- `add(change value: atomic T, amount: T) = none`: Adds an amount.
- `read_and_add(change value: atomic T, amount: T) = T`: Adds an amount and gives the value from before.
- `swap(change value: atomic T, next: T) = T`: Writes a value and gives the one from before.
- `set_bits(change value: atomic T, mask: T) = none`: Sets every bit that is one in mask.
- `keep_bits(change value: atomic T, mask: T) = none`: Clears every bit that is zero in mask.
- `turn_bits(change value: atomic T, mask: T) = none`: Turns every bit that is one in mask.
- `read(value: atomic T) = T`: Reads the value.
- `write(change value: atomic T, next: T) = none`: Writes a value.

### Button

A button that bounces. A program reads the pin at a fixed pace and gives each reading to step.

```
key: Pin = gp15 $ {
    input
}

owns led: Pin = Board::led
owns key_pin: Pin = key
var state: Button::State = Button::open

on every 1ms {
    is_down = not GPIO::read(key_pin)

    when Button::step(state, is_down, 5) {
        Pressed -> GPIO::toggle(led)
        _ -> none
    }
}
```

- `type Event: choice -> u8 { Idle, Pressed, Released }`: What a button did at one reading.
- `type State: record { held: bool, changes: u8 }`: A button: whether it is held, and how many readings in a row said the opposite.
- `open: State`: A button that nobody holds.
- `step(change button: State, is_down: bool, enough: u8) = Event ? enough > 0`: Takes one reading.

### Checksum

Checks over a run of bytes, for packets and images. A layout names one after checksum.

- `crc8(bytes: [u8; ..268_435_455]) = u8`: The 8 bit check with the polynomial 0x07 and the first value 0.
- `crc16(bytes: [u8; ..268_435_455]) = u16`: The 16 bit check with the polynomial 0x1021 and the first value 0xFFFF.
- `crc32(bytes: [u8; ..268_435_455]) = u32`: The 32 bit check of Ethernet, zip and png.

### Journal

Records that outlive a loss of power. All journals of a region write one after the other into the
sectors that build.ves gives them, and a new record never touches an earlier one.

- `type Found: choice -> u8 { NeverWritten, Current, Migrated: u16, Newer: u16, Older, Lost }`: Where the value of recover comes from.
- `type Commit: choice -> u8 { Kept, Full, Failed }`: What became of a commit.
- `type Room: choice -> u8 { Ready, Worn }`: Whether there is room for the commits to come.
- `prepare(change region: Region) = Room`: Makes room for later commits.

### Memory

Raw memory, reached through the region that holds it. Memory::read(region, address) and
Memory::read_at(region, address, index) read the type of the name they go to. Memory::read_array
reads a whole array, and Memory::read_bytes(region, address, size) as many bytes as a number known
at build time says. Memory::view(region, address, count, function) lends a list to a function.
Memory::write(region, address, value) writes, and Memory::write_all(region, address, list) writes
the items of a list one behind the other. Memory::fence(region) keeps every access to memory and
devices before it ahead of those behind it, as a list that a device reads at the same time needs.
What is read is untrusted. An access that leaves the region, whose address does not suit the type,
or that touches a secret is a fault with the code V0906.

- `holds(region: Region, address: addr, size: usize, align: usize) = bool`: Says whether size bytes lie inside a region, at an address that is a multiple of align, and hold no secret.
- `holds_items(region: Region, address: addr, count: usize, size: usize, align: usize) = bool`: Says whether count items of size bytes lie inside a region, at an address that is a multiple of align.
- `holds_item(region: Region, address: addr, index: usize, size: usize, align: usize) = bool`: Says whether the item with a number, counted from 0, lies inside a region with every item before it.
- `fill_after(change region: Region, address: addr) = none`: Clears a region from an address on, 4 bytes at a time, up to its end or to the stack of the program.

### Pool

Buffers of one size that a program takes and gives back. A pool of nothing but zeros is full.

- `get(change pool: Pool<T, n>) = Maybe<T>`: Takes a buffer, or gives Nothing when every one is out.
- `give(change pool: Pool<T, n>, take buffer: T) = none`: Gives a buffer back, and clears one of secret items.

### Transform

Rotations between two named frames. The type of a rotation names the frame it takes a vector from
and the frame it takes it to, so the build stops when a rotation gets a vector of another frame or
when two rotations are joined in the wrong order. A Cosine is a fixed32 from -1.0 to 1.0 that says
how much of one axis lies along another.

- `is_rotation(rows: [[Cosine; 3]; 3]) = bool`: Says whether three rows are a rotation: each has the length 1 and stands at a right angle to the others, both to 1/1024, and they are no mirror image.
- `from_rows(rows: [[Cosine; 3]; 3]) = Transform<From, To> ? is_rotation(rows)`: The rotation with these rows, such as the way a sensor is mounted on a board.
- `from_tested_rows(rows: [[Cosine; 3]; 3]) = Maybe<Transform<From, To>>`: The rotation with rows that a program reads while it runs, such as a calibration out of flash.
- `level() = Transform<From, To>`: The rotation that changes nothing.
- `around_first(angle: Turn::Turn32) = Transform<From, To>`: The rotation of a frame From that is turned around the first axis of the frame To.
- `around_second(angle: Turn::Turn32) = Transform<From, To>`: The rotation of a frame From that is turned around the second axis of the frame To.
- `around_third(angle: Turn::Turn32) = Transform<From, To>`: The rotation of a frame From that is turned around the third axis of the frame To.
- `from_quaternion(real: Cosine, first: Cosine, second: Cosine, third: Cosine) = Maybe<Transform<From, To>>`: The rotation of a quaternion of any length: its real part, then its parts along the three axes.
- `turn(by: Transform<From, To>, vector: vector3 of U in From) = vector3 of U in To`: The vector seen from the frame To.
- `join(first: Transform<From, Middle>, second: Transform<Middle, To>) = Transform<From, To>`: The first rotation and then the second one, as one rotation.
- `straightened(by: Transform<From, To>) = Transform<From, To>`: The closest rotation to one whose rows have drifted through joins.
- `inverse(by: Transform<From, To>) = Transform<To, From>`: The way back.

### Allocator

Memory for sizes known only at run time, taken from the one allocator that build.ves declares. Its
memory is a row of blocks. Before each lies a header of 8 bytes, whose first word holds the size of
the block with its header, plus 1 when the block is taken. A size is a multiple of 8.

- `get(change store: Allocator, size: usize) = Maybe<Region>`: Takes size bytes, aligned to 8, or gives Nothing when no free block is that large.
- `give(change store: Allocator, take space: Region) = none`: Gives space back.

### SoftwareWatchdog

A watchdog in software for up to 32 tasks. Each task reports once in a period, and at the end of the
period the watchdog names those that did not.

- `type Task: u32 ? 0..31`: The number of a task.
- `type State: record { watched: u32, reported: u32 }`: The tasks to watch and those that reported, a bit for each.
- `idle: State`: A watchdog that watches nothing.
- `watch(change watchdog: State, task: Task) = none`: Watches a task from the next period on.
- `report(change watchdog: State, task: Task) = none`: Says that a task ran.
- `end_period(change watchdog: State) = u32`: Ends a period.

### ValueNumber

One whole number for each value of a plain type, for functions that pack values of any type.

- `type Kind: choice -> u8 { Whole, Fraction, Truth, Case, Float }`: What a type holds: whole numbers, numbers in fixed steps, a bool, a choice without values, or floats.
- `kind_of(like: T) = Kind`: Says what the type of like holds.
- `lowest_of(like: T) = i64`: Gives what the number 0 stands for: the lowest whole number, the lowest number of steps of a fraction, or the number of the lowest case.
- `bits_behind_point(like: T) = u8`: Gives how many bits of a fraction stand behind the point, so that one step is 2 to the power of that number below 0.
- `number_of(value: T) = u64`: Gives the distance of a value from the lowest one of its type: 0 or 1 for a bool, the case above the lowest one for a choice without values.
- `value_at(number: u64, like: T) = Maybe<T>`: Gives the value that a number stands for in the type of like, or Nothing when no value has it.

## Text, lists and queues

### Text

Lines of text: a line with numbers in it for a serial port or a display, and the words and numbers
of a line that came in. A line is a list with a count, such as Bounded<u8, 64>, and Bounded() is an
empty one. What does not fit into a line is cut, so a line with room left holds all that went into
it. Words stand between blanks, which are spaces, tabs and the ends of lines, and the first word has
the place 0.

```
var line: Bounded<u8, 32> = Bounded()
Text::add(line, "speed ")
Text::add_number(line, 400)

when Text::read_number(line, 1) {
    Some(speed) -> Log::info("{speed}")
    Nothing -> none
}
```

- `type Places: u32 ? 0..9`: A count of digits behind the point.
- `add(change line: Bounded<u8, size>, text: [u8; ..268_435_455]) = none`: Puts a text behind a line, as many of its letters as fit.
- `add_number(change line: Bounded<u8, size>, value: i64) = none`: Puts a whole number behind a line, with a sign when it lies below 0.
- `add_u64(change line: Bounded<u8, size>, value: u64) = none`: Puts a u64 behind a line.
- `add_hexadecimal(change line: Bounded<u8, size>, value: u64, least: NumberText::HexadecimalDigits) = none`: Puts a number in base 16 behind a line, with the letters A to F and with zeros in front up to least digits.
- `add_decimal(change line: Bounded<u8, size>, value: i64, places: Places) = none`: Puts a whole number behind a line with a point in front of its last digits, as many as places says, so 2315 with 2 places gives 23.15.
- `add_fixed32(change line: Bounded<u8, size>, value: fixed32, places: Places) = none`: Puts a fixed32 behind a line, rounded to places digits behind the point, the even one at a tie.
- `add_f32(change line: Bounded<u8, size>, value: f32, places: Places) = none`: Puts an f32 behind a line, rounded to places digits behind the point, the even one at a tie.
- `is_full(line: Bounded<u8, size>) = bool`: Tells whether a line has no room left, since what comes after that is cut.
- `receive(change line: Bounded<u8, size>, byte: untrusted u8) = bool`: Takes a byte from a wire into a line, and gives true when it ends the line.
- `count_words(line: [u8; ..count]) = u32`: Counts the words of a line.
- `word(line: [u8; ..count], place: usize) = Bounded<u8, count>`: Gives the word at a place of a line.
- `starts_with(line: [u8; ..count], words: [u8; ..64]) = bool`: Tells whether a line begins with these words, each of them whole, so set speedy 40 does not begin with set speed.
- `read_number(line: [u8; ..count], place: usize) = Maybe<i64>`: Reads the word at a place as a whole number in base 10, with a sign or none.
- `read_fixed32(line: [u8; ..count], place: usize) = Maybe<fixed32>`: Reads the word at a place as a decimal, such as -0.5, and gives the nearest fixed32.
- `read_f32(line: [u8; ..count], place: usize) = Maybe<f32>`: Reads the word at a place as a decimal, such as 2.5e-7, and gives the nearest f32.

### List

Sorts lists where they lie, turns them around, joins them and finds places in sorted ones. The order
comes as a function of two items that says whether the first one goes in front, such as (one, two)
-> one < two for numbers that rise.

```
var heights: [u16; 4] = [40, 10, 30, 20]
List::sort(heights, (one, two) -> one < two)
lowest = heights[0]
Log::info("{lowest}")
```

- `sort(change list: [T; ..size], goes_first: (T, T) -> bool) = none`: Sorts a list in the order of goes_first, which says whether its first item goes in front of its second one.
- `reverse(change list: [T; ..size]) = none`: Turns a list around, so that its last item stands in front.
- `join(change list: Bounded<T, size>, more: [T; ..count]) = bool`: Puts all items of another list behind a list, or gives false and changes nothing when there is no room for all of them.
- `place_in(list: [T; ..size], is_before: (T) -> bool) = usize ! 0..length(list)`: Finds a place in a sorted list by halving it.
- `around(list: [T; ..size], is_before: (T) -> bool) = (Maybe<T>, Maybe<T>)`: Gives the two items of a sorted list between which a place lies: the last one that is_before holds for, and the first one that it does not hold for.

### Queue

A queue of a fixed size, where the item that came first leaves first. A queue is a list with a
count, such as Bounded<u16, 8>, and Bounded() is an empty one. So length counts what waits, the
pattern [first, ..] looks at the item that leaves next, Bounded::clear throws all away, and each and
find work on a queue as on any list.

```
var waiting: Bounded<u16, 8> = Bounded()
is_kept = Queue::push(waiting, 40)
Log::info("{is_kept}")

when Queue::pop(waiting) {
    Some(next) -> Log::info("{next}")
    Nothing -> none
}
```

- `push(change queue: Bounded<T, size>, item: T) = bool`: Puts an item behind the others, or gives false and changes nothing when the queue is full.
- `push_latest(change queue: Bounded<T, size>, item: T) = none`: Puts an item behind the others, and drops the one that has waited longest when the queue is full.
- `pop(change queue: Bounded<T, size>) = Maybe<T>`: Takes out the item that has waited longest, or gives Nothing when the queue is empty.
- `is_empty(queue: Bounded<T, size>) = bool`: Tells whether nothing waits in the queue.
- `is_full(queue: Bounded<T, size>) = bool`: Tells whether push has no room left.

### Map

A map of a fixed size: values that a program finds again by their keys. A map is a list of pairs
with a count, such as Bounded<(u8, u16), 16>, and Bounded() is an empty one. So length counts the
keys, Bounded::clear forgets them all, and each, map and keep work on the pairs. A search looks at
one pair after the other, so its time grows with the number of keys. On a Cortex-M4 it takes about
20 cycles for each key that is a number, which suits some dozens of them. Keys are numbers, choices
without values, or records, tuples and lists of these.

```
var prices: Bounded<(u8, u16), 16> = Bounded()
is_kept = Map::put(prices, 3, 250)
Log::info("{is_kept}")

when Map::find(prices, 3) {
    Some(price) -> Log::info("{price}")
    Nothing -> none
}
```

- `put(change map: Bounded<(K, V), size>, key: K, value: V) = bool`: Keeps a value under a key, or gives false and changes nothing when the key is new and the map is full.
- `find(map: Bounded<(K, V), size>, key: K) = Maybe<V>`: Gives the value under a key, or Nothing when the key is not in the map.
- `remove(change map: Bounded<(K, V), size>, key: K) = none`: Forgets a key and its value.

### Set

A set of a fixed size: items that a program has seen or allows, each of them once. A set is a list
with a count, such as Bounded<u32, 16>, and Bounded() is an empty one. So length counts the items,
Bounded::clear takes them all out, and each and keep work on a set. A search looks at one item after
the other, so its time grows with the number of items. On a Cortex-M4 it takes about 20 cycles for
each item that is a number, which suits some dozens of them. Items are numbers, choices without
values, or records, tuples and lists of these.

```
var seen: Bounded<u32, 16> = Bounded()
is_kept = Set::add(seen, 7)
is_known = Set::has(seen, 7)
Log::info("{is_kept} {is_known}")
```

- `has(set: Bounded<T, size>, item: T) = bool`: Tells whether an item is in the set.
- `add(change set: Bounded<T, size>, item: T) = bool`: Puts an item into the set, or gives false and changes nothing when the item is new and the set is full.
- `remove(change set: Bounded<T, size>, item: T) = none`: Takes an item out of the set.

## Sensors

### Sensor::BMP280

The BMP280, a sensor for air pressure and temperature on an I2C bus. Its address is 0x76, or 0x77
when its pin SDO is high.

- `type Calibration: record { warmth: [i64; 3], pressure: [i64; 9] }`: The 12 numbers each sensor got at the factory.
- `type Reading: record { warmth: i32, pressure: u32 }`: A reading: hundredths of a degree Celsius and pascals.
- `calibration_of(bytes: [u8; 24]) = Calibration`: Takes the calibration from the 24 bytes that begin at register 0x88.
- `convert(calibration: Calibration, bytes: [u8; 6]) = Maybe<Reading>`: Turns the 6 bytes that begin at register 0xF7 into a reading.
- `start(change bus: I2C in On, address: I2C::Address) = Maybe<Calibration>`: Finds the sensor, reads its calibration and lets it measure all the time, about 20 times a second.
- `read(change bus: I2C in On, address: I2C::Address, calibration: Calibration) = Maybe<Reading>`: Reads the newest measurement.

### Sensor::LIS3DH

The LIS3DH, a sensor for acceleration on an SPI bus. The bus takes mode 0 and up to 10 MHz. Its
select pin is an output that the program puts high at the start.

- `type Range: choice -> u8 { TwoG, FourG, EightG, SixteenG }`: The largest acceleration the sensor measures, in g.
- `type Motion: record { x: i16, y: i16, z: i16 }`: An acceleration along each axis, in thousandths of g.
- `start(change bus: SPI, change select: Pin, range: Range) = bool`: Finds the sensor and lets it measure all three axes 100 times a second with 12 bits.
- `is_measuring(change bus: SPI, change select: Pin) = bool`: Says whether the sensor still measures as start told it to.
- `convert(low: u8, high: u8, range: Range) = i16`: Turns the two bytes of an axis, the low one first, into thousandths of g.
- `read(change bus: SPI, change select: Pin, range: Range) = Maybe<Motion>`: Reads the newest acceleration.

## Files on a card

### FAT

Files on a card that every computer can read, in the forms FAT16 and FAT32, with long names. Each
function begins a job, and take_step says which block the program reads or writes next. So a volume
can lie on an SD card, a flash chip or a disk. SDCard::Files and BlockCache::Files do the steps for
a card and for a cache. A file keeps all bytes from before its last save or close that finished,
also when the power fails later. A cut may leave clusters that belong to no file, which cost room
and harm nothing. This rests on a device that keeps either the old block or the new one when its
power fails. It makes no folders, deletes and renames nothing, and writes only behind the end of a
file. A new name has 1 to 195 letters of ASCII. Cards of 64 GB and more come with exFAT, which it
refuses, so format them as FAT32.

- `type Answer: choice -> u8 { Finished, AtEnd, NotFound, NoRoom, WrongName, WrongKind, Locked, Damaged, NoVolume, Failed, Unready }`: How a job ended.
- `type Step: choice -> u8 { Read: u32, Write: u32, Over: Answer }`: What the program does next: read a block of the device into volume.block, write volume.block to it, or take the answer.
- `type Mode: choice -> u8 { Closed, ToRead, ToAppend }`: What a file is open for.
- `type File: record { mode: Mode, size: u32, place: u32, first: u32, cluster: u32, entry_block: u32, entry_slot: Entry::Slot, is_changed: bool }`: An open file.
- `type Volume: record { block: [u8; 512], text: Bounded<u8, 512>, file: File, found: Entry::Details, free_clusters: u32, now: Stamp::Stamp, shape: Shape::Shape, blocks: u32, job: Stage::Job, buffer: Stage::Buffer, search: Folder::Search, making: Making::Making, growth: Growth::Growth, progress: Contents::Progress }`: A volume with one block of it, about 1,500 bytes.
- `mount(change volume: Volume, blocks: u32) = none`: Finds the volume on a device with a number of blocks: on all of it, or in its first partition with FAT16 or FAT32.
- `open(change volume: Volume, path: [u8; ..255], mode: Mode) = none`: Opens a file by its path, such as "logs/today.txt".
- `read(change volume: Volume) = none`: Puts the next bytes of the file into volume.text, 512 at most.
- `append(change volume: Volume, bytes: [u8; ..512]) = none`: Puts bytes behind the file.
- `save(change volume: Volume) = none`: Writes all that was appended, and the new size.
- `close(change volume: Volume) = none`: Saves the file and closes it.
- `list(change volume: Volume, path: [u8; ..255]) = none`: Goes to a folder whose names read_name gives.
- `read_name(change volume: Volume) = none`: Puts the next name of the folder into volume.text, in UTF-8, and what the folder says of it into volume.found.
- `measure_free(change volume: Volume) = none`: Counts the free clusters, for count_free_bytes.
- `count_free_bytes(volume: Volume) = u64`: Gives in bytes what measure_free has counted last.
- `set_time(change volume: Volume, seconds: Date::Seconds) = none`: Sets the time that the files get which are made or saved from now on.
- `is_mounted(volume: Volume) = bool`: Tells whether a volume is mounted, which a failure of the device ends.
- `take_step(change volume: Volume, was_done: bool) = Step`: Gives the next step of the job that was begun last.

### FAT::Formatting

Makes an empty volume on all of a device, which FAT::mount takes then. All files on it are lost. The
first block is emptied first and written last, so a loss of power in between leaves no volume.

- `type Form: choice -> u8 { BySize, As16, As32 }`: The form of a new volume.
- `begin(change volume: FAT::Volume, blocks: u32, form: Form) = none`: Begins to make a volume on a device with a number of blocks.
- `take_step(change volume: FAT::Volume, was_done: bool) = FAT::Step`: Gives the next step, as FAT::take_step does for all other jobs.

### SDCard

SD cards on an SPI bus: blocks of 512 bytes, with a sum over each command and block. A job that came
to harm on the wire begins again up to two times. A card starts at 100 to 400 kHz. So set the bus to
400 kHz with SPI::set_speed before start, and to a faster speed once the card has started. set_speed
tells the module the new one. Each wait ends: after 200 ms for a block to read, 500 ms for one to
write, and 1 second for the start. The limits count bytes on the bus, so they need no clock.

- `type Answer: choice -> u8 { Finished, NoCard, Damaged, TooSlow, Refused, Unfit, Locked, Unready }`: How a job ended.
- `type Turn: choice -> u8 { Speak: u8, Rest, Over: Answer }`: What goes over the bus next: a byte with the select pin low, 0xFF with the select pin high, or nothing more.
- `type Card: record { blocks: u32, is_locked: bool, counts_blocks: bool, is_second: bool, pace: u32, turns: u32, order: Order::Order, first: Order::Order, address: u32, tries: u8, heard: u8, answer: Answer, talk: Talk::Talk }`: A card, not started while blocks is 0, as in zeroed memory.
- `start(change card: Card, hertz: u32) = none`: Wakes a card.
- `set_speed(change card: Card, hertz: u32) = none`: Tells the speed of the bus, by which the limits on all waits are counted.
- `read(change card: Card, number: u32) = none`: Reads a block of 512 bytes, counted from 0, into the block that take_turn gets.
- `write(change card: Card, number: u32) = none`: Writes a block.
- `take_turn(change card: Card, change block: [u8; 512], heard: u8) = Turn`: Takes the byte that came back for the last turn, and gives the next one.
- `is_resting(card: Card) = bool`: Tells whether no job runs.
- `give_up(change card: Card) = none`: Ends a job for a bus that does not get on.
- `ask(change card: Card, order: Order::Order, argument: u32) = none`: Sends an order to the card, for the parts of this library that talk to it.

### SDCard::Bus

Moves the bytes of a card over an SPI bus in mode 0. The select pin is high at the start.

- `work(change bus: SPI, change select: Pin, change card: SDCard::Card, change block: [u8; 512], bytes: u32) = Maybe<SDCard::Answer>`: Goes on with a job for a number of bytes at most, so that a reaction ends in time.
- `finish(change bus: SPI, change select: Pin, change card: SDCard::Card, change block: [u8; 512]) = SDCard::Answer`: Does a job to its end.

### SDCard::Files

Joins a volume to the card that holds it. SDCard::start and SDCard::Bus::finish start the card,
FAT::mount with card.blocks finds the volume, and finish here does each job of the volume. After
Failed start the card and mount the volume again. A job on a card or a volume that is not ready ends
with Unready, so the last answer tells about all of them.

- `work(change bus: SPI, change select: Pin, change card: SDCard::Card, change volume: FAT::Volume, bytes: u32) = Maybe<FAT::Answer>`: Goes on with a job of the volume for a number of bytes at most, so that a reaction ends in time.
- `finish(change bus: SPI, change select: Pin, change card: SDCard::Card, change volume: FAT::Volume) = FAT::Answer`: Does a job of the volume to its end.

## Storage and pages of a kernel

### ATADisk

An ATA disk behind the ports of a PC, as a kernel finds it in QEMU and in older computers. The
module says which port comes next, and the program reads or writes it. So the module runs anywhere,
and a kernel can do something else between two ports. The processor moves every word, one block for
each command, so it suits a first kernel. The disk raises no interrupt. It has to know addresses of
48 bits and blocks of 512 bytes. QEMU has such a disk with: -M pc -drive
if=ide,format=raw,file=disk.img ATADisk::Files keeps files on it, and examples/kernel_disk is a
kernel that does so.

- `first_channel: u16`: The first port of the two channels of a PC.
- `second_channel: u16`: The first port of the second pair of disks in a PC.
- `type Answer: choice -> u8 { Finished, NoDisk, Unfit, TooSlow, Broken, Unready }`: How a job ended.
- `type Step: choice -> u8 { ReadByte: u16, ReadWord: u16, WriteByte: (u16, u8), WriteWord: (u16, u16), Over: Answer }`: What the program does next: read a port and give its value to the next call, write a value to a port, or take the answer.
- `type Job: choice -> u8 { Identify, ReadBlock, WriteBlock, Flush }`: What a disk is asked to do.
- `type Stage: choice -> u8 { Resting, Quieting, Selecting, Pausing, WaitingForIdle, Commanding, WaitingForData, Moving, WaitingForEnd }`: How far the disk has come with its job.
- `type Disk: record { blocks: u64, number: u64, channel: u16, is_second: bool, job: Job, stage: Stage, next: Stage, place: u16, waits: u32, answer: Answer }`: A disk.
- `start(change disk: Disk, channel: u16, is_second: bool) = none`: Begins to look for a disk on a channel, as the first or the second one there, and asks its size.
- `read(change disk: Disk, number: u64) = none`: Begins to read a block into the block that take_step gets.
- `write(change disk: Disk, number: u64) = none`: Begins to write the block that take_step gets.
- `flush(change disk: Disk) = none`: Begins to make the disk keep all that it was given.
- `is_resting(disk: Disk) = bool`: Says whether the disk has no job, so that a new one can begin.
- `take_step(change disk: Disk, change block: [u8; 512], heard: u16) = Step`: Gives the next step of the job.

### ATADisk::Files

Files on the ATA disk of a PC, with a cache of 64 blocks between the disk and its FAT volume. Each
function works to the end of its job, so it suits a kernel that starts. What add writes may wait in
the cache until save_all has finished. After Failed start the disk again. A volume has one open
file, so save a file that you opened with FAT before add or read_all.

- `type Storage: record { disk: ATADisk::Disk, cache: BlockCache::Cache<64>, volume: FAT::Volume }`: A disk, its cache and its volume, 37,000 bytes.
- `finish(change ports: IOPorts, change storage: Storage) = FAT::Answer`: Does the job that a function of FAT has begun on the volume, such as FAT::list, to its end.
- `save_all(change ports: IOPorts, change storage: Storage) = bool`: Brings all that waits in the cache to the disk, and makes the disk keep it.
- `start(change ports: IOPorts, change storage: Storage, channel: u16, is_second: bool) = FAT::Answer`: Finds a disk and mounts its volume.
- `add(change ports: IOPorts, change storage: Storage, path: [u8; ..255], bytes: [u8; ..512]) = FAT::Answer`: Puts bytes behind a file, which is made when it is not there, and closes it.
- `read_all(change ports: IOPorts, change storage: Storage, path: [u8; ..255], change list: Bounded<u8, most>) = FAT::Answer`: Reads a whole file into a list, in place of what the list held.

### BlockCache

Keeps blocks of a drive in memory, between a file system and the driver of the drive. A block that
was read comes from memory the next time. A written block waits in memory until flush, or until its
place is needed. The drive gets the writes in the order in which the file system made them, so a
loss of power leaves the drive as it was between two of them. A drive with a write cache of its own
may change the order between two Settles, and settles_each asks for one behind every Store.

- `type Size: usize ? 2..4096`: How many blocks a cache holds.
- `type Place<count: Size>: usize ? 0..(count - 1)`: The number of a block in the cache.
- `type State: choice -> u8 { Empty, Clean, Waiting }`: Whether a place holds a block, and whether the drive still has to get it.
- `type Slot: record { number: u64, state: State, touched: u64, written: u64 }`: What a place holds.
- `type Job: choice -> u8 { Resting, Reading, Writing, Flushing }`: What the cache does with its device at the moment.
- `type Asked: choice -> u8 { NothingAsked, LoadAsked, StoreAsked, SettleAsked }`: What the program has asked the cache for.
- `type Answer: choice -> u8 { Finished, Failed, Unready }`: How a job ended.
- `type Step: choice -> u8 { Load: u64, Store: u64, Settle, Over: Answer }`: What the program does next: read a block of the drive into blocks[place], write blocks[place] to it, make the drive keep all it was given, or take the answer.
- `type Cache<count: Size>: record { blocks: [[u8; 512]; count], slots: [Slot; count], incoming: [u8; 512], place: Place<count>, number: u64, job: Job, asked: Asked, jobs: u64, writes: u64, hits: u64, misses: u64, is_unsettled: bool, settles_each: bool }`: A cache of count blocks.
- `is_resting(cache: Cache<count>) = bool`: Says whether the cache has nothing to do with its device.
- `read(change cache: Cache<count>, number: u64) = none`: Begins to fetch a block.
- `write(change cache: Cache<count>, number: u64, block: [u8; 512]) = none`: Begins to keep a block.
- `flush(change cache: Cache<count>) = none`: Begins to bring every write that waits to the drive.
- `forget(change cache: Cache<count>) = none`: Empties the cache, for a drive that was changed.
- `count_waiting(cache: Cache<count>) = usize`: Counts the blocks that were changed and do not stand on the device yet.
- `take_step(change cache: Cache<count>, was_done: bool) = Step`: Gives the next step of the job that was begun last.

### BlockCache::Files

Joins a volume to a cache, so that a program moves blocks only between the cache and the drive.
examples/kernel_files does so with a disk in memory.

- `type Step: choice -> u8 { Load: u64, Store: u64, Settle, Over: FAT::Answer }`: What the program does next, as in BlockCache, with the answer of the volume.
- `take_step(change cache: BlockCache::Cache<count>, change volume: FAT::Volume, was_done: bool) = Step`: Gives the next step of the volume's job.

### Pages

Page tables of x86-64 with four levels, for a kernel or a boot loader. They map virtual addresses to
physical ones in pages of 2 MB where both addresses allow it, and of 4 KB elsewhere. No page can be
written and run at once. The bit for that needs EFER.NXE, which the kernel sets before CR3. After
unmap the kernel has to run INVLPG for each page, or load CR3 again. A map that a kernel loads keeps
the first 4 GB mapped to themselves, since the program and the interrupt controller lie there.

- `page_size: u64`: The bytes of a page.
- `large_size: u64`: The bytes of a large page, 2 MiB.
- `type Size: usize ? 1..262_144`: How many tables there is room for.
- `type Caching: choice -> u8 { WriteBack, WriteThrough, Uncached }`: How the processor caches a page.
- `type Use: choice -> u8 { Constants, Code, Data }`: What a page is for.
- `type Rights: record { use_as: Use, is_for_user: bool, caching: Caching }`: What a page is for, whether programs of a user may reach it, and how the processor caches it.
- `type Answer: choice -> u8 { Finished, NoRoom, Taken, Misplaced }`: Misplaced means an address or a size that is no multiple of 4 KB, that x86-64 does not have, or that cuts a large page.
- `type Tables<count: Size>: record { tables: [[u64; 512]; count], start: u64, used: usize ? 0..count }`: The tables, of which the first is the outermost one.
- `find_start(change tables: Tables<count>) = none`: Notes where the tables lie, for memory that is mapped to itself, as it is after a start.
- `forget_all(change tables: Tables<count>) = none`: Takes every page out of the tables.
- `use_now(change core: Core, tables: Tables<count>) = none`: Gives the tables to the core, which walks them from the next instruction on.
- `map_range(change tables: Tables<count>, virtual: u64, physical: u64, size: u64, rights: Rights) = Answer`: Maps size bytes from a virtual address on to those from a physical one on.
- `unmap(change tables: Tables<count>, virtual: u64, size: u64) = Answer`: Takes size bytes from a virtual address on out of the tables.
- `find(tables: Tables<count>, virtual: u64) = Maybe<u64>`: Gives the physical address behind a virtual one, or Nothing when no page is there.
- `find_for_user(tables: Tables<count>, virtual: u64, is_written: bool) = Maybe<u64>`: Gives the physical address behind a virtual one where a program of a user may read, or may also write.

### Pages::Frames

The free physical memory of a kernel, in frames of 4 KB with one bit for each. Zeroed memory has no
free frame, so a kernel gives it what the memory map of the firmware calls free.

- `type Size: usize ? 1..4_194_304`: Each word stands for 64 frames, which are 256 KB.
- `type Frames<words: Size>: record { free: [u64; words], first: u64 }`: A bit is 1 when its frame is free.
- `give(change frames: Frames<words>, start: u64, size: u64) = none`: Makes the whole frames in a stretch of memory free, also those that take_row gave before.
- `reserve_all(change frames: Frames<words>, start: u64, size: u64) = none`: Keeps each frame that a stretch of memory touches from being taken, as those of the kernel.
- `take_row(change frames: Frames<words>, wanted: u64) = Maybe<u64>`: Takes a number of frames in a row, and gives the address of the first, or Nothing when there is no such row.
- `count_free(frames: Frames<words>) = u64`: Counts the frames that nobody has taken.

### Pages::UserSpace

The memory of one program of a user: its map, and the frames behind it. A kernel maps its own ranges
into the tables first, then loads a program, runs it with UserMode, and empties the space when the
program has ended. The kernel runs with a map that leads each address of RAM to the place with the
same number.

- `type Room: usize ? 1..65_536`: How many frames a program can have.
- `type Space<count: Pages::Size, room: Room>: record { tables: Pages::Tables<count>, frames: Bounded<u64, room> }`: A map and the frames of a program.
- `type Answer: choice -> u8 { Finished, NoMemory, Taken, Misplaced, NoProgram }`: Misplaced means an address or a size that no program can have.
- `add(change space: Space<count, room>, change frames: Frames::Frames<words>, address: u64, size: u64, use_as: Pages::Use) = Answer`: Gives a program memory of its own, filled with 0, from the page of an address to the page of the last byte.
- `load(change space: Space<count, room>, change frames: Frames::Frames<words>, file: [u8; ..size]) = Answer`: Puts a program from a file into its space.
- `empty(change space: Space<count, room>, change frames: Frames::Frames<words>) = none`: Takes all of a program out of memory, its map as well.

### Pages::UserMemory

Memory of a program that a kernel reads or writes for it, such as the text behind the pointer of a
system call. Each page is looked up in the map of the program first, so a wrong pointer gives false
and never a fault in the kernel. The kernel runs with a map that leads each address of RAM to the
place with the same number.

- `read_into(tables: Pages::Tables<count>, address: untrusted u64, size: untrusted u64, change into: Bounded<u8, room>) = bool`: Copies size bytes from the memory of a program behind a list.
- `write(change tables: Pages::Tables<count>, address: untrusted u64, bytes: [u8; ..1_048_576]) = bool`: Copies bytes into the memory of a program, only where it may write itself.

### ELF

Programs in the ELF format, as ves build makes them for LinuxX86_64: where a program begins, and
which parts of the file go to which addresses. For a kernel or a boot loader that reads a program
from a disk. The file may come from anywhere. read_head refuses all but a program for x86-64 with
fixed addresses, and read_part gives a part only when it lies inside the file.

- `type Head: record { entry: u64, table: u64, part_count: u32 }`: Where the first instruction of a program is, and how many parts its file tells of.
- `type Part: record { address: u64, load_address: u64, size: u64, first: u64, filled: u64, is_code: bool, is_written: bool }`: A part of a program.
- `type Entry: choice -> u8 { Loaded: Part, NotLoaded, Damaged }`: What an entry in the table of a file is.
- `read_head(file: [u8; ..count]) = Maybe<Head>`: Reads the head of a file.
- `read_part(file: [u8; ..count], head: Head, number: u32) = Entry`: Reads the entry with a number, from 0 up to part_count, which is left out.
- `copy_into(change room: Region, file: [u8; ..count]) = Maybe<addr>`: Puts a program that runs without a system into a region, where its own build.ves places it, and gives the address where it begins.

### Firmware

What the firmware of a PC tells before the program takes over the machine: which memory is free,
where the screen lies in memory, and where the ACPI tables begin. The build calls take_over before
the first reaction. A program that starts from UEFI gets all three, one that starts through PVH gets
the memory and the tables, and one that another program of Ves starts with Boot::jump gets what that
one had.

- `type Range: record { start: u64, size: u64, is_free: bool }`: A range of memory.
- `type Screen: record { start: u64, width: u32, height: u32, line: u32, is_red_first: bool }`: The screen: 4 bytes for each point, and line points from the start of one line to the next.
- `range_count() = u32`: How many ranges of memory the firmware has told of.
- `range(number: u32) = Maybe<Range>`: The range with a number, from 0 on.
- `is_free(start: u64, size: u64) = bool`: Tells whether all of a stretch of memory is free.
- `screen() = Maybe<Screen>`: The screen, when the firmware has set one up.
- `acpi_tables() = Maybe<u64>`: The address of the first ACPI table, the RSDP.

### UserMode

Programs of users on a PC: code that the kernel does not trust and that reaches only the pages its
map gives it. run enters a program and comes back with what the program needs, so a kernel with
several programs is a loop that runs one, answers it and goes on to the next. The map of a program
is a value of Pages::Tables. It holds the pages of the program with is_for_user = true, and with
false what the kernel itself needs while the program runs: its code, its memory and the devices that
its interrupt reactions use. Interrupts stay on in a program.

- `type Program: record { words: [u64; 84] }`: The registers of a program that does not run right now, and the map it runs with.
- `type Fault: record { number: u8, code: u64, place: u64, wanted: u64 }`: What the core refused to a program: the number of the exception, such as 14 for a page it may not use and 13 for an instruction it may not run, the error code, the address of the instruction, and the address that it wanted when the number is 14.
- `type Reason: choice -> u8 { Asks, Paused, Broke: Fault }`: Why a program stands still.
- `type Call: record { number: untrusted u64, values: [untrusted u64; 6] }`: A system call as the program made it, with the instruction syscall: the number in rax, and the values in rdi, rsi, rdx, r10, r8 and r9.
- `start_at(change program: Program, map: u64, place: u64, stack: u64) = none`: Makes a program that begins at an address with a stack, both of its own map, and with 0 in all other registers.
- `run(change core: Core, change program: Program) = Reason`: Runs a program until it makes a system call, does what it may not, or pause is called.
- `call_of(program: Program) = Call`: The system call that a program waits in.
- `answer(change program: Program, value: u64) = none`: Gives a program the answer to its system call, in rax.
- `pause() = none`: Lets run come back with Paused once the interrupt reactions have ended.

## Readings, control and dates

### Filter

Filters that smooth a stream of readings. A reading is a number of up to 32 bits, whole or not, and
may have a unit. Every filter begins at its first reading and gives the type that the readings have.
For smooth and for a mean, an f32 counts in steps of 1/65536, and one beyond 4,294,967,296 either
way as that number.

- `type Share: fixed32 ? 0.001..1.0`: How far one reading moves the value: 1.0 takes the reading as it is, and 0.125 goes an eighth of the way.
- `type LowPass: record { share: Share, value: Maybe<FineSteps> }`: A low pass: its share, and its value in steps of 2^-28 once it had a reading.
- `low_pass(share: Share) = LowPass`: A low pass that had no reading.
- `smooth(change filter: LowPass, reading: T) = T`: Takes one reading and gives the smoothed value.
- `median(change last: Bounded<T, size>, reading: T) = T ? size > 0`: Takes one reading and gives the one in the middle of the last readings by size.
- `mean(change last: Bounded<T, size>, reading: T) = T ? size > 0`: Takes one reading and gives the mean of the last ones, of as many as the list has room for.
- `type Stream<T>: record { least: T, greatest: T, count: Count, whole: i64, part: i64 }`: What a stream of readings held so far.
- `add(change stream: Maybe<Stream<T>>, reading: T) = none`: Adds one reading to a stream.
- `mean_of(stream: Stream<T>) = T`: The mean of all readings of a stream.

### PID

A control loop with three terms, which holds a speed, a temperature or an angle at the value wanted.
The program measures at a fixed pace and calls step each time. The loop calculates in whole numbers
of 64 bits, so it gives the same numbers on every processor and needs no float unit. Its sum also
keeps errors that are too small for the steps of an f32.

- `type Gain: f32 ? 0.0..50_000.0`: A gain.
- `type Gains: record { proportional: Gain, integral: Gain, derivative: Gain }`: The three gains, in units of the output.
- `type Period: u64 ? 1us..3600s`: The time from one step to the next, from a microsecond to an hour.
- `type Loop<T>: record { proportional: Weight, integral: Weight, derivative: Weight, low: T, high: T, sum: Part, before: Maybe<Steps> }`: A loop whose output is a number of the type T from low to high.
- `start(gains: Gains, period: Period, low: T, high: T) = Loop<T> ? low <= high`: A loop at rest, whose output stays from low to high.
- `tune(change loop: Loop<T>, gains: Gains, period: Period) = none`: Gives a loop that runs other gains, or tells it another period.
- `step(change loop: Loop<T>, wanted: U, measured: U) = T`: Takes the value wanted and the value measured and gives the output.
- `take_over(change loop: Loop<T>, given: T) = none`: Goes on from an output that something else has set, as after control by hand: with no error the next step gives that output.
- `restart(change loop: Loop<T>) = none`: Starts a loop again, as after a pause: the sum is 0, and the next step gives no third term.

### Date

Dates and times of day from the seconds since 1 January 1970, and back, for the years 1970 to 2099.
The time is UTC. Leap seconds are not counted, as in the clocks of Unix, so every day has 86,400
seconds.

```
moment = Date::from_seconds(1_766_620_800)
Log::info("{moment.year}-{moment.month}-{moment.day}")
```

- `type Seconds: u32 ? 0..4_102_444_799`: Seconds since 1 January 1970, up to the last second of 2099.
- `type Year: u16 ? 1970..2099`: A year.
- `type Month: u8 ? 1..12`: A month, 1 for January.
- `type Day: u8 ? 1..31`: A day of a month.
- `type Hour: u8 ? 0..23`: An hour of a day.
- `type Minute: u8 ? 0..59`: A minute of an hour.
- `type Second: u8 ? 0..59`: A second of a minute.
- `type Moment: record { year: Year, month: Month, day: Day, hour: Hour, minute: Minute, second: Second }`: A date and a time of day.
- `type Weekday: choice -> u8 { Monday = 1, Tuesday = 2, Wednesday = 3, Thursday = 4, Friday = 5, Saturday = 6, Sunday = 7 }`: A day of the week, with the numbers of ISO 8601.
- `from_seconds(seconds: Seconds) = Moment`: The date and the time of day.
- `days_in(year: Year, month: Month) = Day`: How many days a month has.
- `to_seconds(moment: Moment) = Maybe<Seconds>`: The seconds of a moment, or Nothing for a day that its month does not have, such as 30 February.
- `weekday(seconds: Seconds) = Weekday`: The day of the week.

## Telemetry

### Telemetry

Writes the functions that pack a record by the ranges of its types, for each record of a program.

- `pack(write_name: name, read_name: name, describe_name: name, shape: type) = code`: Writes three functions for a record: one packs it, one reads it back and one describes it.
- `share(note_name: name, read_name: name, shape: type) = code`: Writes two functions for a record: one notes its values and says whether a field is due, and one reads what has come.

## Signals

### Signal::Biquad

A filter of the second order: a low pass, a high pass, a band pass or a notch.

- `type Weight: i32`: A number from -2 up to 2 in steps of 2^-30.
- `one: i64`: The number 1 as the filter counts, with 30 bits behind the point.
- `type Biquad: record { ahead: [Weight; 3], back: [Weight; 2] }`: ahead weighs the last three samples, the newest one first, and back the last two results.
- `type Fine: i32 ? -134_217_728..134_217_727`: A sample in steps of 1/256, with room for a filter that rings.
- `type State: record { samples: [Fine; 2], results: [Fine; 2], rests: [i64; 2] }`: rests are what the last two results have lost, in steps of 2^-30 of a Fine.
- `is_stable(back: [Weight; 2]) = bool`: Says whether a filter with these weights comes to rest when its samples do.
- `make_filter(ahead: [Weight; 3], back: [Weight; 2]) = Biquad ? is_stable(back)`: A filter from weights that another program has worked out, with a leading weight of 1 for the result itself.
- `make_nearest(ahead: [i64; 3], back: [i64; 2]) = Biquad`: The stable filter that is nearest to these weights, for weights that a program works out itself.
- `begin_at_rest() = State`: The state of a filter that has seen only zeros.
- `begin_at_level(sample: i16) = State`: The state of a filter that has seen this sample for long and lets a level pass.
- `step(change state: State, filter: Biquad, sample: i16) = i16`: Takes one sample and gives one result, the whole number that is nearest to the exact filter.
- `pass(change state: State, filter: Biquad, sample: Fine) = Fine`: Like step, for filters one behind the other, so nothing is rounded between them.

### Signal::Design

Works out the weights of a Biquad from a frequency (Bristow-Johnson, Audio EQ Cookbook).

- `type Pitch: Turn::Turn32 ? 0x0001_0000..0x7FFF_0000`: A frequency as the part of a turn that it goes on from one sample to the next.
- `type Quality: fixed32 ? 0.1..1000.0`: How sharp a filter is.
- `flattest: Quality`: The quality of a filter that passes all it lets through at nearly the same strength, one over the root of two.
- `find_pitch(frequency: u32, rate: u32) = Pitch ? rate > 0`: The pitch of a frequency at this many samples each second.
- `design_low_pass(pitch: Pitch, quality: Quality) = Biquad::Biquad`: Gives a filter that lets slow changes through and holds fast ones back.
- `design_high_pass(pitch: Pitch, quality: Quality) = Biquad::Biquad`: Gives a filter that lets fast changes through and holds slow ones back.
- `design_band_pass(pitch: Pitch, quality: Quality) = Biquad::Biquad`: Lets the pitch pass as it is, and less of all others.
- `design_notch(pitch: Pitch, quality: Quality) = Biquad::Biquad`: Takes the pitch away, and lets all others pass.

### Signal::Edge

Turns a level into edges with two limits (hysteresis), so noise around one of them makes no edge.

- `type Limits<T>: record { low: T, high: T, hold: u16 }`: A level is high above high and low below low.
- `type State: record { is_high: bool, count: u16 }`: count is how many samples in a row have said the opposite of is_high.
- `type Change: choice -> u8 { Still, Rose, Fell }`: What a sample did: it stayed on its side, rose over the upper limit, or fell under the lower one.
- `low: State`: Where a level begins, before the first sample.
- `step(change state: State, limits: Limits<T>, sample: T) = Change`: Takes the next sample and says whether it crossed a limit.

### Signal::FIR

Weighs the last size samples, and keeps the form of a signal. Equal weights make a moving average.

- `type Weight: i16`: A weight in steps of 1/32768.
- `type Size: usize ? 3..512`: How many samples a filter looks at.
- `type State<size: Size>: record { samples: [i16; size], place: usize ? 0..(size - 1) }`: place is where the oldest sample stands, and the next one goes there.
- `begin_at_level(sample: i16) = State<size>`: The state of a filter that has seen this sample for long.
- `step(change state: State<size>, weights: [Weight; size], sample: i16) = i16`: Takes one sample and gives one result, to the nearest whole number.

### Signal::Level

The least, the greatest and the middle of a run of samples, and how strong the change in it is.

- `type Level: record { least: i16, greatest: i16, mean: i16, effective: u16 }`: effective is the root mean square (RMS) of the distances from the mean, so a sine with the height 1000 around any level has 707.
- `measure(samples: [i16; ..65_536]) = Maybe<Level>`: Gives Nothing for an empty run.

### Signal::Peak

Finds the peaks of a signal while its samples come in.

- `type Rule: record { least: i16, fall: u16, distance: u32 }`: A peak is at least as high as least, and the signal falls by fall behind it before it rises by fall again.
- `type Peak: record { height: i16, age: u32 }`: A peak that is certain.
- `type Finder: record { best: i16, age: u32, since_peak: u32, is_rising: bool }`: best is the greatest sample since the last valley, or the least one since the last peak.
- `nothing_yet: Finder`: Where a finder begins, before the first sample.
- `step(change finder: Finder, rule: Rule, sample: i16) = Maybe<Peak>`: Takes the next sample.

### Signal::Period

Measures how long a signal takes for one turn, between two samples as well, by its zero crossings.

- `type Steps: u32`: A time in steps of 1/256 of the time between two samples.
- `type Limits: record { low: i16, middle: i16 }`: The signal has to go below low before it can rise through middle again.
- `type Meter: record { last: i16, age: Steps, is_ready: bool, has_begun: bool }`: age is the time since the signal has gone through the middle.
- `at_rest: Meter`: Where a meter begins, before the first sample.
- `step(change meter: Meter, limits: Limits, sample: i16) = Maybe<Steps>`: Takes one sample, and gives the time of a turn when one has ended.
- `find_frequency(turn: Steps, rate: u32) = u32`: How often a turn of this time fits into a second, in steps of 1/1000.

### Signal::Scale

Turns the steps of a converter into a unit, by two points or a table (calibration, interpolation).

- `type Raw: i32 ? -8_388_608..8_388_607`: The steps of a converter with up to 24 bits.
- `type Value: i32 ? -1_073_741_824..1_073_741_823`: What a reading means, in the unit that the points of the scale use.
- `type Point: record { raw: Raw, value: Value }`: A reading and the value that belongs to it.
- `find_on_line(first: Point, second: Point, raw: Raw) = Value`: The value on the straight line through both points, also outside of them, to the nearest whole number.
- `find_in_table(points: [Point; ..256], raw: Raw) = Maybe<Value>`: The value between the two points of a table around raw.

### Signal::Spectrum

All frequencies of a run of samples at once, by a fast Fourier transform (FFT) in whole numbers.

- `type Pair: record { across: i32, up: i32 }`: The sums of the samples times the cosine and the sine of one frequency.
- `is_size(size: usize) = bool`: Says whether a spectrum can have so many samples: a power of two from 4 to 4096.
- `lay(change pairs: [Pair; size], samples: [i16; size]) = none ? is_size(size)`: Lays the samples into a list of pairs.
- `soften(change pairs: [Pair; size]) = none ? is_size(size)`: Lets the run begin and end softly, so a tone between two places stays near them (Hann window).
- `transform(change pairs: [Pair; size]) = none ? is_size(size)`: Turns the samples into frequencies in the same memory.
- `find_height(pairs: [Pair; size], place: usize) = u32 ? is_size(size) and place < size`: How high the tone at one place is, in samples.

### Signal::Thinner

Makes fewer samples each second without false tones: a decimator with a CIC filter.

- `type Thinner<factor: u32>: record { sums: [u32; 3], last: [u32; 3], count: u32 }`: A comb of the third order (Hogenauer, 1981).
- `begin() = Thinner<factor> ? factor >= 2 and factor <= 32`: Gives a thinner that has seen no sample yet.
- `add(change thinner: Thinner<factor>, sample: i16) = Maybe<i16>`: Takes one sample, and gives one for each factor of them.

### Signal::Tone

How strong one frequency is and where in its turn it stands, as by a Goertzel filter.

- `type Tone: record { phase: Turn::Turn32, across: i64, up: i64, count: Count }`: phase is the place in the turn of the tone, which goes on by one pitch with each sample.
- `silence: Tone`: Where a tone begins, before the first sample.
- `add(change tone: Tone, pitch: Turn::Turn32, sample: i16) = none`: Takes one sample.
- `find_height(tone: Tone) = u16`: The height of the tone.
- `find_angle(tone: Tone) = Maybe<Turn::Turn32>`: How far the tone is ahead of a cosine that began with the first sample, and Nothing for silence.

### Signal::Weights

Works out the weights of a FIR filter from a frequency, by a sinc in a Blackman window.

- `design_low_pass(pitch: Design::Pitch) = [FIR::Weight; size]`: Lets all below the pitch pass, and a level as it is.
- `design_high_pass(pitch: Design::Pitch) = [FIR::Weight; size] ? size % 2 == 1`: Lets all above the pitch pass, and takes a level away.

## Encodings and Modbus

### Encoding::Base64

Writes each three bytes as four letters of 64, and reads them back (RFC 4648).

- `type Style: choice -> u8 { Plain, Address }`: Plain ends with = signs and uses + and /.
- `count_letters(count: usize, style: Style) = usize`: How many letters this many bytes take.
- `write(change line: Bounded<u8, room>, bytes: [u8; ..32_768], style: Style) = bool`: Adds the letters for some bytes.
- `read(change bytes: Bounded<u8, room>, text: [u8; ..65_536]) = bool`: Adds the bytes that a text stands for.

### Encoding::CBOR

Writes and reads values in a short form that names their kinds (CBOR, RFC 8949).

- `type Writer<room: usize>: record { bytes: Bounded<u8, room>, is_full: bool }`: is_full says that an item had no room, and then nothing is written any more.
- `type Span: record { first: usize, count: usize }`: Where the bytes of a text or of a run of bytes stand.
- `type Item: choice -> u8 { Number: i64, Bytes: Span, Text: Span, List: u32, Map: u32, Tag: u64, Truth: bool, Null, Float: f64, Other, OpenList, OpenMap, OpenBytes, OpenText, Close, End, Damaged }`: Items follow a List, a Map with twice its count, and a Tag.
- `make_empty() = Writer<room>`: Gives a writer that holds nothing.
- `write_number(change writer: Writer<room>, value: i64) = none`: Writes a whole number, which takes 1 to 9 bytes.
- `write_bytes(change writer: Writer<room>, bytes: [u8; ..65_535]) = none`: Writes a run of up to 65,535 bytes.
- `write_text(change writer: Writer<room>, text: [u8; ..65_535]) = none`: The text has to be UTF-8.
- `begin_list(change writer: Writer<room>, count: u32) = none`: Begins a list.
- `begin_map(change writer: Writer<room>, count: u32) = none`: Begins a map.
- `open_list(change writer: Writer<room>) = none`: Begins a list whose items are not counted yet.
- `open_map(change writer: Writer<room>) = none`: Begins a map whose pairs are not counted yet.
- `close_open(change writer: Writer<room>) = none`: Ends a list or a map that was begun without its size.
- `write_tag(change writer: Writer<room>, tag: u64) = none`: Says what the next item means, such as 1 for a time in seconds since 1970.
- `write_truth(change writer: Writer<room>, value: bool) = none`: Writes true or false, which takes one byte.
- `write_null(change writer: Writer<room>) = none`: Writes that there is no value, which takes one byte.
- `write_float(change writer: Writer<room>, value: f32) = none`: Writes an f32, which takes 5 bytes.
- `read(bytes: [u8; ..65_535], change place: usize) = Item`: Reads the item at place and moves place behind it, or into it for a list, a map and a tag.
- `skip(bytes: [u8; ..65_535], change place: usize) = bool`: Moves place behind the item there, with all that is inside of it.

### Encoding::COBS

Takes the zeros out of a message, so a zero can end it on a line (Cheshire and Baker, 1999).

- `find_most(count: usize) = usize`: The longest that a message of this many bytes becomes, without the zero behind it.
- `write(change line: Bounded<u8, room>, message: [u8; ..32_768]) = bool`: Adds the message without its zeros, and no zero behind it.
- `read(change message: Bounded<u8, room>, line: [u8; ..65_535]) = bool`: Adds the message that a line without its last zero stands for.

### Encoding::Hexadecimal

Writes bytes as pairs of the digits 0 to 9 and a to f, and reads them back (RFC 4648).

- `write(change line: Bounded<u8, room>, bytes: [u8; ..32_768]) = bool`: Adds two digits for each byte.
- `read(change bytes: Bounded<u8, room>, text: [u8; ..65_536]) = bool`: Adds the bytes that a text stands for, in small or large letters.

### Encoding::Protobuf

Writes and reads the messages of Protocol Buffers, whose fields have numbers in place of names.

- `type Field: u32 ? 1..536_870_911`: The number that a field has in the description of its message.
- `type Writer<room: usize>: record { bytes: Bounded<u8, room>, is_full: bool }`: is_full says that a field had no room, and then nothing is written any more.
- `type Span: record { first: usize, count: usize }`: The part of a message that is still to be read.
- `type Value: choice -> u8 { Number: u64, Run: Span, Fixed32: u32, Fixed64: u64, End, Damaged }`: A number of a bool, an enum and every kind of int comes as Number.
- `type Item: record { field: u32, value: Value }`: field is 0 at the end and in a damaged message.
- `make_empty() = Writer<room>`: Gives a writer that holds nothing.
- `write_number(change writer: Writer<room>, field: Field, value: u64) = none`: Writes an int32, int64, uint32, uint64, bool or enum.
- `write_signed(change writer: Writer<room>, field: Field, value: i64) = none`: Writes an sint32 or sint64, which takes few bytes for small values below 0.
- `read_signed(number: u64) = i64`: Gives the value of an sint32 or sint64 from its Number.
- `write_fixed_32(change writer: Writer<room>, field: Field, value: u32) = none`: Writes a fixed32, or the bits of a float.
- `write_fixed_64(change writer: Writer<room>, field: Field, value: u64) = none`: Writes a fixed64, or the bits of a double.
- `write_bytes(change writer: Writer<room>, field: Field, bytes: [u8; ..65_535]) = none`: Writes bytes, or a string in UTF-8.
- `begin_message(change writer: Writer<room>, field: Field) = usize`: Begins a message inside of this one.
- `end_message(change writer: Writer<room>, first: usize) = none`: Ends a message inside another one and puts its size in front of it.
- `take_all(bytes: [u8; ..65_535]) = Span`: The whole of a message, to read from its beginning.
- `read(bytes: [u8; ..65_535], change span: Span) = Item`: Reads the next field and makes the span shorter by it.
- `copy_run(change list: Bounded<u8, room>, bytes: [u8; ..65_535], run: Span) = bool`: Puts the bytes of a Run into an empty list.

### Modbus::Asker

Asks the devices on a serial line one after the other, and asks again when nobody answers.

- `type Pace: record { patience: Time::Span, silence: Time::Span, rest: Time::Span, tries: u8 }`: patience, the timeout, has to be longer than the slowest answer, since a late one names no question.
- `type Stage: choice -> u8 { Idle, Waiting, Asked }`: Whether a question is under way: none, one that waits for a quiet line, or one that was sent.
- `type Asker: record { stage: Stage, address: Line::Address, question: Bounded<u8, 253>, answer: Bounded<u8, 253>, reader: Line::Reader, asked_at: Time::Moment, tries: u8, rests_since: Time::Moment, rest: Time::Span }`: The line rests from rests_since on, so late answers to the last question pass by.
- `type News: choice -> u8 { NoNews, Answered: Reply::Finding, Told, Silent }`: Answered: the answer is in asker.answer.
- `ask(change asker: Asker, address: Line::Address, question: [u8; ..253]) = bool`: Gives false while another question has no answer yet.
- `transmit(change asker: Asker, now: Time::Moment, change line: Bounded<u8, room>) = bool ? room >= Line::longest`: Adds the question to a line when it is due.
- `receive(change asker: Asker, byte: untrusted u8, now: Time::Moment) = none`: Takes a byte that came in on the line.
- `look(change asker: Asker, pace: Pace, now: Time::Moment) = News`: Says what has become of the question.

### Modbus::Bytes

Puts numbers into a message and takes them out, the high byte first.

- `longest: usize`: The longest message without what a line or a network puts around it.
- `put(change list: Bounded<u8, room>, byte: u8) = none`: Puts a byte behind a list, or drops it when the list is full.
- `put_word(change list: Bounded<u8, room>, word: u16) = none`: Puts a word of 16 bits behind a list, its high byte first.
- `read_byte(bytes: [u8; ..512], place: usize) = u8`: Gives 0 behind the end.
- `read_word(bytes: [u8; ..512], place: usize) = u16`: Reads the word of 16 bits that begins at a place, its high byte first.
- `count_bytes(count: u16) = u16`: Gives how many bytes so many switches take, 8 in each.
- `read_truth(bytes: [u8; ..512], first: usize, number: usize) = bool`: The lowest bit of the first byte stands for the first truth.
- `put_truths(change list: Bounded<u8, room>, truths: [bool; ..2000]) = none`: Puts switches behind a list, 8 in a byte, the first one in the lowest bit.

### Modbus::Device

A device that others read and set, as its answers to their questions.

- `type Device<truths: Size, numbers: Size>: record { switches: [bool; truths], inputs: [bool; truths], settings: [u16; numbers], readings: [u16; numbers] }`: Tables with truths places for truths and numbers places for numbers.
- `type Size: usize ? 1..65_536`: How many switches or registers a table has.
- `type News: choice -> u8 { Read, Set: Job::Range, Refused: Job::Refusal }`: What a question was.
- `answer(change device: Device<truths, numbers>, question: [u8; ..253], change answer: Bounded<u8, room>, may_set: (u16, u16) -> bool) = News ? room >= Bytes::longest`: Fills answer, which needs room for 253 bytes.

### Modbus::Job

What one device asks of another one (Modbus Application Protocol 1.1b3, 6).

- `type Table: choice -> u8 { Switches, Inputs, Settings, Readings }`: Switches (coils) and Settings (holding registers) can be set by others.
- `type Range: record { table: Table, first: u16, count: u16 }`: count places of a table, from first on.
- `type Refusal: choice -> u8 { UnknownJob, UnknownPlace, WrongValue, Failed, Busy, Other: u8 }`: Why a device refuses.
- `find_code(refusal: Refusal) = u8`: Gives the number that a refusal has on the wire.
- `find_refusal(code: u8) = Refusal`: Gives the refusal that a number on the wire stands for.
- `refused_bit: u8`: The bit in the number of a job that says that the device refuses it.
- `set_one_switch: u8`: The number of the job that sets one switch.
- `set_one_setting: u8`: The number of the job that writes one register.
- `set_switches: u8`: The number of the job that sets several switches.
- `set_settings: u8`: The number of the job that writes several registers.
- `find_reading_job(table: Table) = u8`: Gives the number of the job that reads a table.
- `find_table(job: u8) = Maybe<Table>`: Gives the table that a job reads, or Nothing for a job that reads none.
- `holds_truths(table: Table) = bool`: Says whether a table holds switches of one bit, where the others hold registers of 16 bits.
- `find_most_read(table: Table) = u16`: How many places fit into one answer.
- `most_switches_set: u16`: The most switches that one question can set.
- `most_settings_set: u16`: The most registers that one question can write.

### Modbus::Line

Messages on a serial line, each with the address of a device in front and a sum behind (Modbus RTU).

- `type Address: u8 ? 0..247`: The address of a device.
- `everybody: Address`: The address of a question that goes to every device, which none of them answers.
- `longest: usize`: The longest frame: an address, a message and a sum.
- `type Reader: record { bytes: Bounded<u8, 256>, heard_at: Time::Moment, is_long: bool }`: Zeroed memory is a reader that waits for its first frame.
- `make_empty() = Reader`: Gives a reader that has heard nothing yet.
- `clear(change reader: Reader) = none`: Forgets what has come so far.
- `type Frame: record { address: u8, message: Bounded<u8, 253> }`: What came in on the line: the address of a device, and the message for it or from it.
- `write(change line: Bounded<u8, room>, address: Address, message: [u8; ..253]) = bool`: Adds a frame to a line, and leaves it as it was when it has no room.
- `receive(change reader: Reader, byte: untrusted u8, now: Time::Moment) = none`: Takes a byte from the line.
- `take_frame(change reader: Reader, now: Time::Moment, silence: Time::Span) = Maybe<Frame>`: Gives the frame that has ended, since a pause of silence is the only mark between two.

### Modbus::Packet

Messages in a stream of TCP to port 502, each with its length in front (Modbus TCP).

- `port: u16`: The port of TCP where devices listen for Modbus.
- `longest: usize`: The longest packet: 7 bytes in front and a message.
- `type Reader: record { bytes: Bounded<u8, 260>, is_broken: bool, is_whole: bool }`: Collects the bytes of a stream.
- `type Packet: record { number: u16, unit: u8, message: Bounded<u8, 253> }`: number is the same in a question and its answer.
- `make_empty() = Reader`: Gives a reader that has heard nothing yet.
- `clear(change reader: Reader) = none`: Forgets what came in, so that the next message can begin.
- `write(change list: Bounded<u8, room>, number: u16, unit: u8, message: [u8; ..253]) = bool`: Adds a packet to a list, and leaves it as it was when it has no room.
- `receive(change reader: Reader, byte: untrusted u8) = Maybe<Packet>`: Takes a byte, and gives the packet that it ends.

### Modbus::Question

Writes the questions to a device, without what a line or a network puts around them.

- `read(range: Job::Range) = Maybe<Bounded<u8, 253>>`: Gives Nothing when no place or more than Job::find_most_read places are asked for.
- `set_setting(place: u16, value: u16) = Bounded<u8, 253>`: Gives the question that writes value into one register of a device.
- `set_switches(first: u16, values: [bool; ..2000]) = Maybe<Bounded<u8, 253>>`: Gives Nothing for no value, and for more than one message carries.
- `set_settings(first: u16, values: [u16; ..200]) = Maybe<Bounded<u8, 253>>`: Gives Nothing for no value, and for more than one message carries.

### Modbus::Reply

Reads what a device has answered.

- `type Finding: choice -> u8 { Fits, Refused: Job::Refusal, Wrong }`: Fits: the device has done what the question asks.
- `look_at(question: [u8; ..253], answer: [u8; ..253]) = Finding`: Compares an answer with its question: whether it fits, what is wrong with it, or why the device refused.
- `read_number(answer: [u8; ..253], place: usize) = u16`: A number of an answer that fits, counted from 0.

## Patterns in text

### Pattern

Tells whether text has a form such as "-?[0-9]+", by a table that the build makes. A pattern holds
letters, . for any byte but a line feed, sets such as [a-z_] and [^0-9], groups in ( ), | between
two choices, and *, + and ? behind a letter, a set or a group. A backslash makes a sign a plain
letter, \d is a digit, \w a letter, a digit or _, and \s a space. ^, $, { and } have no meaning, and
a pattern with them is refused, since a pattern always stands for the whole text.

- `type Size: usize ? 1..8128`: How many cells a machine has, which decide how long its pattern can be.
- `type State: u8`: What a text has reached in a table.
- `type Table<cells: Size>: record { groups: [u8; 129], width: u8, first: State, next: [State; cells] }`: groups has the group of each letter, and that of all bytes above 127.
- `type Part: record { first: usize, count: usize }`: A part of a text: count bytes from the place first on.
- `lost: State`: The state from which no text can fit any more.
- `make(pattern: [u8; ..256]) = Table<cells> ? is_pattern(pattern) and has_room(pattern, cells)`: Makes the table of a pattern.
- `is_pattern(pattern: [u8; ..256]) = bool`: Says whether a text is a pattern that can be read.
- `find_fault(pattern: [u8; ..256]) = usize`: Gives the number of the first letter that is wrong in a pattern, or 0 for a right one.
- `has_room(pattern: [u8; ..256], cells: usize) = bool`: Says whether a machine with so many cells has room for a pattern.
- `count_cells(pattern: [u8; ..256]) = usize`: Gives 65,535 for a pattern with too many states.
- `follow(table: Table<cells>, state: State, byte: u8) = State`: Gives the state behind one more byte.
- `is_fitting(state: State) = bool`: Tells whether the bytes so far have the form of the pattern.
- `fits(table: Table<cells>, text: [u8; ..65_535]) = bool`: Tells whether a whole text has the form of the pattern.
- `measure(table: Table<cells>, text: [u8; ..65_535]) = Maybe<usize>`: Gives the length of the longest beginning of a text that has the form of the pattern.
- `find(table: Table<cells>, text: [u8; ..65_535]) = Maybe<Part>`: Finds the first part of a text that has the form, and the longest one from there.
- `copy_part(text: [u8; ..count], part: Part) = Bounded<u8, count>`: Gives the bytes of a part that find has found.

### Pattern::Draft

Turns the places of a pattern into states, and puts states together that lead to the same.

- `type State: u8 ? 0..127`: The number of a state.
- `type Group: u8 ? 0..63`: The number of a group of letters that a pattern treats the same way.
- `type Draft: record { groups: [Group; 129], width: usize, next: [[State; 64]; 128], ends: [bool; 128], count: usize, first: State, is_whole: bool }`: Letters of one group are never told apart.
- `make(plan: Plan::Plan) = Draft`: is_whole is false when the pattern needs more than 127 states or 64 groups of letters.

### Pattern::Items

Reads a pattern item by item.

- `type Item: choice -> u8 { Opens, Closes, Divides, MayMiss, MayRepeat, MayDoBoth, Takes: Letters::Letters, Wrong }`: A piece of a pattern: a bracket, a bar, a sign for repeating, or a set of letters to take.
- `read(pattern: [u8; ..256], change place: usize) = Item`: Reads the item at a place, and moves the place behind it.

### Pattern::Letters

Sets of letters: one bit for each of the first 128, and one for all others together.

- `type Letters: record { low: u64, high: u64, others: bool }`: A set of letters.
- `type Letter: u8 ? 0..128`: A letter below 128, or 128 for any other byte.
- `none_of_them: Letters`: The set without a letter.
- `digits: Letters`: The digits 0 to 9.
- `word_letters: Letters`: The letters of a word: a to z, A to Z, 0 to 9 and the underscore.
- `spaces: Letters`: A space, a tab and the bytes 0x0A to 0x0D, which end lines and pages.
- `any_letter: Letters`: Every byte but the line feed.
- `make_range(first: u8, last: u8) = Letters`: Gives the set from one letter to another, both included.
- `join(one: Letters, other: Letters) = Letters`: Gives the letters that are in one set or in the other.
- `turn(letters: Letters) = Letters`: Gives all letters that are not in the set.
- `holds(letters: Letters, letter: Letter) = bool`: Says whether a letter is in the set.

### Pattern::Merging

Puts states and groups of letters together that no text can tell apart (Moore, 1956).

- `merge(draft: Draft::Draft) = Draft::Draft`: Gives a machine that does the same with as few states as it needs.

### Pattern::Plan

Turns a pattern into places, one for each letter or set, that follow each other (Glushkov, 1961).

- `type Place: u8 ? 0..63`: A place in a pattern where a letter can be taken.
- `type Plan: record { letters: [Letters::Letters; 63], follow: [u64; 64], count: Place, ends: u64, fault: usize }`: Place 63 stands before the first letter.
- `make(pattern: [u8; ..256]) = Plan`: Reads a whole pattern.

## Satellite receivers

### NMEA

Reads the sentences of satellite receivers and of instruments on boats (NMEA 0183).

- `longest: usize`: The most letters between $ and *.
- `type Receiver: record { text: Bounded<u8, 120>, stage: Stage, sum: u8, told_sum: u8 }`: text holds the newest sentence without its $ and its sum, until the next one begins.
- `type News: choice -> u8 { NoNews, Located: Position::Position, Moved: Track::Track, Other, Damaged }`: Other stands for a whole sentence of another kind, whose fields NMEA::Fields reads.
- `make_empty() = Receiver`: Gives a receiver that has heard nothing yet.
- `receive(change receiver: Receiver, byte: untrusted u8) = News`: Takes one byte from the line.
- `write(change line: Bounded<u8, room>, text: [u8; ..120]) = bool`: Adds a sentence to a line, with its $, its sum and the end of the line.

### NMEA::Clock

The time of day and the date in a sentence, which are UTC.

- `type TimeOfDay: u32 ? 0..86_399_999`: Milliseconds since midnight.
- `read_time(text: [u8; ..120], number: u8) = Maybe<TimeOfDay>`: Reads a time such as 123519.25.
- `read_date(text: [u8; ..120], number: u8) = Maybe<Date::Seconds>`: Reads a date such as 230394, the day first.

### NMEA::Fields

The fields of a sentence, which stand between commas. Field 0 is the name of the sentence.

- `type Span: record { first: usize, end: usize }`: Where a field stands in its sentence.
- `type Number: choice -> u8 { Empty, Whole: i64, Wrong }`: Empty is a field that holds nothing, or that the sentence does not have.
- `type Places: u8 ? 0..9`: A count of digits behind the point.
- `find(text: [u8; ..120], number: u8) = Span`: Finds the field with a number, which counts from 0.
- `is_kind(text: [u8; ..120], kind: [u8; ..3]) = bool`: Tells whether a sentence is of a kind such as "GGA", from any system of satellites.
- `read_single(text: [u8; ..120], number: u8) = u8`: Gives the single letter of a field, or 0 when it holds none or several.
- `is_wrong(number: Number) = bool`: Says whether a field held something that is no number.
- `find_count(number: Number) = Maybe<u32>`: Gives a number that can't be below 0, or Nothing for a field that holds none.
- `count_or_zero(number: Number) = u32`: Gives a whole number, or 0 when the field held none.
- `read_number(text: [u8; ..120], number: u8, places: Places) = Number`: Reads a decimal number as a whole one with this many places behind the point: 4500 for "4.5" with 3 places.

### NMEA::Place

Places on the earth. A sentence writes 48 degrees and 7.038 minutes north as 4807.038,N.

- `type Latitude: i32 ? -900_000_000..900_000_000`: In ten millionths of a degree, which is about a centimetre: 481_173_000 for 48.1173 degrees north.
- `type Longitude: i32 ? -1_800_000_000..1_800_000_000`: In ten millionths of a degree.
- `type Place: record { latitude: Latitude, longitude: Longitude }`: A place on the earth.
- `type Reading: choice -> u8 { Empty, Known: Place, Wrong }`: What the fields of a place held: nothing, a place, or something wrong.
- `read(text: [u8; ..120], number: u8) = Reading`: Reads four fields: a latitude, N or S, a longitude, and E or W.

### NMEA::Position

The sentence GGA: where the receiver is, and how good that is.

- `type Quality: choice -> u8 { Unknown, Measured, Corrected, Military, Precise, AlmostPrecise, Guessed, Typed, Simulated }`: How a place was found.
- `type Position: record { time: Maybe<Clock::TimeOfDay>, place: Maybe<Place::Place>, quality: Quality, satellites: u8, dilution: Maybe<u32>, height: Maybe<i32> }`: place is Nothing while the receiver does not know it.
- `is_measured(position: Position) = bool`: Tells whether satellites have measured the place now.
- `read(text: [u8; ..120]) = Maybe<Position>`: Gives Nothing when a field can't be read.

### NMEA::Track

The sentence RMC: where the receiver is, when that was, and where it goes how fast.

- `type Track: record { midnight: Maybe<Date::Seconds>, time: Maybe<Clock::TimeOfDay>, place: Maybe<Place::Place>, speed: Maybe<u32>, course: Maybe<u32>, is_measured: bool }`: speed is in millimetres a second, and course in hundredths of a degree from north by east.
- `read(text: [u8; ..120]) = Maybe<Track>`: Gives Nothing when a field can't be read.
- `find_seconds(track: Track) = Maybe<Date::Seconds>`: Gives the seconds since 1970 when the sentence holds a date and a time.

## Numbers

### Math::Bits

Counts, turns and mirrors the bits of a whole number. Every function takes the same time for every
value and holds no branch and no table. Where Processor has an instruction for the work, it is used.

- `ones_8(value: u8) = u8`: How many bits of the value are 1, from 0 to 8.
- `ones_16(value: u16) = u16`: How many bits of the value are 1, from 0 to 16.
- `ones_32(value: u32) = u32`: How many bits of the value are 1, from 0 to 32.
- `ones_64(value: u64) = u32`: How many bits of the value are 1, from 0 to 64.
- `leading_zeros_8(value: u8) = u8`: How many bits above the highest 1 are 0, from 0 to 8.
- `trailing_zeros_8(value: u8) = u8`: How many bits below the lowest 1 are 0, from 0 to 8.
- `leading_zeros_16(value: u16) = u16`: How many bits above the highest 1 are 0, from 0 to 16.
- `trailing_zeros_16(value: u16) = u16`: How many bits below the lowest 1 are 0, from 0 to 16.
- `leading_zeros_32(value: u32) = u32`: How many bits above the highest 1 are 0, from 0 to 32.
- `trailing_zeros_32(value: u32) = u32`: How many bits below the lowest 1 are 0, from 0 to 32.
- `leading_zeros_64(value: u64) = u32`: How many bits above the highest 1 are 0, from 0 to 64.
- `trailing_zeros_64(value: u64) = u32`: How many bits below the lowest 1 are 0, from 0 to 64.
- `reversed_8(value: u8) = u8`: The bits in the other order, so the lowest becomes the highest.
- `reversed_16(value: u16) = u16`: The bits in the other order, so the lowest becomes the highest.
- `reversed_32(value: u32) = u32`: The bits in the other order, so the lowest becomes the highest.
- `reversed_64(value: u64) = u64`: The bits in the other order, so the lowest becomes the highest.
- `rotated_left_8(value: u8, count: u32) = u8`: The bits moved left by count places.
- `rotated_right_8(value: u8, count: u32) = u8`: The bits moved right by count places.
- `rotated_left_16(value: u16, count: u32) = u16`: The bits moved left by count places.
- `rotated_right_16(value: u16, count: u32) = u16`: The bits moved right by count places.
- `rotated_left_32(value: u32, count: u32) = u32`: The bits moved left by count places.
- `rotated_right_32(value: u32, count: u32) = u32`: The bits moved right by count places.
- `rotated_left_64(value: u64, count: u32) = u64`: The bits moved left by count places.
- `rotated_right_64(value: u64, count: u32) = u64`: The bits moved right by count places.

### Math::Divisor

Division by a number that is known late and used often, as one multiplication and two shifts, by the
method of Granlund and Montgomery.

- `type Divisor32: record { divisor: u32, multiplier: u32, first: u32, second: u32 }`: A number prepared so that a division by it costs one multiplication.
- `type Divisor64: record { divisor: u64, multiplier: u64, first: u32, second: u32 }`: A number prepared so that a division by it costs one multiplication.
- `of_32(divisor: u32) = Divisor32 ? divisor > 0`: Prepares a divisor that is known late and used often.
- `of_64(divisor: u64) = Divisor64 ? divisor > 0`: Prepares a divisor that is known late and used often.
- `divide_32(value: u32, by: Divisor32) = u32`: value / by, rounded down.
- `divide_64(value: u64, by: Divisor64) = u64`: value / by, rounded down.
- `rest_32(value: u32, by: Divisor32) = u32`: What a division of value by a prepared divisor leaves.
- `rest_64(value: u64, by: Divisor64) = u64`: What a division of value by a prepared divisor leaves.

### Math::Exact

Numbers with a 128 bit fraction for the build, which computes the tables of the library with them. A
function runs at build time wherever its result is a value outside a function. A sum is exact. A
product, a quotient by a small number and a shift are at most 2^-128 off.

- `type Number: record { whole: u64, high: u64, low: u64, negative: bool }`: whole + high / 2^64 + low / 2^128, with a sign.
- `ratio(top: i64, bottom: u32) = Number ? bottom > 0`: top / bottom.
- `from_bits(value: i64, bits: u32) = Number`: value / 2^bits.
- `with_sign(value: Number, negative: bool) = Number`: The size of the value with the given sign.
- `multiply(left: Number, right: Number) = Number`: The product.
- `divide_by(value: Number, divisor: u32) = Number ? divisor > 0`: value / divisor.
- `shifted_left(value: Number, count: u32) = Number`: value * 2^count.
- `shifted_right(value: Number, count: u32) = Number`: value / 2^count.
- `rounded(value: Number, bits: u32) = u64`: value * 2^bits, rounded to the nearest whole number, ties to even.

### Math::ExactFunctions

Functions on the 128 bit numbers of Math::Exact, by series. They are for the build, which makes the
tables of the library with them. Each states the largest error it can have.

- `pi: Exact::Number`: The error is below 2^-122.
- `logarithm_of_two: Exact::Number`: The natural logarithm of 2.
- `type Split: record { size: Exact::Number, power: i64 }`: A number split into size * 2^power, with size from 1/2 up to 1.
- `scaled(value: Exact::Number, power: i64) = Exact::Number`: value * 2^power.
- `divide(top: Exact::Number, bottom: Exact::Number) = Exact::Number`: top / bottom, where bottom is not 0.
- `square_root(value: Exact::Number) = Exact::Number`: The square root of a value that is not below 0.
- `arc_tangent(value: Exact::Number) = Exact::Number`: The error is below 2^-120.
- `logarithm(value: Exact::Number) = Exact::Number`: The natural logarithm of a value above 0.
- `logarithm_two(value: Exact::Number) = Exact::Number`: The logarithm to base 2 of a value above 0.
- `exponential_two(value: Exact::Number) = Exact::Number`: 2^value for a value up to 32.
- `exponential(value: Exact::Number) = Exact::Number`: e^value for a value up to 32.
- `sine_of_turn(turn: Exact::Number) = Exact::Number`: The sine of an angle in turns.
- `cosine_of_turn(turn: Exact::Number) = Exact::Number`: The cosine of an angle in turns.
- `sine(angle: Exact::Number) = Exact::Number`: The sine of an angle in radians from -32 to 32.
- `cosine(angle: Exact::Number) = Exact::Number`: The cosine of an angle in radians from -32 to 32.

### Math::Fixed32

Functions on fixed32. Every result is the fixed32 nearest to the true one, and a result outside the
type becomes its closest end.

- `square_root(value: fixed32) = fixed32 ? value >= 0.0`: The square root.
- `inverse_square_root(value: fixed32) = fixed32 ? value > 0.0`: 1 / square root of a value.
- `reciprocal(value: fixed32) = fixed32 ? value > 0.0 or value < 0.0`: 1 / value.
- `divide(top: fixed32, bottom: fixed32) = fixed32 ? bottom > 0.0 or bottom < 0.0`: top / bottom, ties to even.
- `length_of(first: fixed32, second: fixed32) = fixed32`: The length of the pair (first, second), which is the square root of the sum of their squares.
- `multiply_add(total: fixed32, first: fixed32, second: fixed32) = fixed32`: total + first * second, rounded once, ties to even.
- `logarithm_two(value: fixed32) = fixed32 ? value > 0.0`: The logarithm to base 2.
- `logarithm(value: fixed32) = fixed32 ? value > 0.0`: The natural logarithm.
- `sine(angle: Turn::Turn32) = fixed32`: The sine of an angle.
- `cosine(angle: Turn::Turn32) = fixed32`: The cosine of an angle.
- `sine_and_cosine(angle: Turn::Turn32) = (fixed32, fixed32)`: The sine and the cosine of an angle.
- `angle_of(up: fixed32, across: fixed32) = Maybe<Turn::Turn32>`: The angle from the direction (1, 0) to the direction (across, up), nearest in steps of 2^-32 of a turn, and Nothing for the pair (0, 0).
- `exponential_two(value: fixed32) = fixed32`: 2 to the power of a value.
- `exponential(value: fixed32) = fixed32`: e to the power of a value.
- `tangent(angle: Turn::Turn32) = fixed32`: The tangent of an angle.

### Math::Float32

Functions on f32. Each gives the f32 nearest to the true result, ties to even, with the same bits on
every chip. The rule of a function says which inputs it takes, and the build proves it at each call.

- `type Ratio: f32 ? -1.0..1.0`: A number from -1 to 1, such as a sine.
- `type QuarterTurn: f32 ? -1.5707964..1.5707964`: An angle in radians from -pi / 2 to pi / 2, both rounded to the nearest f32.
- `type Radians: f32 ? -3.1415927..3.1415927`: An angle in radians from -pi to pi, both rounded to the nearest f32.
- `type HalfTurn: f32 ? 0.0..3.1415927`: An angle in radians from 0 to pi, rounded to the nearest f32.
- `exponential(value: f32) = f32 ? value <= 88.72283`: Gives e^value.
- `exponential_two(value: f32) = f32 ? value < 128.0`: Gives 2^value.
- `exponential_ten(value: f32) = f32 ? value <= 38.531837`: Gives 10^value.
- `exponential_less_one(value: f32) = f32 ? value <= 88.72283`: Gives e^value - 1, with full precision near 0.
- `exponential_two_less_one(value: f32) = f32 ? value < 128.0`: Gives 2^value - 1, with full precision near 0.
- `exponential_ten_less_one(value: f32) = f32 ? value <= 38.531837`: Gives 10^value - 1, with full precision near 0.
- `hyperbolic_sine(value: f32) = f32 ? value >= -89.415985 and value <= 89.415985`: Gives (e^value - e^-value) / 2.
- `hyperbolic_cosine(value: f32) = f32 ? value >= -89.415985 and value <= 89.415985`: Gives (e^value + e^-value) / 2.
- `hyperbolic_tangent(value: f32) = f32 ! -1.0..1.0`: Gives the quotient of the hyperbolic sine and cosine.
- `logarithm(value: f32) = f32 ? value > 0.0`: Gives ln value.
- `logarithm_two(value: f32) = f32 ? value > 0.0`: Gives the logarithm of value to base 2.
- `logarithm_ten(value: f32) = f32 ? value > 0.0`: Gives the logarithm of value to base 10.
- `logarithm_plus_one(value: f32) = f32 ? value > -1.0`: Gives ln(1 + value), with full precision near 0.
- `power(base: f32, exponent: f32) = f32 ? base > 0.0 or (base >= 0.0 and exponent >= 0.0)`: Gives base^exponent, 1 for 0^0, and the largest f32 for a result past it, as clamp does.
- `power_whole(base: f32, exponent: i32) = f32 ? base != 0.0 or exponent >= 0`: Gives base^exponent for a base of either sign, and the largest f32 with its sign for a result past it.
- `sine(value: f32) = f32 ! -1.0..1.0`: Gives the sine of an angle in radians.
- `cosine(value: f32) = f32 ! -1.0..1.0`: Gives the cosine of an angle in radians.
- `tangent(value: f32) = f32`: Gives the tangent of an angle in radians.
- `sine_of_half_turns(value: f32) = f32 ! -1.0..1.0`: Gives the sine of pi * value, so 1 is half a turn.
- `cosine_of_half_turns(value: f32) = f32 ! -1.0..1.0`: Gives the cosine of pi * value, so 1 is half a turn.
- `arc_sine(value: f32) = f32 ? value >= -1.0 and value <= 1.0 ! -1.5707964..1.5707964`: Gives the angle in radians whose sine is value.
- `arc_cosine(value: f32) = f32 ? value >= -1.0 and value <= 1.0 ! 0.0..3.1415927`: Gives the angle in radians whose cosine is value.
- `arc_tangent(value: f32) = f32 ! -1.5707964..1.5707964`: Gives the angle in radians whose tangent is value.
- `angle_of(up: f32, across: f32) = Maybe<Radians>`: Gives the angle in radians from the direction (1, 0) to the direction (across, up), and Nothing for the pair (0, 0).
- `square_root(value: f32) = f32 ? value >= 0.0`: Gives the square root of value.
- `inverse_square_root(value: f32) = f32 ? value > 0.0`: Gives 1 / sqrt(value).
- `cube_root(value: f32) = f32`: Gives the cube root of value, with the sign of value.
- `length(across: Side, up: Side) = f32`: Gives sqrt(across * across + up * up), with no loss when a square alone would be too large or too small.
- `type Side: f32 ? -2.4061594e38..2.4061594e38`: One side of a right triangle whose longest side fits in an f32.

### Math::Float64

Functions on f64. Each gives the f64 nearest to the true result, ties to even, with the same bits on
every chip. The rule of a function says which inputs it takes, and the build proves it at each call.

- `type Ratio: f64 ? -1.0..1.0`: A number from -1 to 1, such as a sine.
- `square_root(value: f64) = f64 ? value >= 0.0`: Gives the square root of value.
- `inverse_square_root(value: f64) = f64 ? value > 0.0`: Gives 1 / sqrt(value).
- `cube_root(value: f64) = f64`: Gives the cube root of value, with the sign of value.
- `exponential(value: f64) = f64 ? value <= 709.782712893383973`: Gives e^value.
- `exponential_two(value: f64) = f64 ? value < 1024.0`: Gives 2^value.
- `exponential_ten(value: f64) = f64 ? value <= 308.254715559916718`: Gives 10^value.
- `logarithm(value: f64) = f64 ? value > 0.0`: Gives ln value.
- `logarithm_two(value: f64) = f64 ? value > 0.0`: Gives the logarithm of value to base 2.
- `logarithm_ten(value: f64) = f64 ? value > 0.0`: Gives the logarithm of value to base 10.
- `logarithm_plus_one(value: f64) = f64 ? value > -1.0`: Gives ln(1 + value), also where 1 + value would lose the last bits of value.
- `power(base: f64, exponent: f64) = f64 ? base > 0.0 or (base >= 0.0 and exponent >= 0.0)`: Gives base^exponent, 1 for 0^0, and the largest f64 for a result past it, as clamp does.
- `power_whole(base: f64, exponent: i32) = f64 ? base != 0.0 or exponent >= 0`: Gives base^exponent for a base of either sign, and the largest f64 with its sign for a result past it.
- `sine(value: f64) = f64 ! -1.0..1.0`: Gives the sine of an angle in radians.
- `cosine(value: f64) = f64 ! -1.0..1.0`: Gives the cosine of an angle in radians.
- `tangent(value: f64) = f64`: Gives the tangent of an angle in radians.
- `sine_of_half_turns(value: f64) = f64 ! -1.0..1.0`: Gives the sine of pi * value, so 1 is half a turn.
- `cosine_of_half_turns(value: f64) = f64 ! -1.0..1.0`: Gives the cosine of pi * value, so 1 is half a turn.

### Math::Fraction16

Functions on fraction16 for every chip, with products of at most 32 bits. Every result is the
fraction16 nearest to the true one, and a result of 1 or more becomes the largest fraction16.

- `sine(angle: Turn::Turn16) = fraction16`: The sine of an angle.
- `cosine(angle: Turn::Turn16) = fraction16`: The cosine of an angle.
- `sine_and_cosine(angle: Turn::Turn16) = (fraction16, fraction16)`: The sine and the cosine of an angle.
- `exponential_two(value: fraction16) = fraction16 ? value <= 0.0`: 2 to the power of a value from -1 to 0.
- `logarithm_two(value: fraction16) = fixed32 ? value > 0.0`: The logarithm to base 2, from -15 up to 0, as the nearest fixed32.
- `square_root(value: fraction16) = fraction16 ? value >= 0.0`: The square root.
- `type Scaled16: record { part: fraction16, power: u32 }`: part * 2^power, with a part from 0.5 up to 1.
- `inverse_square_root(value: fraction16) = Scaled16 ? value > 0.0`: 1 / square root of a value.
- `angle_of(up: fraction16, across: fraction16) = Maybe<Turn::Turn16>`: The angle from the direction (1, 0) to the direction (across, up), nearest in steps of 1/65,536 of a turn, and Nothing for the pair (0, 0).
- `length_of(first: fraction16, second: fraction16) = fraction16`: The length of the pair (first, second), which is the square root of the sum of their squares.
- `multiply_add(total: fraction16, first: fraction16, second: fraction16) = fraction16`: total + first * second, rounded once, ties to even, and kept inside fraction16.

### Math::Fraction32

Functions on fraction32. Every result is the fraction32 nearest to the true one, and a result of 1
or more becomes the largest fraction32.

- `square_root(value: fraction32) = fraction32 ? value >= 0.0`: The square root.
- `type Scaled32: record { part: fraction32, power: u32 }`: part * 2^power, with a part from 0.5 up to 1.
- `inverse_square_root(value: fraction32) = Scaled32 ? value > 0.0`: 1 / square root of a value.
- `length_of(first: fraction32, second: fraction32) = fraction32`: The length of the pair (first, second), which is the square root of the sum of their squares.
- `multiply_add(total: fraction32, first: fraction32, second: fraction32) = fraction32`: total + first * second, rounded once, ties to even.
- `logarithm_two(value: fraction32) = fixed32 ? value > 0.0`: The logarithm to base 2, from -31 up to 0, as the nearest fixed32.
- `sine(angle: Turn::Turn32) = fraction32`: The sine of an angle.
- `cosine(angle: Turn::Turn32) = fraction32`: The cosine of an angle.
- `sine_and_cosine(angle: Turn::Turn32) = (fraction32, fraction32)`: The sine and the cosine of an angle.
- `angle_of(up: fraction32, across: fraction32) = Maybe<Turn::Turn32>`: The angle from the direction (1, 0) to the direction (across, up), nearest in steps of 2^-32 of a turn, and Nothing for the pair (0, 0).
- `exponential_two(value: fraction32) = fraction32 ? value <= 0.0`: 2 to the power of a value from -1 to 0.

### Math::Turn

Angles as parts of a turn. A sum or a difference of two angles with +% or -% wraps around the turn
by itself, so no angle ever needs a reduction.

- `type Turn16: u16`: An angle in steps of 1/65,536 of a turn.
- `type Turn32: u32`: An angle in steps of 2^-32 of a turn.
- `longer_16(angle: Turn16) = Turn32`: The same angle in finer steps.
- `shorter_32(angle: Turn32) = Turn16`: The nearest angle in coarser steps, ties to even.
- `from_degrees_32(degrees: fixed32) = Turn32`: The nearest angle to a number of degrees.
- `from_degrees_16(degrees: fixed32) = Turn16`: The nearest angle to a number of degrees, ties to even.
- `to_degrees_32(angle: Turn32) = fixed32`: The angle in degrees from -180 up to 180, rounded to the nearest fixed32, ties to even.
- `to_degrees_16(angle: Turn16) = fixed32`: The angle in degrees from -180 up to 180.
- `from_radians_32(radians: fixed32) = Turn32`: The nearest angle to a number of radians.
- `from_radians_16(radians: fixed32) = Turn16`: The nearest angle to a number of radians.
- `to_radians_32(angle: Turn32) = fixed32`: The angle in radians from -pi up to pi, rounded to the nearest fixed32.
- `to_radians_16(angle: Turn16) = fixed32`: The angle in radians from -pi up to pi, rounded to the nearest fixed32.

### Math::Whole

Exact functions on whole numbers: roots, the greatest common divisor, powers, and division with a
chosen rounding.

- `square_root_8(value: u8) = u8 ! result * result <= value`: The square root rounded down.
- `square_root_16(value: u16) = u8 ! result * result <= value`: The square root rounded down.
- `square_root_32(value: u32) = u16 ! result * result <= value`: The square root rounded down.
- `square_root_64(value: u64) = u32 ! result * result <= value`: The square root rounded down.
- `nearest_square_root_8(value: u8) = u8`: The whole number nearest to the square root.
- `nearest_square_root_16(value: u16) = u16`: The whole number nearest to the square root.
- `nearest_square_root_32(value: u32) = u32`: The whole number nearest to the square root.
- `nearest_square_root_64(value: u64) = u64`: The whole number nearest to the square root.
- `cube_root_32(value: u32) = u16`: The cube root rounded down.
- `cube_root_64(value: u64) = u32`: The cube root rounded down.
- `divide_up_32(value: u32, divisor: u32) = u32 ? divisor > 0`: The division rounded up.
- `divide_nearest_32(value: u32, divisor: u32) = u32 ? divisor > 0`: The division rounded to the nearest whole number, ties to the even one.
- `divide_up_64(value: u64, divisor: u64) = u64 ? divisor > 0`: The division rounded up.
- `divide_nearest_64(value: u64, divisor: u64) = u64 ? divisor > 0`: The division rounded to the nearest whole number, ties to the even one.
- `divide_down_signed_32(value: i32, divisor: i32) = i32 ? divisor > 0`: The division rounded down.
- `divide_up_signed_32(value: i32, divisor: i32) = i32 ? divisor > 0`: The division rounded up.
- `divide_nearest_signed_32(value: i32, divisor: i32) = i32 ? divisor > 0`: The division rounded to the nearest whole number, ties to the even one.
- `divide_down_signed_64(value: i64, divisor: i64) = i64 ? divisor > 0`: The division rounded down.
- `divide_up_signed_64(value: i64, divisor: i64) = i64 ? divisor > 0`: The division rounded up.
- `divide_nearest_signed_64(value: i64, divisor: i64) = i64 ? divisor > 0`: The division rounded to the nearest whole number, ties to the even one.
- `multiply_divide_32(first: u32, second: u32, divisor: u32) = u32 ? ((first * second) >> 32) < divisor`: first * second / divisor rounded down.
- `multiply_divide_64(first: u64, second: u64, divisor: u64) = u64 ? ((first * second) >> 64) < divisor`: first * second / divisor rounded down.
- `greatest_common_divisor_32(first: u32, second: u32) = u32`: The greatest number that divides both.
- `greatest_common_divisor_64(first: u64, second: u64) = u64`: The greatest number that divides both.
- `power_32(base: u32, exponent: u32) = Maybe<u32>`: The base multiplied by itself exponent times, or Nothing when that does not fit.
- `power_64(base: u64, exponent: u32) = Maybe<u64>`: The base multiplied by itself exponent times, or Nothing when that does not fit.

## Numbers and text

### Text::NumberText

Turns numbers into text and text into numbers. A number becomes the shortest decimal that reads back
as the same number, and a decimal is read as the number nearest to it, the even one at a tie. A
decimal text holds a sign or none, digits with a point among them, before them, behind them or none,
and a power of ten or none, as -12, 0.5, .5, 3. and 2.5e-7. Spaces and underscores are refused.

```
digits = NumberText::from_u64(1200)
count = length(digits)
Log::info("{count}")
```

- `from_u64(value: u64) = Bounded<u8, 20>`: Writes a whole number in base 10.
- `from_i64(value: i64) = Bounded<u8, 20>`: Writes a whole number in base 10, with a sign when it lies below 0.
- `type HexadecimalDigits: u32 ? 1..16`: A count of digits in base 16.
- `type BinaryDigits: u32 ? 1..64`: A count of digits in base 2.
- `hexadecimal(value: u64, least: HexadecimalDigits) = Bounded<u8, 16>`: Writes a whole number in base 16 with the letters A to F, and with zeros in front up to least digits.
- `binary(value: u64, least: BinaryDigits) = Bounded<u8, 64>`: Writes a whole number in base 2, with zeros in front up to least digits.
- `from_f32(value: f32) = Bounded<u8, 32>`: Writes an f32.
- `from_f64(value: f64) = Bounded<u8, 32>`: Writes an f64.
- `from_fixed32(value: fixed32) = Bounded<u8, 32>`: Writes a fixed32.
- `from_fraction16(value: fraction16) = Bounded<u8, 32>`: Writes a fraction16.
- `from_fraction32(value: fraction32) = Bounded<u8, 32>`: Writes a fraction32.
- `to_u64(text: [u8; ..count]) = Maybe<u64>`: Reads a whole number in base 10, of digits alone.
- `to_i64(text: [u8; ..count]) = Maybe<i64>`: Reads a whole number in base 10 with a sign or none.
- `to_hexadecimal(text: [u8; ..count]) = Maybe<u64>`: Reads a whole number in base 16, of digits and letters alone, large or small.
- `to_binary(text: [u8; ..count]) = Maybe<u64>`: Reads a whole number in base 2.
- `to_fixed32(text: [u8; ..count]) = Maybe<fixed32>`: Reads a fixed32.
- `to_fraction16(text: [u8; ..count]) = Maybe<fraction16>`: Reads a fraction16.
- `to_fraction32(text: [u8; ..count]) = Maybe<fraction32>`: Reads a fraction32.
- `to_f32(text: [u8; ..count]) = Maybe<f32>`: Reads an f32.
- `to_f64(text: [u8; ..count]) = Maybe<f64>`: Reads an f64.

## Random numbers

### Random::Carry

Random numbers for simulations on small chips, never for keys. The state is 8 bytes and a draw is
one product. The method is MWC64X/32 of Vigna, 2026, after Thomas. A stream holds 2^48 words, and
the 32,760 streams of one seed can't overlap.

- `type Stream: u16 ? 0..32_759`: The number of a stream.
- `type Generator: record { word: u32, carry: u32 }`: One stream of words and the place in it.
- `state_after(state: u64, draws: u64) = u64`: Gives the state that comes a number of draws after another.
- `start_at(state: u64) = Generator ? state > 0 and state < 0xFFF1_45F7_FFFF_FFFF`: Starts at a state that state_after gives, to go on from a number in a log.
- `start(seed: u64, stream: Stream) = Generator`: Places a stream at build time, so the chip holds only its 8 bytes.
- `start_late(seed: u64, stream: Stream) = Generator`: Places a stream for a seed that is known only at run time.
- `next(change generator: Generator) = Noise::Word`: Gives the next word of a stream.
- `fill(change generator: Generator, change list: [u32; ..0xFFFF_FFFF]) = none`: Fills a list with the next words of a stream.
- `word_at(seed: u64, stream: Stream, number: u64) = Noise::Word`: Gives one word of a stream by its number, as a log needs to repeat a draw.
- `close(take generator: Generator) = none`: Ends a stream.

### Random::Exponential

Exponential draws with the mean 1, in whole numbers and with a fixed cost. A draw is -ln(u) for an
even u of 64 bits, off by at most 2^-56 before the last rounding. The greatest draw is 44.4. The
functions that end in of take 64 bits from one step of a generator such as Random::Xoshiro.

- `single_of(noise: Noise::Long) = f32`: Gives a draw as an f32.
- `single(word: (usize) -> Noise::Word) = f32`: Gives a draw as an f32.
- `double_of(noise: Noise::Long) = f64`: Gives a draw as an f64.
- `double(word: (usize) -> Noise::Word) = f64`: Gives a draw as an f64.
- `fixed_of(noise: Noise::Long) = fixed32`: Gives a draw as a fixed32, rounded to the nearest 2^-16.
- `fixed(word: (usize) -> Noise::Word) = fixed32`: Gives a draw as a fixed32, rounded to the nearest 2^-16.

### Random::Keys

Random bytes for keys: ChaCha20 with fast key erasure, after Bernstein, 2017. Each block of 64 bytes
gives the next key and 32 bytes, and the old key is gone before any byte leaves, so a stolen state
opens nothing that came before. NIST does not approve this generator. A product that needs approval
takes Crypto::Random.

- `type Generator: record { key: secret [u8; 32] }`: A seeded generator.
- `advance(change key: secret [u8; 32], change part: secret [u8; 32]) = none`: Puts the next key in place of a key, and only then gives 32 bytes.
- `open() = Maybe<Generator>`: Opens a generator with 256 bits of noise from the operating system, or gives Nothing when it has none.
- `open_from(change source: Crypto::Random::Source) = Maybe<Generator>`: Opens a generator on a chip with 256 bits from a source that has passed its health tests, or gives Nothing when that source needs a new seed first.
- `renew(change generator: Generator) = bool`: Mixes 256 bits of new noise from the operating system into the state, in place.
- `renew_from(change generator: Generator, change source: Crypto::Random::Source) = bool`: Does the same on a chip, with 256 bits from a source that has passed its health tests.
- `fill(change generator: Generator, change bytes: secret [u8; ..1_073_741_824]) = none`: Fills a list with random bytes.
- `close(take generator: Generator) = none`: Erases a generator.

### Random::Noise

The words that the generators of this library give.

- `type Word: record { raw: u32 }`: 32 random bits.
- `type Long: record { raw: u64 }`: 64 random bits, from a generator that gives them in one step.
- `joined(first: Word, second: Word) = Long`: Joins two words, the first above the second.
- `leading_zeros(word: u32) = Zeros`: Counts the zero bits above the highest set bit, which is 32 for no set bit.

### Random::Normal

Normal draws with the mean 0 and the deviation 1, in whole numbers and with a fixed cost. The method
is of Box and Muller, 1958: four words give two draws, and the greatest size of a draw is 9.42.
Before the last rounding a draw is off by at most 2^-52, and by at most 2^-28 for the one pair in
512 that lies within 1/16 of 0. The functions that end in of take two steps of a generator with 64
bits, such as Random::Xoshiro.

- `type Pair: record { first: f32, second: f32 }`: Two draws that do not depend on each other.
- `type Pair64: record { first: f64, second: f64 }`: Two draws that do not depend on each other.
- `type FixedPair: record { first: fixed32, second: fixed32 }`: Two draws that do not depend on each other.
- `type Sizes: record { first: u64, second: u64, first_sign: u64, second_sign: u64 }`: Two draws in fixed point: their sizes in units of 2^-59, and all bits set for the ones below 0.
- `sizes(first: Noise::Long, second: Noise::Long) = Sizes`: Turns 128 random bits into two draws.
- `pair_of(first: Noise::Long, second: Noise::Long) = Pair`: Gives two draws as f32.
- `pair(word: (usize) -> Noise::Word) = Pair`: Gives two draws as f32.
- `pair_64_of(first: Noise::Long, second: Noise::Long) = Pair64`: Gives two draws as f64.
- `pair_64(word: (usize) -> Noise::Word) = Pair64`: Gives two draws as f64.
- `fixed_pair_of(first: Noise::Long, second: Noise::Long) = FixedPair`: Gives two draws as fixed32, rounded to the nearest 2^-16.
- `fixed_pair(word: (usize) -> Noise::Word) = FixedPair`: Gives two draws as fixed32, rounded to the nearest 2^-16.

### Random::Philox

Random numbers for simulations, never for keys. A value follows from its seed, its stream and its
number alone, so any value of a run can be computed again. The method is Philox4x32 with 10 rounds,
from Salmon, Moraes, Dror and Shaw, 2011.

- `type Generator: record { seed: u64, stream: u64, number: u64, held: [u32; 4] }`: One stream of values and the place in it.
- `block(counter: [u32; 4], key: [u32; 2]) = [u32; 4]`: Gives four words from a counter and a key.
- `block_at(seed: u64, stream: u64, place: u64) = [u32; 4]`: Gives the four words with the numbers 4 * place to 4 * place + 3 of a stream.
- `fill(change list: [u32; ..0xFFFF_FFFF], seed: u64, stream: u64, place: u64) = none`: Fills a list with the words of a stream from the first word of a block on.
- `word_at(seed: u64, stream: u64, number: u64) = Noise::Word`: Gives one word of a stream by its number.
- `start(seed: u64, stream: u64) = Generator`: Starts a stream at its first value.
- `next(change generator: Generator) = Noise::Word`: Gives the next word of a stream.
- `number_of(generator: Generator) = u64`: Gives the number of the word that next gives.
- `close(take generator: Generator) = none`: Ends a stream.

### Random::Range

Numbers in a range, shuffles and picks from a list, with a fixed cost and no division. No draw is
ever thrown away.

- `type Count: u32 ? 1..0xFFFF_FFFF`: How many results are possible.
- `below(count: Count, word: (usize) -> Noise::Word) = u32`: Gives a number from 0 to count - 1.
- `below_of(count: Count, noise: Noise::Long) = u32 ! result < count`: Gives a number from 0 to count - 1 from one step of a generator with 64 bits, as Random::Xoshiro.
- `below_strict(count: Count, word: (usize) -> Noise::Word) = u32`: Gives a number from 0 to count - 1 as below does, from the words 0, 1 and 2.
- `chance(parts: u32, whole: Count, word: (usize) -> Noise::Word) = bool`: Gives true with a chance of parts out of whole.
- `pick(list: [T; ..0xFFFF_FFFF], word: (usize) -> Noise::Word) = Maybe<T>`: Gives one item of a list, or Nothing when the list is empty.
- `shuffle(change list: [T; n], word: (usize) -> Noise::Word) = none`: Puts a list in an order drawn from all its orders.
- `shuffle_of(change list: [T; n], step: () -> Noise::Long) = none`: Puts a list in an order drawn from all its orders, with one step of a generator with 64 bits for each item after the first.

### Random::Real

Even draws of fractions and floats. Each draw stands for a number from 0 to 1 with endless random
bits, rounded to the type, so every value of the type comes up with its exact chance.

- `type Fraction16: fraction16 ? value >= 0.0`: A fraction16 that is not below 0.
- `type Fraction32: fraction32 ? value >= 0.0`: A fraction32 that is not below 0.
- `type BelowOne: f32 ? value >= 0.0 and value < 1.0`: A draw that was rounded down.
- `type AboveZero: f32 ? value > 0.0 and value <= 1.0`: A draw that was rounded up, so it has a logarithm.
- `type Part: f32 ? 0.0..1.0`: A draw that was rounded to the nearest value.
- `type BelowOne64: f64 ? value >= 0.0 and value < 1.0`: A draw that was rounded down.
- `type AboveZero64: f64 ? value > 0.0 and value <= 1.0`: A draw that was rounded up, so it has a logarithm.
- `type Part64: f64 ? 0.0..1.0`: A draw that was rounded to the nearest value.
- `below_one(word: (usize) -> Noise::Word) = BelowOne`: Gives an f32 from 0 up to 1, without 1.
- `above_zero(word: (usize) -> Noise::Word) = AboveZero`: Gives an f32 above 0 and up to 1, for a logarithm.
- `part(word: (usize) -> Noise::Word) = Part`: Gives an f32 from 0 to 1 with both ends.
- `below_one_64(word: (usize) -> Noise::Word) = BelowOne64`: Gives an f64 from 0 up to 1, without 1.
- `above_zero_64(word: (usize) -> Noise::Word) = AboveZero64`: Gives an f64 above 0 and up to 1, for a logarithm.
- `part_64(word: (usize) -> Noise::Word) = Part64`: Gives an f64 from 0 to 1 with both ends.
- `type Pair: record { first: BelowOne, second: BelowOne }`: Two draws that do not depend on each other.
- `even_pair_of(noise: Noise::Long) = Pair`: Gives two f32 from 0 up to 1 from one step of a generator with 64 bits.
- `even_64_of(noise: Noise::Long) = BelowOne64`: Gives an f64 from 0 up to 1 from one step of a generator with 64 bits.
- `fraction_16(noise: Noise::Word) = Fraction16`: Gives a fraction16 from 0 up to 1.
- `signed_fraction_16(noise: Noise::Word) = fraction16`: Gives a fraction16 from -1 up to 1.
- `fraction_32(noise: Noise::Word) = Fraction32`: Gives a fraction32 from 0 up to 1.
- `signed_fraction_32(noise: Noise::Word) = fraction32`: Gives a fraction32 from -1 up to 1.

### Random::Source

Noise from the operating system. A read gives every byte that was asked for, or says that it failed.

- `bytes(change list: [u8; ..1_073_741_824]) = bool`: Fills a list of bytes with noise from the system.
- `secrets(change list: secret [u8; ..1_073_741_824]) = bool`: Fills a list of secret bytes with noise from the system.
- `words(change list: [u32; ..268_435_456]) = bool`: Fills a list of words with noise from the system.
- `doubles(change list: [u64; ..134_217_728]) = bool`: Fills a list of 64 bit words with noise from the system.
- `seed() = Maybe<u64>`: Gives 64 bits of noise from the system, or Nothing when it has none.

### Random::Supply

Several numbers in ranges from one block of four words, as Brackett-Rozinsky and Lemire describe,
2024. A block serves draws until their ranges hold 2^64 results together. The 64 bits that are left
over keep all the draws of a block even: together they differ from even ones with a chance below
2^-64. So no draw is ever thrown away, and the cost follows from the counts alone.

- `type Supply: record { high: u64, low: u64, left: u32 }`: What is left of a block: a part of 1 in units of 2^-128, and how many bits the next draws may use.
- `empty() = Supply`: Gives a supply that takes its first block at the first draw.
- `below(change supply: Supply, count: Range::Count, word: (usize) -> Noise::Word) = u32`: Gives a number from 0 to count - 1.
- `shuffle(change list: [T; n], word: (usize) -> Noise::Word) = none`: Puts a list in an order drawn from all its orders.

### Random::Xoshiro

Random numbers for simulations on 64 bit processors, never for keys. A step gives 64 bits with no
product, and the state is 32 bytes. The method is xoshiro256++ of Blackman and Vigna, 2019. The
65,536 streams of one seed hold 2^128 numbers each and can't overlap. A number can't be found again
by its place, as Random::Philox does it.

- `type Generator: record { first: u64, second: u64, third: u64, fourth: u64 }`: One stream of numbers and the place in it.
- `start(seed: u64, stream: u16) = Generator`: Places a stream at build time, so the program holds only its 32 bytes.
- `start_late(seed: u64, stream: u16) = Generator`: Places a stream for a seed that is known only at run time, in at most 130,560 steps.
- `start_at(first: u64, second: u64, third: u64, fourth: u64) = Generator`: Starts at a state.
- `next(change generator: Generator) = Noise::Long`: Gives the next 64 bits of a stream.
- `next_word(change generator: Generator) = Noise::Word`: Gives the high half of the next 64 bits, for a draw that takes words.
- `fill(change generator: Generator, change list: [u64; ..0xFFFF_FFFF]) = none`: Fills a list with the next numbers of a stream.
- `close(take generator: Generator) = none`: Ends a stream.

## On a chip

### Clock

Questions about the clocks of a chip.

```
owns clock: Clock = core_clock

on start {
    speed = Clock::hertz(clock)
    Log::info("{speed}")
}
```

- `hertz(clock: Clock) = u32`: Gives how often a clock ticks in a second.

### FlashPages

Writes a region of flash in pages of 256 bytes, such as a new program that has come over a line. The
region is one that build.ves names, so a program writes only what it owns. The region from which the
program runs is refused. A page must be erased before it is written, and an erase takes a whole
sector of many pages. After a loss of power erase the sector again, since a page that was cut off
can read as an empty one. The processor waits meanwhile, and on some chips no interrupt runs: up to
2 ms for a page and 240 ms for a sector on a Pico 2. So let the sender of the bytes wait for an
answer after each page.

- `page_size: usize`: The bytes of a page, the most that one write covers.
- `type Sector: record { start: usize, size: usize }`: A sector of the flash.
- `count(region: Region) = usize`: How many pages a region has.
- `sector(region: Region, number: usize) = Maybe<Sector>`: Gives a sector of a region, counted from 0, or Nothing when the region ends before it or does not begin with a sector.
- `erase_sector(change region: Region, number: usize) = bool`: Erases a sector of a region, counted from 0.
- `program_page(change region: Region, number: usize, bytes: [u8; page_size]) = bool`: Writes a page of a region, counted from 0.
- `program_words(change region: Region, place: usize, list: [u32; ..64]) = bool`: Writes a few words of a region and leaves the rest of its page as it is, such as a mark that a program has started.

### Boot

Starting another program from this one, on a Cortex-M chip. An entry point is the address of the
vector table of a program: its first word is the end of its stack and its second one its first
instruction.

- `type Entry: record { table: addr }`: The address of a vector table that has been tested.
- `entry(region: Region, raw: addr) = Maybe<Entry>`: Tests a raw address and gives an entry point for it when it is one: it lies in the region and is aligned, the first instruction lies in the region too and is Thumb code, and the stack is aligned.
- `jump(change core: Core, entry: Entry) = never`: Leaves this program for the one at an entry point.
- `restart(change core: Core) = never`: Starts the board again on purpose, as after a fault that ends the program.
- `halt(change core: Core) = never`: Stops the core for good.

### PWM

Pulses with their times in nanoseconds, so 20ms and 1500us go in as they stand and no program works
out a divider. The module PulseCounter of the chip knows how its counters run.

- `type Period: u32 ? 1_000..PulseCounter::longest_period`: The time from the start of a pulse to the start of the next one, in nanoseconds, from 1 microsecond on.
- `start(change pwm: PWM, period: Period) = none`: Starts the pulses anew, one in each period.
- `set_pulse(change pwm: PWM, period: Period, high: u32) = none ? high <= period`: Sets for how many nanoseconds of each period the pin is high, from the next period on.
- `compare_for(period: Period, high: u32) = u16 ? high <= period`: Gives the compare value for a pulse, as an item of a buffer that DMA sends to the field compare.
- `pulse_reached(period: Period, high: u32) = u32 ? high <= period`: Gives the length of a pulse in nanoseconds that set_pulse reaches when it is asked for high.
- `period_reached(period: Period) = u32`: Gives the length of a period in nanoseconds that start reaches when it is asked for period.

## The STM32F405

### Chips::STM32F405

The STM32F405: its devices, pins, clocks and DMA streams. Its names are visible in every file of a
project whose board carries this chip.

- `ADC` names: `adc1` to `adc3`
- `Encoder` names: `encoder1` to `encoder5`, `encoder8`
- `PWM` names: `pwm1` to `pwm5`, `pwm8`
- `I2C` names: `i2c1` to `i2c3`
- `Timer` names: `timer2` to `timer5`
- `SPI` names: `spi1` to `spi3`
- `USART` names: `usart1` to `usart3`
- `Clock` names: `core_clock`, `apb1_clock`, `apb2_clock`
- `Pin` names: `pa0` to `pa15`, `pb0` to `pb15`, `pc0` to `pc15`, `pd0` to `pd15`, `pe0` to `pe15`, `pf0` to `pf15`, `pg0` to `pg15`, `ph0` to `ph15`, `pi0` to `pi11`
- `DMAChannel` names: `dma1_stream0` to `dma1_stream7`, `dma2_stream0` to `dma2_stream7`
- `Core` names: `main_core`
- `type USART: layout { status: USARTStatus, data: untrusted u8, outgoing: untrusted u8, baud: u16, control: USARTControl, stop_bits: u8, transfers: USARTTransfers }`: A serial port.
- `type SPIControl: layout { clock_phase: bool, clock_polarity: bool, master: bool, divider: u8, enable: bool, lowest_bit_first: bool, select_level: bool, select_by_software: bool, receive_only: bool, words: bool }`: How an SPI bus runs.
- `type SPI: layout { control: SPIControl, status: SPIStatus, data: untrusted u16, outgoing: untrusted u16 }`: An SPI bus that this chip drives or listens to.
- `SPI::start(change bus: SPI) = none`: Turns a bus on as its master: mode 0, 8 bits, the highest first, at a 16th of its clock.
- `SPI::exchange(change bus: SPI, byte: u8) = Waited<untrusted u8>`: Sends a byte and gives the one that came back in the same 8 clocks, or Late when the bus does not answer.
- `SPI::transfer(change bus: SPI, byte: u8) = u16`: Sends a byte and gives the one that came back in the same 8 clocks.
- `type PWM: layout { renew: bool, divider: u16, last_step: u32, compare: u16 }`: Channel 1 of a timer that makes pulses.
- `type ADC: layout { status: ADCStatus, control: ADCControl, sample_times_high: u32, sample_times_low: u32, sequence: u8, data: untrusted u16 }`: A converter from a voltage to a number of 12 bits.
- `type AnalogChannel: u8 ? 0..18`: An input of a converter.
- `ADC::start(take adc: ADC in Off) = ADC in On`: Turns a converter on.
- `ADC::read(change adc: ADC in On, channel: AnalogChannel) = Waited<untrusted u16>`: Converts one channel and gives a number from 0 to 4095.
- `type Encoder: layout { control: TimerControl, mode: u8, inputs: u16, steps: u16, last_count: u32 }`: A timer that counts the steps of a wheel encoder.
- `Encoder::start(take encoder: Encoder in Off) = Encoder in On`: Starts counting at 0.
- `Encoder::moved(before: u16, after: u16) = i16`: Gives how many steps the wheel went between two readings of steps, below 0 when it went back.
- `type Timer: layout { control: TimerControl, interrupts: TimerInterrupts, status: TimerStatus, renew: bool, count: u32, divider: u16, last_count: u32 }`: A counter that runs from 0 to its last count and begins again.
- `Timer::start(take timer: Timer in Off, clock: Clock, ticks_in_a_second: u32, period: u32) = Timer in On ? ticks_in_a_second > 0 and period > 0`: Starts a timer that counts ticks_in_a_second and elapses each time it has counted period of them.
- `Timer::take_elapsed(change timer: Timer in On) = bool`: Says whether a period has ended since the last call.
- `type I2C: layout { control: I2CControl, settings: I2CSettings, data: untrusted u8, outgoing: untrusted u8, status: I2CStatus, bus: I2CBusState, half_period: u16, rise_time: u8 }`: A bus of two wires that this chip drives.
- `type USARTStatus: layout { parity_error: bool, framing_error: bool, noise: bool, overrun: bool, idle: bool, received: bool, sent: bool, ready: bool }`
- `type USARTControl: layout { send_break: bool, receive: bool, transmit: bool, idle_interrupt: bool, receive_interrupt: bool, sent_interrupt: bool, ready_interrupt: bool, odd_parity: bool, parity: bool, nine_bits: bool, enable: bool }`
- `type USARTTransfers: layout { error_interrupt: bool, receive: bool, transmit: bool, ready_to_send: bool, clear_to_send: bool }`
- `type SPIStatus: layout { received: bool, ready: bool, overrun: bool, busy: bool }`
- `type ADCStatus: layout { done: bool, overrun: bool }`
- `type ADCControl: layout { enable: bool, continuous: bool, transfers: bool, transfers_go_on: bool, start: bool }`
- `type TimerControl: layout { enable: bool, once: bool, buffered: bool }`
- `type TimerInterrupts: layout { elapsed: bool, compare1: bool, compare2: bool, compare3: bool, compare4: bool }`
- `type TimerStatus: layout { elapsed: bool, compare1: bool, compare2: bool, compare3: bool, compare4: bool }`
- `type I2CControl: layout { enable: bool, start: bool, stop: bool, acknowledge_bytes: bool, next_only: bool, reset: bool }`
- `type I2CSettings: layout { clock_megahertz: u8, error_interrupt: bool, event_interrupt: bool, buffer_interrupt: bool, transfers: bool }`
- `type I2CStatus: layout { started: bool, addressed: bool, finished: bool, received: bool, ready: bool }`
- `type I2CBusState: layout { master: bool, busy: bool, transmits: bool }`

### GPIO

The pins of the chip as outputs and inputs. Each change is one store, so no interrupt can split it.

```
owns led: Pin = Board::led

on every 500ms {
    GPIO::toggle(led)
}
```

- `shares(pin: Pin, address: usize, size: usize) = bool`: Says whether registers lie on the port of a pin.
- `high(change pin: Pin) = none`: Drives a pin high, or lets go of the line of an open_drain pin.
- `low(change pin: Pin) = none`: Drives a pin low.
- `toggle(change pin: Pin) = none`: Drives a pin to the opposite level.
- `read(pin: Pin) = bool`: Says whether the level at a pin is high.
- `type Driven: record { pin: Pin }`: A two_way pin that the program drives.
- `drive(take pin: Pin, is_high: bool) = Driven`: Begins to drive a pin whose $ block says two_way, with this level from the first moment on.
- `set_level(change driven: Driven, is_high: bool) = none`: Sets the level of a pin that the program drives.
- `listen(take driven: Driven) = Pin`: Lets go of a line and gives the pin back, which listens from here on.
- `line_of(pin: Pin) = u32`: Gives the interrupt line of a pin.
- `has_interrupt(pin: Pin) = bool`: Says whether an interrupt of a pin waits.
- `take_interrupt(pin: Pin) = none`: Clears the edge that a pin's interrupt line waits with.

### UART

Serial ports, one byte at a time. A byte has 8 bits, and with start no parity and one stop bit.

```
owns port: USART = Board::console
owns clock: Clock = apb1_clock

on start {
    port = UART::start(port, clock, 115_200)
    _ = UART::send_text(port, "ready\r\n")
}
```

- `type Parity: choice -> u8 { NoParity, Even, Odd }`: The bit behind the 8 bits of a byte that makes the count of ones even or odd.
- `type Form: record { parity: Parity, stop_bits: u8 ? 1..2 }`: How a byte stands on the line, such as Form { parity = Even, stop_bits = 1 } for Modbus.
- `usual: Form`: No parity and one stop bit.
- `start(take port: USART in Off, clock: Clock, baud: u32) = USART in On ? baud > 0`: Turns a port on in both directions, with the usual form of a byte.
- `start_with(take port: USART in Off, clock: Clock, baud: u32, form: Form) = USART in On ? baud > 0`: Does what start does, with another form of a byte.
- `send(change port: USART in On, byte: u8) = bool`: Sends a byte.
- `send_text(change port: USART in On, message: [u8; ..256]) = bool`: Sends bytes in order.
- `receive(change port: USART in On) = Waited<untrusted u8>`: Waits for a byte, as long as send waits.
- `listen(change port: USART in On) = none`: Lets the port ask for an interrupt for each byte that comes in.
- `take_byte(change port: USART in On) = Maybe<untrusted u8>`: Takes the byte that has come in, or gives Nothing at once when there is none.
- `has_room(port: USART in On) = bool`: Tells whether send has room for a byte now, so it won't wait.
- `is_sending(port: USART in On) = bool`: Tells whether a byte is still on its way out, its last stop bit included.
- `type Trouble: record { lost: bool, damaged: bool }`: What went wrong on the line.
- `trouble(port: USART in On) = Trouble`: Tells what went wrong up to the byte that waits.

### I2C

A bus of two wires, driven by this chip. Each function gives false when a device does not answer or
the bus does not get on within its time, and then leaves the bus free. A device may hold the clock
line for up to 20 ms in front of each byte, or for as long as I2C::set_longest_wait says.

```
wires: I2C = i2c1 $ {
    pins pb6, pb7
}

owns bus: I2C = wires
owns clock: Clock = apb1_clock

on start {
    bus = I2C::start(bus, clock)
    is_there = I2C::write(bus, 0x68, [0x6B, 0])
    Log::info("{is_there}")
}
```

- `type Address: u8 ? 0..127`: The address of a device, without the bit for the direction.
- `start(take bus: I2C in Off, clock: Clock) = I2C in On`: Turns a bus on at 100 kilobits a second.
- `free_lines(change bus: I2C in On) = bool`: Frees a bus after a device was cut off in a transfer and holds the data line low: up to nine pulses of the clock, and a stop.
- `set_longest_wait(change bus: I2C in On, span: BusWaits::Span) = none`: Sets how long a device may hold the clock line in front of each byte.
- `write(change bus: I2C in On, address: Address, sent: [u8; ..256]) = bool`: Sends bytes to a device.
- `read(change bus: I2C in On, address: Address, change received: untrusted [u8; ..256]) = bool`: Fills a list with bytes from a device.
- `write_read(change bus: I2C in On, address: Address, sent: [u8; ..256], change received: untrusted [u8; ..256]) = bool`: Sends bytes to a device and then fills a list from it, with no stop in between.

### SPI

The speed and the mode of an SPI bus. A bus starts at 1 MHz in mode 0. SPI::set_speed changes the
speed at any time, so an SD card can begin at 250 kHz and go on faster.

```
wires: SPI = spi1 $ {
    pins pa5, pa6, pa7
}

owns bus: SPI = wires

on start {
    SPI::set_speed(bus, 400_000)
    answer = SPI::transfer(bus, 0x8F)
    Log::info("{answer}")
}
```

- `type Speed: u32 ? 62_500..100_000_000`: A speed in bits a second.
- `type Mode: u8 ? 0..3`: How the clock rests and which edge reads a bit.
- `speed_reached(speed: Speed) = u32`: Gives the speed in bits a second that set_speed reaches: the fastest that is not above speed.
- `set_speed(change bus: SPI, speed: Speed) = none`: Sets the speed of a bus to the fastest one that is not above speed.
- `set_mode(change bus: SPI, mode: Mode) = none`: Sets the mode of a bus, which the data sheet of the device names.

### DMA

Transfers between memory and devices that run beside the processor. A transfer takes its buffer, and
its token gives the buffer back. These faults have codes of their own: V1004, the stream does not
serve the device or its items have another width; V1005, the stream can't reach the memory; V1006,
the stream still runs.

- `serves(stream: usize, device: usize, sends: bool, item: usize) = bool`: Says whether a stream has a wire from a device, or to it when sends is true, for items of a size in bytes.
- `suits(item: usize, count: usize, is_ring: bool) = bool`: Says whether a buffer of count items of a size in bytes suits any stream.
- `reaches(address: usize) = bool`: Says whether the streams reach an address.
- `controls(address: usize, size: usize) = bool`: Says whether registers lie on one of the two DMA controllers.
- `start(change channel: DMAChannel, take buffer: T, source: addr, count: usize) = DMAToken<T> ? count >= 1 and count <= 65_535 and count <= length(buffer)`: Starts a transfer of count items from a device into a buffer.
- `send(change channel: DMAChannel, take buffer: T, target: addr, count: usize) = DMAToken<T> ? count >= 1 and count <= 65_535 and count <= length(buffer)`: Starts a transfer of count items from a buffer to a device.
- `circular(change channel: DMAChannel, take buffer: T, source: addr) = DMAToken<T>`: Starts a transfer that fills a buffer again and again, half by half.
- `is_done(token: DMAToken<T>) = bool`: Says whether a transfer has moved its last item, and when it sends, whether the device has sent it on.
- `left(token: DMAToken<T>) = usize`: Says how many items a transfer has still to move.
- `abort(take token: DMAToken<T>) = T`: Stops a transfer and gives back its buffer once the stream is idle.
- `halt(take token: DMAToken<T>) = (T, usize)`: Stops a transfer and gives back its buffer with the number of items that moved.
- `held(channel: DMAChannel) = usize`: Gives the address of the buffer that the token of a channel holds, or 0 when there is none.
- `interrupt_line(channel: DMAChannel) = u32`: Gives the interrupt line of a stream.

### Crashlog

Sends the record of the last fault over a port.

- `send(records: Region, change port: USART in On) = none`: Sends the record that the region noinit holds as one line of text, and clears it once all of it has gone out.

## The RP2350

### Chips::RP2350

The RP2350: its devices, pins and clocks. Its names are visible in every file of a project whose
board carries this chip. Every register is read and written as a whole word, because the chip
repeats a smaller store over the whole word.

- `UART` names: `uart0` to `uart1`
- `SPI` names: `spi0` to `spi1`
- `I2C` names: `i2c0` to `i2c1`
- `PWM` names: `pwm0` to `pwm11`
- `ADC` names: `adc`
- `Clock` names: `core_clock`, `serial_clock`
- `Pin` names: `gp0` to `gp47`
- `DMAChannel` names: `dma0` to `dma15`
- `Core` names: `main_core`
- `uses_double_unit: bool`: Whether f64 goes through the coprocessor of DoubleUnit.
- `runs_v8_code: bool`: Both cores run code that a C compiler made for a Cortex-M33.
- `uf2_family: u32`: The kind of program in a UF2 file, which the USB drive of the boot ROM takes: RP2350, Arm, Secure.

## The RP2040

### Chips::RP2040

The RP2040: its devices, pins and clocks. Its names are visible in every file of a project whose
board carries this chip.

- `UART` names: `uart0` to `uart1`
- `SPI` names: `spi0` to `spi1`
- `I2C` names: `i2c0` to `i2c1`
- `PWM` names: `pwm0` to `pwm7`
- `ADC` names: `adc`
- `Clock` names: `core_clock`, `serial_clock`
- `Pin` names: `gp0` to `gp29`
- `DMAChannel` names: `dma0` to `dma7`
- `Core` names: `main_core`
- `processor: text`: The processor, by the name of its folder among the targets.
- `uf2_family: u32`: The kind of program in a UF2 file, which the USB drive of the boot ROM takes.

## The RP2350 and the RP2040

### Chips::RP2

The types of the devices that the RP2040 and the RP2350 share. Every register is read and written as
a whole word, because both chips repeat a smaller store over the whole word.

- `type UARTLevels: layout { send: u8, receive: u8 }`: How full the two buffers of 32 bytes are when they ask for an interrupt.
- `type UARTInterrupts: layout { receive: bool, send: bool, quiet: bool, framing_error: bool, parity_error: bool, line_break: bool, overrun: bool }`: What a serial port can ask an interrupt for.
- `type UARTEvents: layout { receive: bool, send: bool, quiet: bool, framing_error: bool, parity_error: bool, line_break: bool, overrun: bool }`: What has happened on a serial port, whether it asks for an interrupt or not.
- `type UARTForget: layout { framing_error: bool, parity_error: bool, line_break: bool, overrun: bool }`: Forgets an event of a serial port.
- `type UART: layout { data: untrusted u8, outgoing: untrusted u8, status: UARTStatus, divider: u16, divider_part: u8, form: UARTForm, control: UARTControl, levels: UARTLevels, interrupts: UARTInterrupts, events: UARTEvents, forget: UARTForget }`: A serial port.
- `type SPI: layout { control: SPIControl, mode: SPIMode, data: untrusted u8, outgoing: untrusted u8, status: SPIStatus, divider: u8, transfers: u8 }`: An SPI bus that this chip drives.
- `SPI::start(change bus: SPI) = none`: Turns a bus on as its master: mode 0, 8 bits, the highest first, at 1 MHz.
- `SPI::exchange(change bus: SPI, byte: u8) = Waited<untrusted u8>`: Sends a byte and gives the one that came back in the same 8 clocks.
- `SPI::transfer(change bus: SPI, byte: u8) = u16`: Does what SPI::exchange does, and gives 0xFFFF, which no byte is, when the bus does not answer.
- `type I2C: layout { control: I2CControl, target: u16, data: untrusted u8, command: u16, high_cycles: u16, low_cycles: u16, events: I2CEvents, send_mark: u8, abort_ends: bool, stop_ends: bool, enable: bool, received: u8, hold_cycles: u16, runs: bool, spike_cycles: u8 }`: An I2C bus that this chip drives.
- `type PWM: layout { enable: bool, divider: u16, count: u16, compare: u16, second: u16, last_step: u16 }`: A pair of pins with pulses.
- `PWM::set_both(change pwm: PWM, compare: u16, second: u16) = none`: Sets both compare values in one store, so no period runs with one of them new and the other old.
- `PWM::set_second_pulse(change pwm: PWM, period: PWM::Period, high: u32) = none ? high <= period`: Does for the odd pin of a pair what PWM::set_pulse does for the even one.
- `PWM::set_both_pulses(change pwm: PWM, period: PWM::Period, high: u32, second: u32) = none ? high <= period and second <= period`: Sets the pulses of the even and of the odd pin for the same period.
- `type ADC: layout { control: ADCControl, data: untrusted u16, samples: untrusted u16, pause: u32 }`: The converter from a voltage to a number: 0 is ground and 4095 the supply of 3.3 V.
- `type SamplePace: u32 ? 733..500_000`: How many samples a second the converter gives while DMA takes them.
- `type AnalogChannel: u8 ? 0..4`: Channels 0 to 3 are the pins 26 to 29, and channel 4 measures the warmth of the chip.
- `ADC::start(take converter: ADC in Off) = ADC in On`: Turns the converter and its sensor of warmth on.
- `ADC::read(change converter: ADC in On, channel: AnalogChannel) = Waited<untrusted u16>`: Measures one channel, which takes 2 microseconds.
- `ADC::set_pace(change converter: ADC in On, pace: SamplePace) = none`: Sets how many samples a second the converter gives while DMA takes them, 500,000 when nothing sets it.
- `ADC::warmth(value: u16) = f32`: Turns a value of channel 4 into degrees Celsius.
- `type UARTStatus: layout { clear_to_send: bool, busy: bool, receive_empty: bool, send_full: bool, receive_full: bool, send_empty: bool }`
- `type UARTForm: layout { send_break: bool, parity: bool, even_parity: bool, two_stop_bits: bool, buffers: bool, width: u8 }`
- `type UARTControl: layout { enable: bool, loops_back: bool, transmit: bool, receive: bool, request_to_send: bool, ready_to_send: bool, clear_to_send: bool }`
- `type SPIControl: layout { width: u8, frame: u8, clock_polarity: bool, clock_phase: bool, slowdown: u8 }`
- `type SPIMode: layout { loops_back: bool, enable: bool, listens: bool }`
- `type SPIStatus: layout { send_empty: bool, ready: bool, received: bool, receive_full: bool, busy: bool }`
- `type I2CControl: layout { master: bool, speed: u8, restarts: bool, ignores_calls: bool, empty_when_sent: bool }`
- `type I2CEvents: layout { empty: bool, aborted: bool, stopped: bool }`
- `type ADCControl: layout { enable: bool, measures_warmth: bool, begins: bool, ready: bool, channel: u8 }`

### GPIO

The pins of the chip as outputs and inputs. A pin is its number. Each change is one store, so
neither an interrupt nor the other core can split it.

```
owns led: Pin = Board::led

on every 500ms {
    GPIO::toggle(led)
}
```

- `shares(pin: Pin, address: usize, size: usize) = bool`: Says whether registers belong to a pin: its function, its pad, or the levels of all pins.
- `high(change pin: Pin) = none`: Drives a pin high, or lets go of the line of an open_drain pin.
- `low(change pin: Pin) = none`: Drives a pin low.
- `toggle(change pin: Pin) = none`: Drives a pin to the opposite level.
- `type Driven: record { pin: Pin }`: A two_way pin that the program drives.
- `drive(take pin: Pin, is_high: bool) = Driven`: Begins to drive a pin whose $ block says two_way, with this level from the first moment on.
- `set_level(change driven: Driven, is_high: bool) = none`: Sets the level of a pin that the program drives.
- `listen(take driven: Driven) = Pin`: Lets go of a line and gives the pin back, which listens from here on.
- `read(pin: Pin) = bool`: Says whether the level at a pin is high.
- `line_of(pin: Pin) = u32`: Gives the interrupt line of a pin.
- `has_interrupt(pin: Pin) = bool`: Says whether an interrupt of a pin waits.
- `take_interrupt(pin: Pin) = none`: Clears the edges that a pin's interrupt waits with.

### UART

Serial ports, one byte at a time. A byte has 8 bits, and with start no parity and one stop bit. Each
direction has a buffer of 32 bytes in the port.

```
owns port: UART = Board::console
owns clock: Clock = serial_clock

on start {
    port = UART::start(port, clock, 115_200)
    _ = UART::send_text(port, "ready\r\n")
}
```

- `type Parity: choice -> u8 { NoParity, Even, Odd }`: The bit behind the 8 bits of a byte that makes the count of ones even or odd.
- `type Form: record { parity: Parity, stop_bits: u8 ? 1..2 }`: How a byte stands on the line, such as Form { parity = Even, stop_bits = 1 } for Modbus.
- `usual: Form`: No parity and one stop bit.
- `start(take port: UART in Off, clock: Clock, baud: u32) = UART in On ? baud > 0`: Turns a port on in both directions, with the usual form of a byte.
- `start_with(take port: UART in Off, clock: Clock, baud: u32, form: Form) = UART in On ? baud > 0`: Does what start does, with another form of a byte.
- `send(change port: UART in On, byte: u8) = bool`: Sends a byte.
- `send_text(change port: UART in On, message: [u8; ..256]) = bool`: Sends bytes in order.
- `receive(change port: UART in On) = Waited<untrusted u8>`: Waits up to 1,500,000 cycles for a byte.
- `has_room(port: UART in On) = bool`: Tells whether send has room for a byte now, so it won't wait.
- `listen(change port: UART in On) = none`: Lets the port ask for an interrupt when 4 bytes have come in, and when fewer wait and the line has been quiet for the time of 32 bits.
- `take_byte(change port: UART in On) = Maybe<untrusted u8>`: Takes the next byte that has come in, or gives Nothing at once when there is none.
- `is_sending(port: UART in On) = bool`: Tells whether a byte is still on its way out, its last stop bit included.
- `type Trouble: record { lost: bool, damaged: bool }`: What went wrong on the line.
- `trouble(change port: UART in On) = Trouble`: Tells what went wrong since the last call.

### I2C

I2C buses with this chip as the one that asks. An address has 7 bits. A device may hold the clock
line for up to 20 ms in front of each byte, or for as long as I2C::set_longest_wait says.

```
wires: I2C = i2c0 $ {
    pins gp4, gp5
}

owns bus: I2C = wires
owns clock: Clock = core_clock

on start {
    bus = I2C::start(bus, clock)
    is_there = I2C::write(bus, 0x68, [0x6B, 0])
    Log::info("{is_there}")
}
```

- `type Address: u8 ? 0..127`: The address of a device, without the bit for the direction.
- `start(take bus: I2C in Off, clock: Clock) = I2C in On`: Turns a bus on at 100 kilobits a second.
- `free_lines(change bus: I2C in On) = bool`: Frees a bus after a device was cut off in a transfer and holds the data line low: up to nine pulses of the clock, and a stop.
- `set_longest_wait(change bus: I2C in On, span: BusWaits::Span) = none`: Sets how long a device may hold the clock line in front of each byte.
- `write(change bus: I2C in On, address: Address, sent: [u8; ..256]) = bool`: Sends bytes to a device.
- `read(change bus: I2C in On, address: Address, change received: untrusted [u8; ..256]) = bool`: Reads as many bytes from a device as the list has places.
- `write_read(change bus: I2C in On, address: Address, sent: [u8; ..256], change received: untrusted [u8; ..256]) = bool`: Sends bytes and reads the answer in one transfer, as devices with registers ask for it.

### SPI

The speed and the mode of an SPI bus. A bus starts at 1 MHz in mode 0. SPI::set_speed changes the
speed at any time, so an SD card can begin at 400 kHz and go on faster.

```
wires: SPI = spi0 $ {
    pins gp16, gp18, gp19
}

owns bus: SPI = wires

on start {
    SPI::set_speed(bus, 400_000)
    answer = SPI::transfer(bus, 0x8F)
    Log::info("{answer}")
}
```

- `type Speed: u32 ? 10_000..100_000_000`: A speed in bits a second.
- `type Mode: u8 ? 0..3`: How the clock rests and which edge reads a bit.
- `speed_reached(speed: Speed) = u32`: Gives the speed in bits a second that set_speed reaches: the fastest that is not above speed.
- `set_speed(change bus: SPI, speed: Speed) = none`: Sets the speed of a bus to the fastest one that is not above speed.
- `set_mode(change bus: SPI, mode: Mode) = none`: Sets the mode of a bus, which the data sheet of the device names.

### DMA

Transfers between memory and devices that run beside the cores. A transfer takes its buffer, and its
token gives the buffer back. Any channel serves any device in the table. These faults have codes of
their own: V1004, the device asks for no transfers or its items have another width; V1005, DMA can't
reach the memory; V1006, the channel still runs; V1007, the bus refused the transfer.

- `serves(channel: usize, device: usize, sends: bool, item: usize) = bool`: Says whether a device asks for transfers in a direction and takes items of a size in bytes.
- `suits(item: usize, count: usize, is_ring: bool) = bool`: Says whether a buffer of count items of a size in bytes suits a channel.
- `align_of(size: usize) = usize`: Gives the alignment of a buffer of a size in bytes.
- `reaches(address: usize) = bool`: Says whether DMA reaches an address: RAM and flash.
- `controls(address: usize, size: usize) = bool`: Says whether registers lie on the DMA controller.
- `start(change channel: DMAChannel, take buffer: T, source: addr, count: usize) = DMAToken<T> ? count >= 1 and count <= 65_535 and count <= length(buffer)`: Starts a transfer of count items from a device into a buffer.
- `send(change channel: DMAChannel, take buffer: T, target: addr, count: usize) = DMAToken<T> ? count >= 1 and count <= 65_535 and count <= length(buffer)`: Starts a transfer of count items from a buffer to a device.
- `circular(change channel: DMAChannel, take buffer: T, source: addr) = DMAToken<T>`: Starts a transfer that fills a buffer again and again, half by half.
- `is_done(token: DMAToken<T>) = bool`: Says whether a transfer has moved its last item.
- `left(token: DMAToken<T>) = usize`: Says how many items a transfer has still to move.
- `abort(take token: DMAToken<T>) = T`: Stops a transfer and gives back its buffer once the channel is idle.
- `halt(take token: DMAToken<T>) = (T, usize)`: Stops a transfer and gives back its buffer with the number of items that moved.
- `held(channel: DMAChannel) = usize`: Gives the address of the buffer that the token of a channel holds, or 0 when there is none.
- `interrupt_line(channel: DMAChannel) = u32`: Gives the interrupt line of a channel.

### USBSerial

A serial port over the USB cable. Output waits in a ring of 4096 bytes until a program on the host
opens the port. When the ring is full, the oldest lines give way, so a program never waits for the
host, and the host reads how many are lost. Input waits in a ring of 256 bytes, and the host waits
while it is full. Opening and closing the port at 1200 baud starts the USB loader of the chip, which
shows the drive RP2350. The interrupt of the port alone talks to the host and to the controller. A
program only writes into one ring and reads from the other, and then asks for that interrupt.

- `serve() = none`: Does what the bus asks for, and sends what waits.
- `start() = none`: Connects the board to the bus, once.
- `is_open() = bool`: Says whether a program on the host has the port open, once start, a write or a read has started it.
- `has_output() = bool`: Says whether output waits for the host.
- `append(byte: u8) = none`: Adds a byte to the output of a port that has started.
- `write(byte: u8) = none`: Adds a byte to the output.
- `read() = Maybe<u8>`: Gives the next byte that the host sent.

### Crashlog

Sends the record of the last fault over a port.

- `send(records: Region, change port: UART in On) = none`: Sends the record that the region noinit holds as one line of text, and clears it once all of it has gone out.

## A Linux process

### Linux

What a Linux process can do: write, read files, take its arguments, know the time and end.

```
owns out: Stdout = stdout

on start {
    Linux::write_bytes(out, "Hello from Ves.\n")
    Linux::exit(0)
}
```

- `write_bytes(change out: Stdout, message: [u8; ..1_073_741_824]) = none`: Writes the bytes of a text or a list.
- `write(change out: Stdout, byte: u8) = none`: Writes one byte.
- `read_input(change source: Stdin, change list: Bounded<u8, n>) = usize`: Waits for bytes on standard input and adds them to a list, up to the room it has left.
- `type Typed: choice -> u8 { Whole, Cut, Ended }`: How a line came in: whole, cut because the list has no room for all of it, or not at all since nothing comes any more.
- `read_line(change source: Stdin, change line: Bounded<u8, n>) = Typed`: Reads the next line that somebody types or a file holds, in place of what the list held.
- `time_now() = u64`: Gives the time since the computer started, in nanoseconds.
- `raise_stack() = bool`: Lets the stack of this process grow as far as the computer allows.
- `most_stack() = u64`: The bytes that Linux lets the stack of this process take, or 0 when it does not say.
- `exit(code: u8) = never`: Ends the process with an exit code.
- `argument_count(given: Arguments) = usize`: Gives how many words the program was started with, its own name among them.
- `argument(given: Arguments, index: usize, change list: Bounded<u8, n>) = bool`: Adds the bytes of an argument to a list.
- `read_file(disk: Files, path: [u8; ..4096], change list: Bounded<u8, n>) = bool`: Adds the bytes of a file to a list.
- `move_file(disk: Files, from: [u8; ..4096], to: [u8; ..4096]) = bool`: Moves a file, and takes the place of a file that has the new name.
- `remove_file(disk: Files, path: [u8; ..4096]) = none`: Removes a file.
- `write_file(disk: Files, path: [u8; ..4096], contents: [u8; ..1_073_741_824], runs: bool) = bool`: Writes a whole file.
- `replace_file(disk: Files, path: [u8; ..4096], contents: [u8; ..1_073_741_824], runs: bool) = bool`: Puts a whole file in the place of the one at a path, with the same rights.
- `can_open(disk: Files, path: [u8; ..4096]) = bool`: Says whether a file or a folder is at a path and may be read.
- `is_free(disk: Files, path: [u8; ..4096]) = bool`: Says whether a folder may be filled at a path: nothing is there, or a folder that holds no name, not even one that starts with a dot.
- `make_folder(disk: Files, path: [u8; ..4096]) = none`: Makes a folder.
- `program_folder(disk: Files, change list: Bounded<u8, n>) = bool`: Adds the path of the folder that holds this program, with a slash at its end.
- `program_path(disk: Files, change list: Bounded<u8, n>) = bool`: Adds the whole path of this program, without the links that lead to it.
- `list_folder(disk: Files, path: [u8; ..4096], change list: Bounded<u8, n>) = bool`: Adds the names in a folder to a list, in order, each followed by a new line.

## Instructions

### Arm

The instructions of an Arm processor that runs Thumb-2 code, each as a function. A call becomes that
one instruction. An instruction with an effect takes the core it runs on. The text of an instruction
is its bits: d is the register of the result, a, b and c those of the operands, and A, B and C stand
for numbers known at build time.

- `type SignedWidth: u32 ? 1..32`: How many bits a signed number keeps.
- `type UnsignedWidth: u32 ? 1..31`: How many bits an unsigned number keeps.
- `reversed(word: u32) = u32`: Turns the order of the 32 bits around.
- `bytes_reversed(word: u32) = u32`: Turns the order of the 4 bytes around.
- `halves_reversed(word: u32) = u32`: Turns the 2 bytes around in each half of a word.
- `zeros_above(word: u32) = u32`: Counts the zeros above the highest bit that is one.
- `saturated(value: i32, width: SignedWidth) = i32`: Holds a number to the range of a signed one with so many bits.
- `saturated_unsigned(value: i32, width: UnsignedWidth) = i32`: Holds a number to the range of an unsigned one with so many bits, so what lies below 0 gives 0.
- `sum_held(left: i32, right: i32) = i32`: Adds two numbers and stops at the ends of an i32.
- `difference_held(left: i32, right: i32) = i32`: Takes one number from another and stops at the ends of an i32.
- `products_added(left: u32, right: u32, total: i32) = i32`: Multiplies the halves of two words with a sign, and adds both products to a total that wraps.
- `product_above(left: i32, right: i32) = i32`: Gives the upper 32 bits of a product.
- `product_rounded(left: i32, right: i32, total: i32) = i32`: Adds the upper 32 bits of a product, rounded, to a total that wraps.
- `product_taken(left: i32, right: i32, total: i32) = i32`: Takes a product from a total, and rounds its upper 32 bits.
- `rbit(word: u32) = u32`: Gives the 32 bits in the opposite order.
- `rev(word: u32) = u32`: Gives the 4 bytes in the opposite order.
- `rev16(word: u32) = u32`: Swaps the 2 bytes in each half of a word.
- `clz(word: u32) = u32`: Counts the zeros above the highest one.
- `ssat(value: i32, width: SignedWidth) = i32`: Limits a number to the range of a signed number of width bits.
- `usat(value: i32, width: UnsignedWidth) = i32`: Limits a number to the range of an unsigned number of width bits.
- `qadd(left: i32, right: i32) = i32`: Adds, and stops at the ends of an i32.
- `qsub(left: i32, right: i32) = i32`: Subtracts, and stops at the ends of an i32.
- `smlad(left: u32, right: u32, total: i32) = i32`: Multiplies the 2 signed halves of left with those of right and adds both products to total.
- `smmul(left: i32, right: i32) = i32`: Gives the upper 32 bits of the product.
- `smmulr(left: i32, right: i32) = i32`: Gives the upper 32 bits of the product, rounded to the nearest.
- `smmlar(left: i32, right: i32, total: i32) = i32`: Adds the upper 32 bits of the product, rounded to the nearest, to a total that wraps around.
- `smmlsr(left: i32, right: i32, total: i32) = i32`: Takes the upper 32 bits of the product from a total, rounded to the nearest.
- `wfi(change core: Core) = none`: Sleeps until an interrupt.
- `wfe(change core: Core) = none`: Sleeps until an event.
- `sev(change core: Core) = none`: Sends an event to every core.
- `dsb(change core: Core) = none`: Waits until every earlier access to memory is done.
- `dmb(change core: Core) = none`: Keeps earlier accesses to memory ahead of later ones.
- `isb(change core: Core) = none`: Fetches the instructions behind it again.
- `cpsid(change core: Core) = none`: Holds back every interrupt that can be held back.
- `cpsie(change core: Core) = none`: Lets interrupts through again.
- `mrs_msp(core: Core) = usize`: Reads the main stack pointer.
- `mrs_psp(core: Core) = usize`: Reads the process stack pointer.
- `mrs_ipsr(core: Core) = u32`: Reads the number of the exception that runs, or 0.
- `mrs_primask(core: Core) = u32`: Reads 1 when interrupts are held back.
- `mrs_basepri(core: Core) = u32`: Reads the priority that interrupts must be above.
- `msr_basepri(change core: Core, priority: u32) = none`: Holds back every interrupt whose priority number is this or larger.

### X86

The instructions of an x86-64 processor, each as a function. A call becomes that one instruction. An
instruction with an effect takes the capability it touches. The text of an instruction is its bytes.
Its operands lie in rax, rdx and rcx, in this order, and its result lies in rax.

- `with_byte(crc: u32, value: u8) = u32`: Takes 8 bits into a CRC with the polynomial of Castagnoli.
- `with_half(crc: u32, value: u16) = u32`: Takes 16 bits into a CRC with the polynomial of Castagnoli.
- `with_word(crc: u32, value: u32) = u32`: Takes 32 bits into a CRC with the polynomial of Castagnoli.
- `with_long(crc: u32, value: u64) = u32`: Takes 64 bits into a CRC with the polynomial of Castagnoli.
- `bytes_reversed(value: u32) = u32`: Turns the order of the 4 bytes around.
- `ones_of(value: u64) = u64`: Counts the bits that are one.
- `crc32c(crc: u32, word: u32) = u32`: Adds 4 bytes to a CRC-32C.
- `crc32c_u8(crc: u32, value: u8) = u32`: Adds a byte to a CRC-32C.
- `crc32c_u16(crc: u32, value: u16) = u32`: Adds 2 bytes to a CRC-32C.
- `crc32c_u64(crc: u32, value: u64) = u32`: Adds 8 bytes to a CRC-32C.
- `bswap(value: u32) = u32`: Gives the 4 bytes in the opposite order.
- `popcnt(value: u64) = u64`: Counts the ones.
- `outb(change ports: IOPorts, port: u16, byte: u8) = none`: Writes a byte to a port.
- `inb(change ports: IOPorts, port: u16) = untrusted u8`: Reads a byte from a port.
- `hlt(change core: Core) = none`: Sleeps until an interrupt.
- `cli(change core: Core) = none`: Holds back interrupts.
- `sti(change core: Core) = none`: Lets interrupts through again.
- `outw(change ports: IOPorts, port: u16, half: u16) = none`: Writes 16 bits to a port.
- `inw(change ports: IOPorts, port: u16) = untrusted u16`: Reads 16 bits from a port.
- `outl(change ports: IOPorts, port: u16, word: u32) = none`: Writes 32 bits to a port.
- `inl(change ports: IOPorts, port: u16) = untrusted u32`: Reads 32 bits from a port.
- `rdmsr(core: Core, number: u32) = u64`: Reads a register of the model by its number.
- `wrmsr(change core: Core, number: u32, value: u64) = none`: Writes a register of the model by its number.
- `read_cr2(core: Core) = u64`: Reads the address that the last page fault was about.
- `read_cr3(core: Core) = u64`: Reads the physical address of the map of memory.
- `write_cr3(change core: Core, map: u64) = none`: Gives the core another map of memory by the physical address of its first table.
- `invlpg(change core: Core, address: u64) = none`: Forgets what the core has kept of the page at an address, after a change of its map.
