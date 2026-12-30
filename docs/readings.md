# Readings

Readings keeps the measurements of a board until somebody takes them, in memory or in flash, where
they stay through a reset and without power. Its modules are in `stdlib/readings`. Longer
explanations are in `docs/readings_guide.md`.

```
use Readings

var store_memory: Readings::Store<4, 1> $ {
    zeroed
}

var taker_memory: Readings::Taker<1> $ {
    zeroed
}

@function """
Carries messages between a board and a computer until the board has nothing more to say.
"""
meet(
    change store: Readings::Store<4, 1>,
    change taker: Readings::Taker<1>,
    change out: Stdout,
) = none {
    Readings::renew(store)

    for now in 1..10 {
        var message: Bounded<u8, 16> = Bounded()

        when Readings::transmit(store, message, now) {
            true -> none
            false -> ret
        }

        _ = Readings::hear_store(taker, message)

        for _ in 1..8 {
            when Readings::read_next(taker, message) {
                Some(reading) -> Linux::write(out, reading.bytes[0])
                Nothing -> none
            }
        }

        when Readings::reply(taker, message) {
            true -> {
                _ = Readings::hear(store, message)
            }
            false -> none
        }
    }
}

add_letters(change store: Readings::Store<4, 1>, letters: [u8; ..16]) = none {
    each(letters, (letter) -> Readings::add(store, [letter]))
}

@doc """
A board keeps up to four letters while the computer is away. The computer gets each one once, and
knows how many came too late for it.
"""
reactor Main {
    owns out: Stdout = stdout
    owns store: Readings::Store<4, 1> = store_memory
    owns taker: Readings::Taker<1> = taker_memory

    on start {
        Readings::open(store, 1, 100)
        add_letters(store, "abc")
        meet(store, taker, out)
        Linux::write(out, 0x0A)

        add_letters(store, "defghi")
        meet(store, taker, out)
        Linux::write(out, 0x0A)
        Linux::write(out, 0x30 + min([taker.missed, 9]))
        Linux::write_bytes(out, " are missing")
        Linux::write(out, 0x0A)
        Linux::exit(0)
    }
}
```

## In memory

### Readings

Keeps the readings of a board in memory until somebody takes them in order (store and forward).

```
type Store<places: usize, size: usize>: record {
    readings: [[u8; size]; places]
    place: PlaceNumber<places>
    first: u32
    end: u32
    talk: Talk::Talk<size>
}
```

The oldest reading has the number first, and the next one gets the number end. place is where it
goes.

```
type Taker<size: usize>: record {
    mark: u32
    next: u32
    missed: u32
    from: u32
    count: u32
    knows_store: bool
    is_reading: bool
    owes: Owed
}
```

The board that takes readings of size bytes. next is the number of the reading that it needs next.
missed counts the readings that were gone from the store before this board came to them.

```
type Owed: choice -> u8 {
    NoAnswer
    OwesCount
    OwesPlace
}
```

```
type Arrival: choice -> u8 {
    NoReadings
    NewStore: u32
    NewReadings
    OtherSize: u8
}
```

NewStore gives the mark of a row of readings that this board was not taking from. OtherSize gives
the size of the other board's readings, and this board can't take them.

```
type Reading<size: usize>: record {
    number: u32
    bytes: [u8; size]
}
```

```
open(change store: Store<places, size>, mark: u32, patience: Time::Span) = none ? patience > 0
```

Empties the store. Give a mark that no row of readings had before, such as the count of starts. The
other board is asked again after patience.

```
add(change store: Store<places, size>, reading: [u8; size]) = none
```

Puts a reading into the store, in the place of the oldest one when it is full.

```
renew(change store: Store<places, size>) = none
```

Call it each time the link has opened, so the other board is asked which reading it needs next.

```
count_waiting(store: Store<places, size>) = u32
```

How many readings the other board is not yet known to have.

```
count_lost(store: Store<places, size>) = u32
```

How many readings had to make room before the other board was known to have them.

```
transmit(
    change store: Store<places, size>,
    change message: Bounded<u8, room>,
    now: Time::Moment,
) = bool
```

Gives true when it has filled the message with the next readings. Call it only when the message can
go out now, as Link::is_open and Link::has_room tell together.

```
hear(change store: Store<places, size>, change message: Bounded<u8, room>) = bool
```

Gives true when the message was an answer of the other board. Any other message stays as it is.

```
clear(change taker: Taker<size>) = none
```

Forgets the store, so the next one gives every reading that it still holds.

```
resume(change taker: Taker<size>, mark: u32, last: u32) = none
```

Goes on behind the last reading that was kept from the store with this mark.

```
hear_store(change taker: Taker<size>, change message: Bounded<u8, room>) = Arrival
```

After NewReadings, call read_next with the same message until it gives Nothing, and send what reply
gives then. A message of another kind stays as it is.

```
read_next(change taker: Taker<size>, message: Bounded<u8, room>) = Maybe<Reading<size>>
```

Gives the next reading of the message. Keep it for good before the next call, because that call says
that it is kept.

```
reply(change taker: Taker<size>, change message: Bounded<u8, room>) = bool
```

Gives true when it has filled the message with an answer. Call it only when the message can go out
now, and when every reading that read_next gave is kept.

## In flash

### Readings::Kept

Keeps the measurements of a board in flash, so they stay through a reset and without power.

```
type Size: usize ? 1..119
```

```
type Store<size: Size>: record {
    start: usize
    sector_size: usize
    sectors: u32
    slots: u32
    sector: u32
    base: u32
    first: u32
    end: u32
    is_erased: bool
    has_doubt: bool
    failures: u8
    talk: Talk::Talk<size>
}
```

Readings of size bytes in a ring of sectors. base is the number of the first one in the sector in
use. The two slots before end may be half written while has_doubt.

```
type Opening: choice -> u8 {
    Empty
    WentOn
    NoRoom
}
```

NoRoom means that the region has fewer than two sectors of one size, and add keeps nothing.

```
open(
    change store: Store<size>,
    change region: Region,
    mark: u32,
    patience: Time::Span,
) = Opening ? patience > 0
```

Goes on with the readings that the region holds, or begins an empty store with the mark, which no
store had before. The other board is asked again after patience.

```
add(change store: Store<size>, change region: Region, reading: [u8; size]) = bool
```

Gives true when the reading stands in flash. The processor waits meanwhile, and once in each sector
for an erase, up to 240 ms on a Pico 2.

```
read(store: Store<size>, number: u32) = Maybe<[u8; size]>
```

Gives a reading by its number, or Nothing when it is gone, damaged or was never written.

```
find_last(store: Store<size>) = Maybe<Readings::Reading<size>>
```

The newest reading, which tells a program after its start where it had been.

```
renew(change store: Store<size>) = none
```

Call it each time the link has opened, so the other board is asked which reading it needs next.

```
count_waiting(store: Store<size>) = u32
```

How many readings the other board is not yet known to have. After a start that is every one, until
the other board has answered.

```
transmit(
    change store: Store<size>,
    change message: Bounded<u8, room>,
    now: Time::Moment,
) = bool
```

Gives true when it has filled the message with the next readings. Call it only when the message can
go out now, as Link::is_open and Link::has_room tell together.

```
hear(change store: Store<size>, change message: Bounded<u8, room>) = bool
```

Gives true when the message was an answer of the other board. Any other message stays as it is.
