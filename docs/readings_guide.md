# Guide to Readings

Longer explanations to the modules in `docs/readings.md`.

## Readings

Readings keeps the measurements of a board while nobody takes them, and hands them over in order when somebody does, such as a laptop that was away. Each reading has a number, so none counts twice, and a stretch that is missing is known by its numbers.

- The board that measures has a `Store` in memory or a `Kept::Store` in flash, and adds a reading at any time. When the store is full, the newest reading takes the place of the oldest. A reading stays after it was taken until its place is needed, so another laptop gets it too.
- The board that takes has a `Taker`. It keeps the mark and the number of the last reading beside what it writes, and goes on from there with `resume` after it was stopped.
- Readings fills and reads messages, and the program sends them with Link or with Seal. Both keep back what was sent before a start of the board. An old message could bring readings twice.
- Readings carries no secret. A message of the program that ends in a byte from 0xA0 up can pass for one of Readings, so end yours in a lower byte.
- A mark stands for one row of readings. Take one that no row had before. A taker that has a higher number under the same mark than the store has gets nothing until the store has come that far.
- A message has at most 128 bytes, so a reading has at most 119.

### The talk about readings

```mermaid
sequenceDiagram
    participant Store
    participant Taker
    Store->>Taker: Offers, with the first and the last number
    Taker->>Store: Wants, with the number that it needs next
    Store->>Taker: Carries, with readings
    Taker->>Store: Has, with the number that it needs next
    Store->>Taker: Skips, with readings, when all before them are gone
    Taker->>Store: Has
```

The store asks again when an answer stays away for `patience`. It must be more than 0. With 0 the store would ask at each call and never hand over a reading. Choose it longer than the way there and back.

The store passes a reading that is damaged or gone only when the other board has all before it. The message with Skips says that everything before its readings is gone, and a taker counts those in `missed`. Without that wait, readings that were lost on their way would be taken for gone as well.

Numbers wrap to 0 behind 4,294,967,295, so two of them are compared by their distance.

A label of nine bytes stands at the end of each message: the mark, a number, and the kind. An offer has five bytes before it, the number after the newest reading and the size of a reading.

`read_next` gives the readings of a message one after the other. The next call of `read_next`, `reply` or `hear_store` says that the last reading is kept, so write it down before that.

## Readings::Kept

A store in flash keeps its readings through a reset and without power. A board can measure all day on a battery, and a laptop takes the readings in the evening.

Give it a region of flash in `build.ves` that holds nothing else. The region starts where a sector starts, and has two sectors of one size at least. A reading takes its own size and 4 bytes, up to whole units of the flash, which are 16 bytes on a Pico 2. So 2 MiB there hold 130,000 readings of up to 12 bytes. When the region is full, the newest readings take the place of the oldest sector.

`add` makes the processor wait as long as the data sheet gives for a unit, and once in each sector for an erase, up to 240 ms on a Pico 2.

### What stands in a sector

A sector begins with its head, which stands there twice: the kind with the size of a reading, the mark, the number of the first reading, and a check. After it come the slots. A slot holds a reading and a check over the mark, the number and the bytes. A reading left from an earlier use of its slot never passes, because its number is another one.

### When the power goes

```mermaid
flowchart TD
    A[A sector is full] --> B[Zeros go over the old head of the next one]
    B --> C[The sector is erased]
    C --> D[Both copies of the new head are written]
    D --> E[Readings go into the slots]
```

- A cut before the new head leaves the last sector as the newest. The next start begins the sector again.
- A sector that was erased in part never passes for a whole one, because the zeros had gone over its head before.
- A reading that was cut short fails its check and is left out.
- A slot that was cut may look blank at one start and not at the next. So after each start two numbers stay without a reading, and the two slots behind the last one get zeros before the next reading. No more than two slots that follow each other are ever in doubt: a reading that was cut off but read right at the next start, and the zeros behind it.

### Worn and damaged flash

- A slot that does not take its reading costs that reading. `add` gives false, and the next reading goes into the next slot.
- One good copy of a head is enough for a sector. When both copies are damaged later, the sector is found again by the numbers of its readings.
- When a sector takes no head at all, `add` gives false once and the store goes on with the next sector. The numbers of the sector that was left stay without readings.
- After a second failure in a row the store stays where it is and tries again at each call. Flash that takes nothing then costs the readings of two sectors at most.
- An old bit that no erase takes away looks like a reading at the next start. More slots stay empty then, and no reading is lost by it.

`open` gives NoRoom when the region has fewer than two sectors. The readings that stand there can still be handed over.
