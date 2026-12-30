# Guide to Alph

Longer explanations to the modules in `docs/alph.md`.

## Alph::Cluster

A cluster lets 2 to 8 small boards share up to 16 duties, and no board leads. Every board has a number of its own, and all have the same plan of duties and the same pace. Each board says a few times a second that it is there, and works out from what it hears who does what. When a board falls silent, its duties go to the next board in the plan, and they come back when it does.

**Line.** Every board has to hear every other one, as on CAN FD, RS-485 or a radio. Beats may be lost, repeated, or late by up to 60,000 beats. Give each packet a check, as Frame does. Give a board no packet that it sent itself, because a beat with its own number means that another board carries the same one.

**Secrets.** A packet of a cluster carries no secret. Old beats of a lost board make it look alive and keep its duties from the others. Where somebody may play old packets again, send all packets through Ring.

**Library.** All boards of a cluster need the same version of this library, since the sum over the plan and the number of boards goes into every beat.

### Pace

All four are in milliseconds.

- `beat`: a board says that it is there every so often.
- `silence`: a board that was not heard for so long counts as gone. A board that starts listens for so long before its first beat.
- `settle`: a board counts as back once it was heard for so long without a gap. A loose cable then moves no duty at every contact.
- `lease`: a vote for an Exclusive duty holds for so long. Such a duty rests for about that long when its board is lost.

A vote travels there and back, so `lease` has to be longer than twice the longest delay of the line and two and a half beats. On a slower line an Exclusive duty comes and goes, or rests, and a motor feels each change.

Choose `settle` longer than four beats when the program uses Notes. The board that holds a duty says its note every four beats, and a board that comes back should have it before the duty.

### Exclusive duties

An Exclusive duty never has two boards, as long as no two boards have one number and their clocks agree within 5 percent. The board that does it holds the votes of more than half of all boards.

```mermaid
sequenceDiagram
    participant Board0 as Board 0
    participant Board1 as Board 1
    Board0->>Board1: beat with number 17
    Note right of Board1: the plan names board 0, so board 1<br/>promises its vote for an eighth more than the lease
    Board1->>Board0: beat with the echo 17 and a vote for this start of board 0
    Note left of Board0: the vote counts for one lease<br/>from the time beat 17 was sent
```

- A vote was given after its board had heard the beat that it echoes, so its time counts from that beat. It ends on the board that holds it before it ends on the board that gave it.
- A board that has started may have given votes before. It gives none until they are over.
- A vote names the start of the board that it is for. Votes for the last 14 starts never count for the present one, when `start` is the count of Startup. With a random number an old vote can count by chance: about once in 20,000 restarts when votes come 100 beats late, and once in 34 when they come 60,000 beats late.
- A board gets a vote only when it hears more than half of the boards and as many hear it. Otherwise the duty would wait for votes that never come.

### Shared duties

Two boards may do a Shared duty for a moment while they find out who is there. The boards of a cut line may both do it for as long as the cut lasts.

### The clock of a cluster

The clock counts the beats of all boards together and tells an old beat from a new one. It wraps after some months, and half of its range counts as ahead. A board that hears nobody else takes a clock that is ahead at once. Any other board goes there in steps of 4096 beats and counts each step in `jumps`. That happens after a long cut of the line, or when a board is faulty.

### Boards that do not fit

- `others_plan` counts beats of boards with another plan, pace, number of boards or number of duties.
- `has_twin` is true for two leases after a beat with the number of this board. The board then offers nothing and does nothing.
- A board whose number is not below the number of boards says nothing and gets no duty.

## Alph::Cluster::Beat

A beat holds the whole present state of its board, so one that is lost, repeated or late does no harm.

- Byte 0 is 0xD1.
- Byte 1 is the board and its start, as `board + start * 8`.
- Bytes 2 and 3 are the check sum over plan and pace.
- Bytes 4 to 7 are the clock of the cluster.
- Byte 8 is the set of boards that this one has heard lately.
- Bytes 9 and 10 are the set of duties that it can do.
- Bytes 11 and 12 are the number of this beat, counted by its board.
- Two bytes for each board follow, the number of the last beat that was heard from it.
- One byte for each duty follows, the board and the start that this one votes for, or 255.

## Alph::Cluster::Plan

Every board has the same plan and works out the same answer from it. Work that does no harm when two boards do it for a moment is Shared, such as a calculation. What only one board may ever do is Exclusive, such as driving a motor.

A check line proves at build time that the plan bears the loss of some boards. This one stops the build when some board would be loaded over 100 percent after the loss of any one board, or when a duty would have no board left:

```
check Plan::worst_load(plan, 3, 1) <= 100
```

## Alph::Cluster::Notes

The board that does a duty writes down in a few bytes where it stands, and all others keep a copy. When the board is lost, the next one reads the note and goes on. What was written in the last moment before a loss may be missing.

A note goes out when it changes, and again every four beats. The board that holds the duty also repeats a note that another board wrote, so a board that starts again gets it. When its writer is gone and nobody holds the duty, the boards that keep the note say it one after the other. That takes up to four beats for each board of the cluster. Notes of several duties take turns.

Each note has a term, its writer with the start of it, and a count. The term is the clock of the cluster when the writer took the duty, or one more than the last known term when that is higher. The count grows with each change. Of two notes the one with the later term is the newer. Within one term the higher name of the writer decides, and then the count.

```mermaid
flowchart TD
    A[A note arrives] --> B{Is it newer than the one kept here?}
    B -- "older" --> C[Say the note that is kept here, once in a beat at most]
    B -- "the same" --> D[Do nothing]
    B -- "newer" --> E{Is the start of its writer heard now?}
    E -- "yes" --> F[Keep it]
    E -- "no" --> G{Does this board hold the duty and has it written the note kept here?}
    G -- "yes" --> H[Give the own note a term behind the newer one, and say it]
    G -- "no" --> D
```

A note counts only while the start of its writer is heard, so a note from before a loss of power is left out. A board that has no note, or one whose writer is gone, also takes a note that a present board has kept. A board that was cut off may keep such a note, and it would refuse every note with a lower term. The answer to an older note and the raised term bring all boards back to one note.

A packet with a note carries no secret. An old beat and then an old note can still do harm, and Ring keeps both out.

## Alph::Cluster::Work

Work splits a large job into pieces. Each board says which results it has, picks a piece that nobody has, and tells the result to all. The job gets faster with every board, and when one is lost, the others do its pieces. Every board ends up with all results.

- A piece must give the same result on every board, because two boards may do the same one near the end.
- All boards give a job the same number. Count the jobs up, since a late packet of an earlier job with this number would bring its results into this one.
- `finish` takes the result of a piece of the present job. After `begin`, throw a result away that the board had begun before.
- A job has up to 65,536 pieces, and `begin` takes no more pieces than the type has room for.

The boards share the pieces evenly, and each starts at the front of its own share. A board that is done with its share helps the others from the back.

Boards work together when they hear each other. A board that speaks and hears nobody does the whole job alone, and the others do not wait for its results. A result goes out once. The lowest board that has it and can reach the listener tells it, and it comes again when the list of some board shows that it is missing.

`transmit` gives the list of the results that this board has once in each beat, and results in between. A program that calls it once in a beat gets both in turn.

## Alph::Cluster::Ring

Ring seals the packets of a cluster. Nobody without its secret can speak in it, read it, or make an old packet count again. All boards share one secret. A board that is lost to somebody else can speak for every board, so all others then need a new secret.

Each start of a board draws a mark and makes its own key from it. A board counts the packets of another start only after a hello from it.

```mermaid
sequenceDiagram
    participant Rover as Board that starts
    participant Arm as Board that listens
    Rover->>Arm: question with its mark, sealed for nobody
    Arm->>Rover: hello for the mark of the rover, with the number of the question
    Rover->>Arm: hello for the mark of the arm, with the newest number heard from it
    Note right of Arm: the start counts from here on
    Rover->>Arm: sealed packets with rising numbers
```

- A hello is sealed for the present mark of its listener and names the newest number that was heard from it. That proves that its sender was alive after that number.
- A listener that has let in a start takes no hello any more that names an older number of its own, so a recording never brings an earlier start back.
- After the hello a listener takes only rising numbers. A packet that another one overtook on the line is refused.
- A second board with the same number proves itself in the same way, and Cluster then gives neither of them a duty.
- A question changes nothing but that it gets a hello, since anybody can play an old one.

A sealed packet is 22 bytes longer: the board, four bytes of its number, a tag of 16 bytes, and the kind. A hello takes 43 bytes, and it is the longest packet of the ring itself. One start can seal 4,294,967,295 packets.

`purpose` in RingKeys takes another number whenever the bytes on the line change, so two versions never share a key.

## Alph::Once and Alph::Command

Once lets a command run at most once, however often it is asked for. The board that asks puts a ticket on each command. The board that acts looks the ticket up in its ledger first. One ledger serves one board that asks.

Command carries this between two boards. It fills and reads messages, and the program sends them with Link, with Seal or in any other way.

```mermaid
flowchart TD
    A[A ticket arrives] --> B{Is it for this ledger, and from the last run or a later one?}
    B -- no --> C[Elsewhere: the ledger says its mark and its last run]
    B -- yes --> D{Does the ledger hold the number?}
    D -- started --> E[Running]
    D -- finished --> F[Answered]
    D -- cut off by a reset --> G[InDoubt]
    D -- no, and it is too old --> H[Forgotten]
    D -- no, and it is new --> I{Is there a place, and was the ledger stored?}
    I -- no --> J[Busy]
    I -- yes --> K[Run]
```

**The ledger and a reset.** `ask` takes a function that stores the ledger where a reset leaves it, and no command starts before that has worked. So a command that a reset cut off is in doubt and never runs again. A board that keeps no ledger through a reset gives `(_) -> true`. Its ledger is lost at each reset, and needs `clear` with another mark then.

**Marks.** A ledger that was lost starts again with `clear` and another mark. A ticket names the ledger it was made for, so an empty ledger, or that of a spare board, does nothing with a ticket for the lost one. A copy of a ledger from an earlier day has the same mark and can't tell, so clear it. A board with no source of random bytes needs another way to a number that no ledger had before.

**Faults.** Act in a later reaction than `ask`, for example through a port. A fault throws away what its reaction wrote, and with it the note that the command had started. A flag of your own that says that a command is under way keeps its value after a fault, so set it again in `on start`.

**Busy.** There is no place for the command while other commands run, among them those of an earlier run. The board asks again later, and before it asks for a later number.

**Runs.** Each start of the board that asks needs another run. With a run that it had before, an old answer can pass for a new one. Before its first command the asker finds out which run the other board saw last, and goes on after it. So a board is served even when its count of starts was lost, or came back old from a copy of its flash. Runs are compared over half of their range. A command is in doubt when the ledger has gone on by up to 32,768 runs, and beyond that a later run looks like an earlier one.

**Patience of the asker.** The link repeats what is lost by itself, so choose `patience` well above the longest wait of the link. A shorter one fills the link with copies of the same command.

**Last bytes.** A message of the program that ends in a byte from 0xA0 up can pass for one of Command or Parcel, so end yours in a lower byte.

### Alph::Command::Kept

In memory:

1. Declare a region named `noinit` in build.ves, and put a `Kept::Ledger` there.
2. In `on start`, call `load`. When it gives false, clear the ledger with a new mark and save it.
3. Give `save` to `serve`, and call it again after `finish`.

There are two copies. A save writes the older one first and then the other, so a reset in the middle leaves one of them whole. Before a command starts, both hold it. When a drop of the voltage damages one, the other still says that the command had started.

In flash:

1. Declare a journal with a list of plain numbers. `count_words_for` says how many.
2. In `on start`, recover the journal and call `unpack` with its condition. When it gives false, clear the ledger with a mark that no ledger had before, `pack` it and commit. With an old mark a command that is done could run again.
3. Give `serve` a function that calls `pack` and commits, and do the same after `finish`.

`unpack` gives false for a record that is damaged or was never written, because an earlier one may not know of a command that has run. It gives false too for another number of places, another size of answers, and a ledger that nobody had cleared.

Each command takes two commits, one before it starts and one with its answer. Say with `period` and `lifetime` in the journal how often that is, and the build stops when the flash would wear out sooner.

## Alph::Watch

Watch tells when a sensor, a reactor or a board that must keep reporting goes quiet. Call `look` at least once in 24 days.

## Alph::Startup

Startup counts the starts of a board for Link and Once, and chooses a safe start when the last ones all failed.

Its record stands in memory that a reset leaves alone. That memory is lost with the power, and then the count goes on from noise, such as the low bits of an analog input. Link can bear that. Keep the record in a journal in two cases:

- The board gives commands to one that keeps its ledger. A command from long ago can count as new after a jump of the count.
- The power of the board may fail on every start. The count of failed starts is lost as well then.

## Alph::Recovery

Recovery stops and starts the parts of a system in the right order. When a part fails, only that part and the ones that need it stop, last first. They start again in order, after a pause that grows with each failure.

- `needs` has a bit for each earlier part that must run first. Put `is_ordered` in a check line, and the build stops when the parts need each other in a circle.
- `limit` is how many failures in a row are allowed. One more gives ResetBoard.
- `pause` is the first wait before a part starts again. It doubles with each failure, up to `steady`.
- `patience` is how long a part may take to start or to stop. One that does not start in time has failed, and one that does not stop in time gives ResetBoard.
- `steady` is how long a part has to do well until its failures are forgotten. It counts from the end of `patience`, so a slow start does not help.

A part that has not reported `note_started` yet may get Stop, because another part that it needs has failed. Report `note_stopped` for it all the same.

## Time

A moment wraps to 0 after 49 days, so compare two of them with `count_passed` and never with < or >. The clock must never go back, or a moment that is 1 ms too late looks 49 days old. Read the clock once in each reaction, and give the same moment to every call.

`make_aged` gives the same moment, or one that is 24 days old when it is older. Put it in the place of a moment that is kept for longer, at least once in 24 days, or the moment looks new again after 49.
