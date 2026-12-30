# Link

Link carries messages between two boards over a serial line that loses and damages bytes. While both
boards stay up, each message arrives once and in order. Parts of it send a new program image in
pieces, and seal messages against readers and forgers. Its modules are in `stdlib/link`. Longer
explanations are in `docs/link_guide.md`.

```
use Link

pace: Link::Pace = Link::Pace { patience = 20, longest = 200, idle = 500 }

var rover_link: Link::End<32, 4> $ {
    zeroed
}

var arm_link: Link::End<32, 4> $ {
    zeroed
}

carry(
    change from: Link::End<32, 4>,
    change to: Link::End<32, 4>,
    change out: Stdout,
    now: u32,
) = none {
    var line: Bounded<u8, 32> = Bounded()
    _ = Link::transmit(from, now, line)

    for byte in line {
        when Link::receive(to, byte, now) {
            Message -> {
                Linux::write_bytes(out, to.arrived.message)
                Linux::write(out, 0x0A)
            }
            Opened(_) -> {
                Linux::write_bytes(out, "opened")
                Linux::write(out, 0x0A)
            }
            Update -> none
            NoNews -> none
        }
    }
}

@doc """
Two ends of a line open it and carry two messages from the rover to its arm.
"""
reactor Main {
    owns out: Stdout = stdout
    owns rover: Link::End<32, 4> = rover_link
    owns arm: Link::End<32, 4> = arm_link

    on start {
        Link::open(rover, 1, 7, pace, 0)
        Link::open(arm, 2, 3, pace, 0)
        _ = Link::send(rover, "raise the arm")
        _ = Link::send(rover, "close the grip")

        for now in 1..100 {
            carry(rover, arm, out, now)
            carry(arm, rover, out, now)
        }

        Linux::exit(0)
    }
}
```

## Messages

### Link

Carries messages in order between two boards over a line that loses and damages bytes.

```
type Board: u8
```

The two boards on a line need different numbers.

```
type Run: u16 ? 1..65535
```

Each start of a board needs another run. Startup counts them.

```
type Pace: record {
    patience: Time::Span
    longest: Time::Span
    idle: Time::Span
} ? patience > 0 and patience <= longest and idle > 0
```

A message goes out again after patience, its timeout, which doubles up to longest. longest is well
above the time there and back. A silent board sends a receipt every idle milliseconds.

```
type Outcome: choice -> u8 {
    Kept
    Full
    TooLong
}
```

```
type News: choice -> u8 {
    NoNews
    Message
    Update
    Opened: u8
}
```

The bytes of a Message or an Update are in arrived.message until the next byte is received. Opened
tells how many messages from before may not have arrived.

```
type Counts: record {
    damaged: u32
    resent: u32
    refused: u32
    renewed: u32
}
```

refused counts frames of a board that does not fit this one. renewed counts the talks that began
again because the numbers of the two boards no longer agreed.

```
type End<room: Room, kept: Places>: record {
    arrived: Frame::Reader<room>
    talk: Greeting::Talk
    outgoing: Outgoing::Outgoing<room, kept>
    newest: Bounded<u8, room>
    incoming: Incoming::Incoming
    has_newest: bool
    newest_waits: bool
    was_greeting: bool
    has_misfit: bool
    misfit_at: Time::Moment
    patience: Time::Span
    longest: Time::Span
    idle: Time::Span
    transmitted_at: Time::Moment
    heard_at: Time::Moment
    greeted_at: Time::Moment
    counts: Counts
}
```

room is the longest frame in bytes, the same on both boards, and a message has 7 fewer. kept is how
many messages can wait until the other board has them.

```
smallest_room: usize = 14
```

The bytes that the frame of a greeting takes.

```
open(
    change end: End<room, kept>,
    board: Board,
    run: Run,
    pace: Pace,
    now: Time::Moment,
) = none
```

Call it in on start, before anything else here.

```
send(change end: End<room, kept>, message: [u8; ..128]) = Outcome
```

Keeps a message of up to room less 7 bytes until the other board has it.

```
update(change end: End<room, kept>, message: [u8; ..128]) = Outcome
```

Sends a value of which only the newest matters. It takes the place of one that still waits, and it
may be lost.

```
pause(change end: End<room, kept>, is_paused: bool) = none
```

Turns new messages away while is_paused is true. The other board keeps them.

```
is_open(end: End<room, kept>) = bool
```

```
count_waiting(end: End<room, kept>) = usize
```

How many messages the other board is not yet known to have.

```
has_room(end: End<room, kept>) = bool
```

Ask it before sealing a message, because a sealed one has used up its number.

```
measure_silence(end: End<room, kept>, now: Time::Moment) = u32
```

The milliseconds since the other board was last heard, up to 24 days.

```
receive(change end: End<room, kept>, byte: untrusted u8, now: Time::Moment) = News
```

```
transmit(
    change end: End<room, kept>,
    now: Time::Moment,
    change line: Bounded<u8, space>,
) = bool
```

Adds the next frame that is due, and gives true when it added one. Call it at least every few
milliseconds, with a line that has room free bytes.

```
find_sleep_time(end: End<room, kept>, now: Time::Moment) = Time::Span
```

How long transmit has nothing to do when no byte arrives and nothing is sent, or 0 when a frame is
due.

### Link::Frame

Finds frames in the bytes that arrive, kept apart by zeros (COBS) and guarded by a CRC of 21 bits.

```
type Mark: u8 ? 1..255
```

A byte that is never zero, so it travels as it is.

```
overhead: usize = 7
```

How many bytes a frame has more than its message. Two of them belong to the caller.

```
type Reader<room: usize>: record {
    message: Bounded<u8, room>
    sum: Check::Sum
    held: u32
    count: u8
    left: u8
    has_begun: bool
    is_long: bool
}
```

room is the longest frame in bytes, up to 128. message is whole after open and remove_two, until the
next byte is received. Zeroed memory is a reader that waits for its first frame.

```
clear(change reader: Reader<room>) = none
```

Forgets the bytes of a frame that is not over.

```
write(change line: Bounded<u8, space>, message: [u8; ..128], first: Mark, last: Mark) = bool
```

Adds a message and two bytes of the caller to a line as one frame. Gives false, and adds nothing,
when the line has no room.

```
receive(change reader: Reader<room>, byte: untrusted u8) = bool
```

Takes one byte from the line. Gives true when it ends a frame, which open then checks.

```
open(reader: Reader<room>) = bool
```

Tells whether a frame that is over arrived whole.

```
remove_two(change reader: Reader<room>) = (u8, u8)
```

Takes the two bytes of the caller off the end of a message that open has checked. Gives zeros when
the message has fewer than two.

## Large things

### Link::Parcel

Carries something larger than memory to another board in pieces, such as a firmware update (OTA).

```
type Progress: choice -> u8 {
    Empty
    Offered
    OnTheWay
    Delivered
    Declined
}
```

Delivered means that the other board has all of it, and that its sum is right. Declined means that
the other board does not want it.

```
type Sender: record {
    name: u32
    size: u32
    sum: u32
    next: u32
    progress: Progress
    is_due: bool
    offered_at: Time::Moment
    patience: Time::Span
}
```

The board that sends. Two parcels with one name have to hold the same bytes. next is the place of
the next piece.

```
type Taker: record {
    name: u32
    size: u32
    sum: u32
    got: u32
    got_sum: u32
    coming: u32
    coming_sum: u32
    is_whole: bool
    is_declined: bool
    owes: Owed
}
```

The board that takes. Keep it through a reset, together with the pieces, and the parcel goes on from
got. Call clear when a reset may have lost pieces.

```
type Owed: choice -> u8 {
    NoAnswer
    OwesPlace
    OwesRefusal
}
```

```
type Arrival: choice -> u8 {
    NoParcel
    NewParcel: u32
    Piece: u32
    Whole
    Broken
}
```

NewParcel gives a size in bytes. Piece gives the place of the bytes in the message, so write them
there and call finish_writing. After Broken the sum was wrong, and the parcel starts again.

```
make_sum(size: u32, read: (u32) -> u8) = u32
```

The sum of a parcel, which offer needs. read gives the byte at a place.

```
offer(change sender: Sender, name: u32, size: u32, sum: u32, patience: Time::Span) = none
```

size is in bytes. The parcel is offered again every patience milliseconds until the other board
answers.

```
renew(change sender: Sender) = none
```

Call it each time the link has opened, so the other board is asked how much it has.

```
is_under_way(sender: Sender) = bool
```

```
transmit(
    change sender: Sender,
    change message: Bounded<u8, room>,
    now: Time::Moment,
    read: (u32) -> u8,
) = bool
```

Gives true when it has put something to send into the message. read gives the byte at a place. Call
it only when the message can go out now, because the next call gives the next piece.

```
hear(change sender: Sender, change message: Bounded<u8, room>) = bool
```

Gives true when the message was an answer about a parcel, and leaves it empty. Any other message
stays as it is.

```
clear(change taker: Taker) = none
```

Forgets the parcel that was under way, on the board that takes.

```
hear_piece(change taker: Taker, change message: Bounded<u8, room>) = Arrival
```

Send what reply gives afterwards. An offer, or a piece that was not taken, leaves the message empty.
A message about no parcel stays as it is.

```
finish_writing(change taker: Taker) = Arrival
```

Call it when the last piece has been written. Gives Whole or Broken after the last one of all. A
piece that a reset cut off before this comes again.

```
decline(change taker: Taker) = none
```

Refuses the parcel that was offered, also when it is offered again, until clear.

```
reply(change taker: Taker, change message: Bounded<u8, room>) = bool
```

Gives true when it has put an answer into the message. Call it only when the message can go out now.

## Secrets

### Link::Seal

Seals messages between two boards with a secret, against readers, forgers and repeats (AEAD).

```
type Start: record {
    mark: [u8; 16]
}
```

What tells one start of a board from every other one. It serves one session.

```
type Session: record {
    root: HKDF::Root
    board: Link::Board
    other_board: Link::Board
    sender: Keys::Sender
    taker: Keys::Taker
    talk: Meeting::Talk
    greeted_at: Time::Moment
    refused: u32
}
```

One end of a sealed talk, with its keys. A copy would use its numbers again, so it has one owner.
refused counts messages that were not genuine.

```
type Outcome: choice -> u8 {
    Sealed
    NotMet
    NoRoom
    NoNumber
}
```

NotMet means that the other board could not open the message yet. NoNumber means that this start has
sealed 4,294,967,295 messages, and a new session has to begin.

```
type Content: choice -> u8 {
    Message
    Update
    Greeting
    Refused
}
```

Message and Update leave the message without its seal. Refused means that it was false, damaged or
old, and leaves it empty.

```
patience: Time::Span = 10_000
```

The milliseconds before a board asks again when they have not met or a message was refused. So many
false messages bring one greeting.

```
draw(change source: Random::Source) = Maybe<Start>
```

Draws the mark of a start. Gives Nothing when the source needs a new seed first.

```
draw_counted(change source: Random::Source, take number: Counters::Number) = Maybe<Start>
```

Draws a mark from random bytes and a stored counter together. It repeats only when the noise repeats
and the counter is lost as well.

```
count(take number: Counters::Number) = Start
```

Makes a mark from a stored counter, on a board with no source of random bytes. A spare board, or one
that lost its counter, needs another secret, because it would use the old numbers again.

```
find_mark(take start: Start) = [u8; 16]
```

Ends a start and gives its mark, for a talk between more than two boards.

```
begin(
    root: HKDF::Root,
    board: Link::Board,
    other_board: Link::Board,
    take start: Start,
    now: Time::Moment,
) = Maybe<Session>
```

Call it in on start, which runs again after a fault, with a new start each time. Gives Nothing when
both boards have one number.

```
close(take session: Session) = none
```

Erases the keys of a session that is over.

```
renew(change session: Session) = none
```

Call it each time the link has opened. Messages that were sealed before are refused.

```
is_met(session: Session) = bool
```

Tells whether messages can be sealed for the other board. They are refused when an attacker has
played an old question, until the boards have greeted again.

```
needs_greeting(session: Session, now: Time::Moment) = bool
```

Tells whether greet has something to do.

```
find_sleep_time(session: Session, now: Time::Moment) = Time::Span
```

How long needs_greeting stays false when no message comes.

```
greet(change session: Session, now: Time::Moment, change message: Bounded<u8, room>) = Outcome
```

Makes a message the greeting of this board, for Link::send. The build stops when the message has
less room than 41 bytes.

```
seal(change session: Session, change message: Bounded<u8, room>) = Outcome
```

Seals a message in place for Link::send, and makes it 21 bytes longer. Send the messages in the
order of sealing.

```
seal_update(change session: Session, change message: Bounded<u8, room>) = Outcome
```

Seals a message in place for Link::update, and makes it 21 bytes longer.

```
open(change session: Session, change message: Bounded<u8, room>) = Content
```

Opens a sealed message in place and says what it was.
