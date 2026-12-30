# Alph

Alph lets boards share work and heal. Its boards take over the duties of one that falls silent, do a
command once however often it arrives, and start their parts again in the right order after a fault.
It needs no computer beside them and no operating system. Its modules are in `stdlib/alph`. Longer
explanations are in `docs/alph_guide.md`.

```
use Alph::Cluster
use Alph::Cluster::Plan
use Alph::Startup

plan: [Plan::Duty<3>; 3] = [
    Plan::Duty { boards = [0, 1, 2], kind = Exclusive, load = 30 },
    Plan::Duty { boards = [1, 2, 0], kind = Shared, load = 50 },
    Plan::Duty { boards = [2, 0, 1], kind = Shared, load = 40 },
]

check Plan::find_worst_load(plan, 3, 1) <= 100

pace: Cluster::Pace = Cluster::Pace { beat = 50, silence = 200, settle = 250, lease = 300 }

names: [[u8; 6]; 3] = ["motor ", "vision", "map   "]

var stores: [Cluster::Cluster<3, 3>; 3] $ {
    zeroed
}

@doc """
The starts of each board. On a chip it stands in the region noinit, which a reset leaves alone.
"""
var starts_store: [Startup::Starts; 3] $ {
    zeroed
}

show(change out: Stdout, boards: [Cluster::Cluster<3, 3>; 3], now: u32) = none {
    for duty in 0..2 {
        Linux::write_bytes(out, names[duty])

        for board in 0..2 {
            when Cluster::holds(boards[board], plan, duty, now) {
                true -> Linux::write(out, 0x30 + (board as u8))
                false -> Linux::write(out, 0x2E)
            }
        }

        Linux::write(out, 0x20)
    }

    Linux::write(out, 0x0A)
}

reactor Main {
    owns out: Stdout = stdout
    owns boards: [Cluster::Cluster<3, 3>; 3] = stores
    owns starts: [Startup::Starts; 3] = starts_store

    on start {
        for me in 0..2 {
            _ = Startup::begin(starts[me], 5, 1)
            Cluster::begin(boards[me], plan, me as u8, Startup::run(starts[me]), pace, 0)
        }

        for count in 1..3000 {
            now = count as u32

            for me in 0..2 {
                is_lost = me == 0 and now > 1500
                var packet: Bounded<u8, 32> = Bounded()

                when Cluster::transmit(boards[me], plan, now, packet) and not is_lost {
                    true -> for other in 0..2 {
                        when other == me {
                            true -> none
                            false -> {
                                _ = Cluster::hear(boards[other], packet, now)
                            }
                        }
                    }
                    false -> none
                }
            }

            when now % 1500 {
                0 -> show(out, boards, now)
                _ -> none
            }
        }

        Linux::exit(0)
    }
}
```

## Boards that share work

### Alph::Cluster

Lets a few small boards share their work by heartbeats, with no board that leads.

```
type Pace: record {
    beat: Time::Span
    silence: Time::Span
    settle: Time::Span
    lease: Time::Span
} ? (beat > 0 and beat <= 60_000 and silence >= beat * 3 and lease >= beat * 4 and
    lease <= beat * 15 and silence <= beat * 200)
```

A board is gone after silence, and back once it was heard for settle. Choose lease above twice the
longest delay of the line and two and a half beats, or an Exclusive duty comes and goes.

```
type Cluster<boards: Boards, duties: Duties>: record {
    me: u8
    start: Beat::Start
    beat: Time::Span
    silence: Time::Span
    settle: Time::Span
    lease: Time::Span
    started_at: Time::Moment
    has_beaten: bool
    beat_at: Time::Moment
    clock: u32
    knows_clock: bool
    number: u16
    offers: u16
    plan_sum: u16
    others_plan: u32
    jumps: u32
    twin_at: Time::Moment
    saw_twin: bool
    heard: [Others::Heard; boards]
    sent: [Votes::Sent; 16]
    sent_place: u8
    grants: [Votes::Promise; duties]
    votes: [[Votes::Promise; boards]; duties]
}
```

One board of a cluster. jumps counts beats whose clock was far ahead, and others_plan counts beats
from boards with another plan or pace.

```
type Boards: usize ? 2..8
```

```
begin(
    change cluster: Cluster<boards, duties>,
    plan: [Plan::Duty<places>; duties],
    me: u8,
    start: u32,
    pace: Pace,
    now: Time::Moment,
) = none
```

Give another start at each start of the board, as Startup counts them. The board offers every duty,
and takes none before it has listened for silence.

```
offer(change cluster: Cluster<boards, duties>, duty: usize, is_offered: bool) = none
```

Says whether this board can do a duty now. When it can't, the next board in the plan takes it.

```
hear(change cluster: Cluster<boards, duties>, packet: [u8; ..128], now: Time::Moment) = bool
```

Takes a packet from the line, and gives true when it was a beat of this cluster. Give it no packet
that this board sent, because a beat with its own number means that it has a twin.

```
has_twin(cluster: Cluster<boards, duties>, now: Time::Moment) = bool
```

Tells whether another board with the same number was heard lately. This board then does nothing and
offers nothing, since votes for the number would count for both.

```
is_newer_clock(clock: u32, other: u32) = bool
```

Tells whether one clock of the cluster is ahead of another. It wraps after some months, and half of
its range counts as ahead.

```
transmit(
    change cluster: Cluster<boards, duties>,
    plan: [Plan::Duty<places>; duties],
    now: Time::Moment,
    change packet: Bounded<u8, room>,
) = bool
```

Fills a packet with the next beat, and gives true when one is due. A board whose number is outside
the cluster says nothing and gets no duty.

```
count_bytes(boards: usize, duties: usize) = usize
```

How many bytes a beat takes.

```
holds(
    cluster: Cluster<boards, duties>,
    plan: [Plan::Duty<places>; duties],
    duty: usize,
    now: Time::Moment,
) = bool
```

Tells whether this board does a duty now. Ask it each time before you act, since the answer ends by
itself when the board is cut off.

```
is_here(cluster: Cluster<boards, duties>, board: usize, now: Time::Moment) = bool
```

Tells whether another board was heard lately, and for long enough without a gap.

```
find_sleep_time(cluster: Cluster<boards, duties>, now: Time::Moment) = Time::Span
```

How long transmit has nothing to send. The board may sleep that long, when a packet wakes it.

### Alph::Cluster::Plan

Who does what in a cluster. Every board has the same plan and works out the same answer from it.

```
type Kind: choice -> u8 {
    Shared
    Exclusive
}
```

Two boards may do a Shared duty for a moment. An Exclusive one never has two, and it needs the votes
of more than half of all boards, so nobody does it when too few are left.

```
type Duty<places: usize>: record {
    boards: [u8; places]
    kind: Kind
    load: u8
}
```

boards lists who can do the duty, the first choice first, and repeats one when there are fewer. load
is how much of a board it takes, in percent.

```
type Boards: u8
```

One bit for each board of a set.

```
nobody: u8 = 255
```

```
has(set: Boards, board: u8) = bool
```

```
make_set(board: u8) = Boards
```

```
count(set: Boards) = u8
```

```
find_majority(boards: u8) = u8
```

The votes that are more than half.

```
find_holder(duty: Duty<places>, able: Boards) = u8
```

The first board of a duty that is in a set, or 255 for nobody.

```
find_worst_load(
    duties: [Duty<places>; ..16],
    boards: u8,
    failures: u8,
) = u32 ? boards >= 1 and boards <= 8
```

The highest load of a board in percent, over every set of up to failures lost boards, or 1000 when a
duty has no board left. Put it into a check line, which then stops the build.

### Alph::Cluster::Notes

Small notes on the duties of a cluster, so the next board goes on where the last one stood.

```
type Note<size: usize>: record {
    term: u32
    count: u16
    board: u8
    start: Beat::Start
    is_held: bool
    is_mine: bool
    is_due: bool
    is_asked: bool
    sent_at: Time::Moment
    bytes: Bounded<u8, size>
}
```

The last note on a duty. term is the clock of the cluster when its board took the duty, and count
grows with each change. is_mine says that this board has held the duty ever since.

```
type Notes<duties: usize, size: usize>: record {
    notes: [Note<size>; duties]
    turn: usize
}
```

A note of up to size bytes for each duty. turn is the duty whose note may go out first.

```
front_size: usize = NoteBytes::front_size
```

The bytes that a packet has more than its note.

```
clear(change notes: Notes<duties, size>) = none
```

```
write(
    change notes: Notes<duties, size>,
    cluster: Cluster::Cluster<boards, duties>,
    plan: [Plan::Duty<places>; duties],
    duty: usize,
    bytes: [u8; ..128],
    now: Time::Moment,
) = bool
```

Writes the note of a duty that this board holds. Gives false, and changes nothing, when it does not
hold the duty or the note is too long.

```
read(notes: Notes<duties, size>, duty: usize) = Bounded<u8, size> ? duty < duties
```

The last note on a duty that this board knows. It is empty when nobody has written one.

```
transmit(
    change notes: Notes<duties, size>,
    cluster: Cluster::Cluster<boards, duties>,
    plan: [Plan::Duty<places>; duties],
    now: Time::Moment,
    change packet: Bounded<u8, room>,
) = bool
```

Fills a packet with a note that is due, and gives true when there is one. Call it at least once in
each beat, because it also notices that a duty has gone to another board.

```
hear(
    change notes: Notes<duties, size>,
    cluster: Cluster::Cluster<boards, duties>,
    packet: [u8; ..128],
) = bool
```

Takes a packet from the line. Gives true when it was a note of this cluster.

### Alph::Cluster::Work

A large job in pieces that any board of a cluster can do, so that every board ends with all results.

```
type Work<pieces: Pieces, size: usize>: record {
    job: u16
    count: usize
    has: [Plan::Boards; pieces]
    results: [[u8; size]; pieces]
    told_at: Time::Moment
    has_told_list: bool
    list_from: usize
    place: usize
}
```

A job with a result of size bytes for each piece. has holds for each piece the boards that have its
result.

```
begin(
    change work: Work<pieces, size>,
    job: u16,
    count: usize,
    now: Time::Moment,
) = none ? count <= pieces
```

Starts a job of count pieces. All boards give it the same number. Count the jobs up, since a late
packet of an earlier job with this number would bring its results into this one.

```
is_over(work: Work<pieces, size>, cluster: Cluster::Cluster<boards, duties>) = bool
```

Tells whether this board has every result.

```
choose(
    work: Work<pieces, size>,
    cluster: Cluster::Cluster<boards, duties>,
    now: Time::Moment,
) = Maybe<usize>
```

The piece that this board should do next, or Nothing when every piece has a result somewhere.

```
finish(
    change work: Work<pieces, size>,
    cluster: Cluster::Cluster<boards, duties>,
    piece: usize,
    result: [u8; size],
) = none
```

Keeps the result of a piece of the present job that this board has done.

```
transmit(
    change work: Work<pieces, size>,
    cluster: Cluster::Cluster<boards, duties>,
    now: Time::Moment,
    change packet: Bounded<u8, room>,
) = bool
```

Fills a packet with a result that some board lacks, or once in each beat with the list of those that
this board has. Gives false when there is nothing to tell.

```
hear(
    change work: Work<pieces, size>,
    cluster: Cluster::Cluster<boards, duties>,
    packet: [u8; ..128],
) = bool
```

Takes a packet from the line. Gives true when it was about this job.

### Alph::Cluster::Ring

Seals the packets of a cluster, so nobody without its secret can speak in it, read or repeat it.

```
type Ring<boards: usize>: record {
    root: HKDF::Root
    sender: Keys::Sender
    me: u8
    others: [RingGreeting::Other; boards]
    asks_all: bool
    asked_at: Time::Moment
    refused: u32
}
```

The secret side of one board. It can't be copied. refused counts packets that were false, old or
from a start that has not said hello.

```
type Content: choice -> u8 {
    Packet
    Greeting
    Refused
}
```

Packet leaves the packet as it was before it was sealed. The other two leave it empty.

```
hello_size: usize = 43
```

The bytes of a hello, the longest packet of the ring itself.

```
begin(
    root: HKDF::Root,
    me: u8,
    take start: Seal::Start,
    like: Cluster::Cluster<boards, duties>,
) = Ring<boards>
```

Call it in on start, with the number that the board has in the cluster. It asks for the others at
once.

```
close(take ring: Ring<boards>) = none
```

Erases the keys of a ring.

```
seal(change ring: Ring<boards>, change packet: Bounded<u8, room>) = bool
```

Seals a packet of the cluster in place, 22 bytes longer. Gives false, and leaves the packet empty,
when it has no room or this start has used up its numbers.

```
transmit(
    change ring: Ring<boards>,
    cluster: Cluster::Cluster<boards, duties>,
    now: Time::Moment,
    change packet: Bounded<u8, room>,
) = bool
```

Fills a packet with a hello or a question that is due, and gives true when there is one. Send it as
it is.

```
open(
    change ring: Ring<boards>,
    cluster: Cluster::Cluster<boards, duties>,
    change packet: Bounded<u8, room>,
) = Content
```

Opens a packet from the line in place. Give a Packet to Cluster, Notes and Work.

## Commands

### Alph::Command

Asks another board to do something once, also when either resets: a remote procedure call (RPC).

```
answer_size: usize = 15
```

How many bytes an answer of the library itself takes. One of the program has 9 more than its own.

```
type Stage: choice -> u8 {
    Idle
    Due
    Asked
}
```

```
type Asker<room: usize>: record {
    run: u16
    number: u16
    mark: u32
    is_sure: bool
    is_out: bool
    command: Bounded<u8, room>
    stage: Stage
    asked_at: Time::Moment
    patience: Time::Span
}
```

The board that asks. room is the longest message in bytes, and a command has 9 fewer. is_sure says
that the other board has told its standing, and is_out that the command may have been done.

```
type Given: choice -> u8 {
    Taken
    UnderWay
    TooLong
}
```

An asker has one command under way at a time.

```
type Reply: choice -> u8 {
    NoReply
    Answered
    InDoubt
    Refused
}
```

Answered leaves the answer in the message. InDoubt means that the command may have been done.
Refused means that the other board does not know the ticket any more, and will not do it.

```
type Task: choice -> u8 {
    NoTask
    Act: Once::Ticket
    Answer
}
```

For Act, the command is what is left of the message. For Answer, the message holds the answer to
send back.

```
open(change asker: Asker<room>, run: Link::Run, patience: Time::Span) = none
```

Call it in on start, with another run at each start. A command with no answer goes again after
patience, so choose it well above the longest wait of the link.

```
ask(change asker: Asker<room>, command: [u8; ..128]) = Given
```

```
transmit(
    change asker: Asker<room>,
    change message: Bounded<u8, size>,
    now: Time::Moment,
) = bool
```

Gives true when it has put something to send into the message. The build stops when the message has
less room than the asker.

```
find_sleep_time(asker: Asker<room>, now: Time::Moment) = Time::Span
```

How long transmit has nothing to give.

```
renew(change asker: Asker<room>) = none
```

Call it each time the link has opened, because the other board may have started again. The command
under way then goes once more.

```
hear(change asker: Asker<room>, change message: Bounded<u8, size>) = Reply
```

Reads a message that may hold the answer. One that belongs to no command stays as it is, and every
other one but Answered leaves the message empty.

```
make_ticket(asker: Asker<room>) = Once::Ticket
```

The ticket of the command under way, or of the next one.

```
is_waiting(asker: Asker<room>) = bool
```

Tells whether a command is under way.

```
serve(
    change ledger: Once::Ledger<Bounded<u8, size>, kept>,
    change message: Bounded<u8, room>,
    store: (Once::Ledger<Bounded<u8, size>, kept>) -> bool,
) = Task
```

Reads a message that may hold a command, and leaves any other message as it is. store writes the
ledger as Once::ask says. For Act, do the command in a later reaction, and call finish.

```
finish(
    change ledger: Once::Ledger<Bounded<u8, size>, kept>,
    ticket: Once::Ticket,
    answer: Bounded<u8, size>,
    change message: Bounded<u8, room>,
) = bool
```

Makes a message the answer to send back. Gives false when the ledger no longer knows the command.
The build stops when the message has less room than the answer and 9 bytes.

### Alph::Command::Kept

Keeps a ledger of commands through a reset, in memory or in a journal in flash.

```
type Place<size: usize>: record {
    number: u16
    progress: u8
    count: u8
    bytes: [u8; size]
}
```

count is the length of the answer.

```
type Copy<places: usize, size: usize>: record {
    turn: u32
    sum: u32
    mark: u32
    run: u16
    gone: u16
    places: [Place<size>; places]
}
```

Holds plain numbers, since memory holds any bits after the power was off. The copy with the later
turn is the newer one.

```
type Ledger<places: usize, size: usize>: record {
    copies: [Copy<places, size>; 2]
}
```

Put it in a region named noinit. Answers have up to size bytes. What is in memory is lost with the
power.

```
save(
    change held: Ledger<places, size>,
    ledger: Once::Ledger<Bounded<u8, size>, places>,
) = bool
```

Writes the older copy first and then the other, so a reset always leaves one of them whole. Gives
true when both read back as they were written.

```
load(
    held: Ledger<places, size>,
    change ledger: Once::Ledger<Bounded<u8, size>, places>,
) = bool
```

A command that had started is in doubt then. Gives false when no copy is whole, and leaves the
ledger as it is. Then clear it with a new mark, and save it.

```
count_words_for(places: Packed::Places, size: Packed::AnswerSize) = usize
```

How many numbers pack needs for a ledger of so many places with answers of so many bytes.

```
pack(ledger: Once::Ledger<Bounded<u8, size>, places>, change words: [u32; count]) = none
```

Writes a ledger as plain numbers, for a journal in flash. The build stops when there are fewer of
them than count_words_for says.

```
unpack(
    words: [u32; count],
    found: Journal::Found,
    change ledger: Once::Ledger<Bounded<u8, size>, places>,
) = bool
```

found is the condition of the journal. Gives false when the last record is damaged, was never
written or has another form. Then clear the ledger with a new mark, and commit it.

### Alph::Once

Lets a command run at most once, however often it is asked for, so asking again is idempotent.

```
type Number: u16 ? 1..65535
```

```
type Mark: u32 ? 1..0xFFFF_FFFF
```

Tells a ledger from every other one, so no ledger may have had the same mark before, on any board
that may stand in for this one. draw_mark draws one.

```
type Ticket: record {
    run: Link::Run
    number: Number
    mark: u32
}
```

run is that of the board that asks, and number grows with each command. mark is that of the ledger
the ticket is for, or 0 when none is known yet.

```
type Standing: record {
    mark: u32
    run: u16
}
```

What a ledger says of itself. run is the last one that it served, or 0.

```
type Progress: choice -> u8 {
    Unused
    Started
    Finished
    CutOff
}
```

```
type Entry<A>: record {
    number: u16
    progress: Progress
    answer: A
}
```

```
type Ledger<A, kept: usize>: record {
    mark: u32
    run: u16
    gone: u16
    entries: [Entry<A>; kept]
}
```

Serves one board that asks. gone is the highest number that has left the ledger, or 0.

```
type Verdict<A>: choice -> u8 {
    Run
    Running
    Answered: A
    InDoubt
    Forgotten
    Busy
    Elsewhere: Standing
}
```

Carry the command out only for Run. InDoubt means that a reset cut it off. For Busy it may come
again later. Elsewhere means another ledger or a later run, and the standing goes back.

```
draw_mark(change source: Random::Source) = Maybe<Mark>
```

Gives Nothing when the source needs a new seed first.

```
clear(change ledger: Ledger<A, kept>, mark: Mark) = none
```

Forgets every command, for a ledger that is new or was lost.

```
find_standing(ledger: Ledger<A, kept>) = Standing
```

```
recover(change ledger: Ledger<A, kept>) = none
```

Marks the commands that a reset cut off. Call it in on start, on the ledger that was kept.

```
ask(
    change ledger: Ledger<A, kept>,
    ticket: Ticket,
    store: (Ledger<A, kept>) -> bool,
) = Verdict<A>
```

store writes the ledger where a reset leaves it, reads it back and tells whether it is there. When
it is not, nothing starts and the verdict is Busy. Act in a later reaction than ask.

```
finish(change ledger: Ledger<A, kept>, ticket: Ticket, answer: A) = bool
```

Gives false when the ledger no longer knows the command. Store the ledger again after this, or a
reset turns the answer into doubt.

```
make_next_ticket(ticket: Ticket) = Ticket
```

After the last number the next run follows. Send the same ticket again when no answer comes.

```
make_ticket_after(seen: u16, mark: u32) = Ticket
```

The first ticket of the run after another one.

## Healing

### Alph::Watch

Tells when something that must keep reporting goes quiet, as a monitor of heartbeats does.

```
type Watch: record {
    heard_at: Time::Moment
    patience: Time::Span
    is_quiet: bool
}
```

patience is the longest silence allowed, known as a timeout.

```
type Change: choice -> u8 {
    Unchanged
    WentQuiet
    CameBack
}
```

Each change is told once.

```
start(patience: Time::Span, now: Time::Moment) = Watch
```

Starting counts as a report.

```
hear(change watch: Watch, now: Time::Moment) = Change
```

Gives CameBack after a silence that was too long, also when look did not see it.

```
find_sleep_time(watch: Watch, now: Time::Moment) = Time::Span
```

How long look has nothing to tell when no report comes.

```
look(change watch: Watch, now: Time::Moment) = Change
```

Call it at least once in 24 days.

### Alph::Startup

Counts the starts of a board, and chooses a safe one when it is in a boot loop.

```
type Starts: record {
    run: u16
    failed: u8
    sum: u32
}
```

Keep it in memory that a reset leaves alone. The sum tells a true record from what memory holds
after the power was off.

```
type Mode: choice -> u8 {
    Normal
    Safe
}
```

A safe start runs only what the board needs to be reached and repaired.

```
begin(change starts: Starts, limit: u8, noise: u16) = Mode
```

Gives Safe after limit starts in a row without a settle. Call it once, before anything that can
fail. The count goes on from noise when the record was lost, so noise should differ each time.

```
settle(change starts: Starts) = none
```

Call it once the board has done its work for a while.

```
run(starts: Starts) = Link::Run
```

```
is_whole(starts: Starts) = bool
```

```
is_later(run: u16, other: u16) = bool
```

Runs start again from 1 after 65535, so a run is later when it is up to 32767 starts ahead.

```
count_on(run: u16) = Link::Run
```

1 comes after the last run, and no run is 0.

### Alph::Recovery

Stops and starts the parts of a system in the right order after a fault, as a supervisor does.

```
type Part: record {
    needs: u32
    limit: u8
    steady: Time::Span
    pause: Time::Span
    patience: Time::Span
}
```

needs has a bit for each earlier part that must run first. pause doubles with each failure, up to
steady. A part may take patience to start or to stop, and steady more to forget its failures.

```
type Stage: choice -> u8 {
    Down
    Starting
    Up
    Failing
    Stopping
}
```

```
type Step: choice -> u8 {
    Rest
    Start: u8
    Stop: u8
    ResetBoard: u8
}
```

The number is the part. ResetBoard names one that failed more than limit times, or did not stop.

```
type Condition: record {
    stage: Stage
    failures: u8
    since: Time::Moment
    failed_at: Time::Moment
    rest: Time::Span
    pause: Time::Span
}
```

rest is the wait that counts from failed_at, and pause is the one after the next failure.

```
type Plan<count: usize>: record {
    parts: [Part; count]
    conditions: [Condition; count]
    lost: Maybe<u8>
}
```

There are 32 parts at most. lost is the part that the board has to reset for.

```
is_ordered(parts: [Part; ..32]) = bool
```

Tells whether each part needs only earlier ones, so none need each other in a circle.

```
begin(change plan: Plan<count>, parts: [Part; count], now: Time::Moment) = bool
```

Takes the parts, all of them down. Gives false when they are not ordered, and then the plan is of no
use.

```
note_started(change plan: Plan<count>, part: u8) = none
```

```
note_stopped(change plan: Plan<count>, part: u8) = none
```

```
note_failed(change plan: Plan<count>, part: u8, now: Time::Moment) = none
```

The part stops, and so does every part that needs it.

```
choose_step(change plan: Plan<count>, now: Time::Moment) = Step
```

Call it until it gives Rest, and again after each report and every few milliseconds. ResetBoard
comes again on every call.

```
find_sleep_time(plan: Plan<count>, now: Time::Moment) = Time::Span
```

How long choose_step gives Rest when no report comes, or 0 when there is something to do.

```
is_up(plan: Plan<count>) = bool
```

## Time

### Time

Moments and spans in milliseconds.

```
type Moment: u32
```

A clock that counts milliseconds and never goes back. It wraps to 0 after 49 days, so compare two
moments with count_passed or is_over and never with < or >.

```
type Span: u32 ? 0..2_147_483_647
```

Milliseconds, up to 24 days.

```
count_passed(from: Moment, now: Moment) = u32
```

The elapsed milliseconds from one moment to a later one, and 0 for one that is a little ahead.

```
is_over(from: Moment, now: Moment, span: Span) = bool
```

```
count_left(from: Moment, now: Moment, span: Span) = Span
```

How much of a span is left, or 0 when it is over.

```
make_aged(from: Moment, now: Moment) = Moment
```

The same moment, or one that is 24 days old when it is older. Put it in the place of a moment that
is kept for longer, at least once in 24 days, or it looks new again after 49.
