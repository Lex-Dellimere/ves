# Guide to Link

Longer explanations to the modules in `docs/link.md`.

## Link

Link carries messages between two boards over a line that loses and damages bytes. The line must keep bytes in order, as a serial line does. While both boards stay up, every message given to `send` arrives once and in order. When one of them starts again, the other learns of it.

A reactor gives each byte that arrives to `receive`, and puts what `transmit` gives on the line.

```mermaid
sequenceDiagram
    participant Rover
    participant Arm
    Rover->>Arm: greeting with the run of the rover, which knows nobody
    Arm->>Rover: greeting with the run of the arm, sent at the same time
    Rover->>Arm: greeting that names the run of the arm
    Note right of Arm: receive gives Opened
    Arm->>Rover: greeting that names the run of the rover
    Note left of Rover: receive gives Opened
    Rover->>Arm: message 0
    Arm->>Rover: receipt, message 1 is due
```

**Old frames.** Link carries no secret. Somebody who plays old frames again can make it lose or repeat a message without a word, or bring back an older update. Use Seal against that, and Command for what must be done once.

**Run.** A board that comes back with an earlier run is noticed while the other one stays up. A message can be lost without a word in two cases:

- Both boards come back with earlier runs at once.
- One board starts twice with the same run while frames of its first start are still on their way, or come again.

**Pace.** `patience` is the time before a message goes out again, and it doubles up to `longest`. It must be more than 0, since twice 0 is 0 and the link would then send a frame on every call. If `longest` is shorter than the way of a message there and back, the line fills with repeats, and a slow board falls behind more and more. A board that has heard nothing for three times `idle` greets the other one again.

**Opened.** It means that the other board remembers nothing of this one. Its number says how many messages from before may not have arrived. Messages that still wait are not among them, and arrive after it.

**Rooms.** A frame takes up to `room` bytes, from 14 to 128, and both boards use the same room. A greeting takes 14. A link keeps up to 31 messages.

**silence.** It counts up to 24 days, as long as `transmit` is called.

### How two boards find each other

A greeting names the run of its sender and the run of the other board that the sender knows.

- A board that knows nobody yet may hear its own run in a greeting. The other board can then know it from an earlier start with that run, so the board takes another run and is new to the other one.
- An open board that has to start over does the same, because the other one may be open already and would not learn of it.
- An open board does not start over for a greeting that names another run than its own, because the greeting may be an old frame. It asks the run that greeted, and starts over when that run names it.
- A question may be old as well, so nobody opens or starts over for one. It only gets an answer.
- When the numbers of the other board have not fitted for two idle times, the board starts the talk again.

### Numbers

Message numbers go from 0 to 62. At most 31 messages are on the way at once, so the 31 numbers from the one that is due on are new, and the 31 before it are repeats.

## Link::Frame

A frame ends in a zero and holds no other zero. It is 7 bytes longer than its message:

- one byte in front, the distance to the first zero
- the message, in which each zero travels as the distance to the next zero
- two bytes of the caller, which are never zero
- three bytes of the check sum, each with its top bit set
- the zero at the end

The reader adds each byte to the sum and puts it in its place as it comes, so no byte takes long. It holds the last three bytes back, because they are the sum when the frame ends.

**What the check sum finds.** In a frame of up to 127 bytes and its ending zero, which is the longest that Link sends, it finds every error of up to 5 bits. It also finds every damaged stretch of up to 21 bits as they follow each other on a serial line. This holds while the zero at the end stays the only one. A damaged bit can make a zero in the middle, and then the frame counts as two. Each part passes by chance less than once in 2 million times. The part in front also passes when a message carries the right sum of its own first part.

## Link::Parcel

Parcel carries something larger than memory in pieces, such as a program image, a picture or a log. After a reset or a break it goes on from the last piece that arrived. The board that sends gives each byte when it is asked for. The board that takes writes each piece where it belongs. Neither holds more than one piece.

```mermaid
sequenceDiagram
    participant Sender
    participant Taker
    Sender->>Taker: offer with name, size and sum
    Note right of Taker: NewParcel, or it goes on from got
    Taker->>Sender: how much it has
    Sender->>Taker: piece
    Note right of Taker: write it, then call written
    Sender->>Taker: last piece
    Note right of Taker: Whole, or Broken and it starts again
    Taker->>Sender: it has all
```

**Old messages.** Parcel carries no secret. Where somebody may play old messages again, send it with Seal. An old answer can pass for a new one, and an old offer starts the parcel again.

**Pieces.** Write a piece in the reaction that hears it, and call `finish_writing` before the next one. A second piece that comes before `finish_writing` is not taken, and the board that sends goes on to the end before it offers the parcel again.

**Keeping a taker through a reset.** Taker holds a bool and a choice, so it can't stand in a region named `noinit`. Keep `name`, `size`, `sum`, `got`, `got_sum`, `is_whole` and `is_declined` as plain numbers. After a reset call `clear`, put these seven back, and wait for the offer. After a reset that may have lost pieces, call `clear` alone, or compare the store with `make_sum` before using it.

**The check sum.** It finds every error of up to 2 bits in up to 512 MB, and every damaged stretch of up to 32 bits.

## Link::Seal

Seal seals messages between two boards that share a secret, so that nobody else can read, change, forge or repeat them. It uses ChaCha20-Poly1305 with a key for each direction and each start.

Each start of a board draws a mark of 16 random bytes, and its key is made from the secret, the two board numbers and that mark. Nothing has to be stored, and no message meets an old number again: after a fault, on a spare board with the same secret, or on a board whose flash came back from a copy.

**How to use it:**

1. Call `begin` in `on start`, which runs again after a fault. The new mark makes a message from before the fault worthless, so nobody can deliver it a second time.
2. Call `renew` each time the link opens, and `greet` whenever `needs_greeting` says so.
3. Once `is_met` is true, give what `seal` makes to `Link::send`, and what `seal_update` makes to `Link::update`. Each of the two keeps its own order, and one may pass the other.
4. Seal a message only while the link is open, because one that was sealed for an earlier start of the other board is refused. Ask `Link::has_room` first, because a sealed message has used up its number.

```mermaid
sequenceDiagram
    participant Rover
    participant Arm
    Rover->>Arm: question with the mark and the ticket of the rover
    Arm->>Rover: greeting sealed for that ticket, with its own
    Note left of Rover: is_met
    Rover->>Arm: greeting sealed for the ticket of the arm
    Note right of Arm: is_met
    Rover->>Arm: message sealed for that ticket
```

**Tickets.** Each time a board begins to listen it gives out a ticket. A message counts only for the mark and the ticket that it was sealed for. A question may be a recording. So a board that has met the other one does not leave it for another mark, and a board that has met nobody seals nothing before the other one has answered its ticket.

**After a question.** A board that calls `renew` knows nobody until its question is answered, and refuses what comes before the answer. So the board that was asked gives false for `is_met`, and NotMet for `seal`, until it has greeted.

**What an attacker can still do.** Somebody who holds a message back can deliver it later, until a newer one arrives. Where an old command would do harm, put a time into it, or call `renew` from time to time. Messages that are on their way during a `renew` are refused, and nobody is told. The link can't tell that somebody took a message away. The answer of Command can. After an old question a board may seal messages for a ticket that has passed, and they are refused until the boards have greeted again.

**False messages.** A board that refused a message waits 10 seconds after its last greeting before it asks again. So somebody who sends false messages gets one greeting for many of them.

**Marks without random bytes.** `draw_counted` makes a mark from random bytes and a stored counter together. `count` makes one from the counter alone. One number serves one start, and then the secret belongs to these two physical boards. A spare board, or one that lost its counter, needs another secret.

**Numbers of boards.** All boards that share a secret need different numbers. Two pairs with the same numbers and one secret can hear each other, so give each set that you build its own secret.

**Numbers.** A start can seal 4,294,967,295 messages. At a hundred messages a second they last for a year and four months. The number is used up before the message is sealed, so a fault can only lose one.

**On the line.** A seal adds 21 bytes to the end of a message: four of the number, 16 of the tag, and one that says what the message is. A greeting is 41 bytes long. Its mark and its ticket are readable, and the seal covers them.
