# MQTT

MQTT brings the values of a board to a broker and takes commands from it. It speaks MQTT 3.1.1 over
TCP, TLS or a modem on a serial line. Its modules are in `stdlib/mqtt`. Longer explanations are in
`docs/mqtt_guide.md`.

```
use Linux::Handles
use Linux::Sockets
use Linux::Sockets::Sleep
use MQTT

var client_memory: MQTT::Client<256, 40> $ {
    zeroed
}

var stream_memory: Sockets::Stream<256> $ {
    zeroed
}

put(change list: Bounded<u8, n>, text: [u8; ..256]) = none {
    for letter in text {
        when length(list) < n {
            true -> Bounded::append(list, letter)
            false -> none
        }
    }
}

@function """
Answers a message on alph/ask with the same words on alph/answer.
"""
answer(change client: MQTT::Client<256, 40>) = none {
    var words: Bounded<u8, 128> = Bounded()
    put(words, "you said ")
    put(words, client.reader.body)

    when MQTT::publish(client, "alph/answer", words, AtLeastOnce, false) {
        Kept -> none
        _ -> MQTT::put_back(client)
    }
}

@function """
Sleeps until the broker sends something, for half a second at most.
"""
sleep(stream: Sockets::Stream<256>) = none {
    var list: Bounded<Handles::Watched, 32> = Bounded()
    Sleep::add_stream(list, stream, true)
    Handles::wait_for_any(list, 500)
}

@doc """
Joins the MQTT broker whose address is the first argument, such as 127.0.0.1:1883, and answers what
others say on alph/ask. When the connection is cut, it comes back once a second.
"""
reactor Main {
    owns given: Arguments = arguments
    owns client: MQTT::Client<256, 40> = client_memory
    owns stream: Sockets::Stream<256> = stream_memory
    var address: Maybe<Sockets::Address> = Nothing
    var is_greeted: bool = false

    on start {
        MQTT::open(client, 20)
        _ = MQTT::subscribe(client, "alph/ask", AtLeastOnce)
        Sockets::clear(stream)
        var text: Bounded<u8, 64> = Bounded()
        _ = Linux::argument(given, 1, text)
        address = Sockets::read_address(text)

        when address {
            Some(_) -> none
            Nothing -> {
                Log::info("give the address of a broker, such as 127.0.0.1:1883")
                Linux::exit(1)
            }
        }
    }

    on every 1s {
        when (Sockets::update_stage(stream), address) {
            (Closed, Some(broker)) -> {
                is_greeted = false
                Sockets::open(stream, broker)
            }
            _ -> none
        }
    }

    on every 1ms {
        now = wrap(Linux::time_now() / 1_000_000, u32)

        when Sockets::update_stage(stream) {
            Open -> none
            _ -> {
                sleep(stream)

                ret
            }
        }

        when is_greeted {
            true -> none
            false -> is_greeted = MQTT::begin(client, MQTT::make_card("alph-answer"), now)
        }

        var bytes: Bounded<u8, 512> = Bounded()
        _ = Sockets::read(stream, bytes)

        for byte in bytes {
            when MQTT::receive(client, byte, now) {
                Joined(_) -> Log::info("joined")
                Subscribed(_) -> Log::info("listening")
                Message -> answer(client)
                Refused(reason) -> Log::info("the broker refused, reason {reason}")
                _ -> none
            }
        }

        var line: Bounded<u8, 256> = Bounded()

        when Sockets::is_free(stream) and MQTT::transmit(client, now, line) {
            true -> {
                _ = Sockets::write(stream, line)
            }
            false -> sleep(stream)
        }

        when MQTT::is_lost(client, now) or Sockets::has_ended(stream) {
            true -> Sockets::cut(stream)
            false -> none
        }
    } $ {
        overrun drop
    }
}
```

## Reference

### MQTT

Sends messages to an MQTT 3.1.1 broker and gets those of others, over any line that keeps the order.

```
type Quality: choice -> u8 {
    AtMostOnce
    AtLeastOnce
}
```

AtMostOnce goes out one time and may be lost. AtLeastOnce goes out again after each cut of the line,
until the broker confirms it, and may come twice.

```
type Outcome: choice -> u8 {
    Kept
    Full
    TooLong
    BadTopic
}
```

BadTopic is one that MQTT forbids: an empty one, one with a zero or with bytes that are no UTF-8, a
message for a topic with + or #, and a wish with one of them beside a letter.

```
type News: choice -> u8 {
    NoNews
    Joined: bool
    Refused: u8
    Message
    Missed
    Delivered: u16
    Subscribed: bool
    Broken
}
```

Joined says whether the broker still knew the client. The bytes of a Message are in reader.body
until the next byte. Subscribed says whether the broker took all wishes as they are.

```
type Stage: choice -> u8 {
    Closed
    Knocking
    Open
}
```

```
type Client<room: usize, kept: usize>: record {
    reader: Reader::Reader<room>
    stage: Stage
    hello: Bounded<u8, room>
    outbox: Outbox::Outbox<room, kept>
    wishes: Wishes::Wishes<room>
    receipts: Receipts::Receipts
    timer: Timer::Timer
    last_number: u16
}
```

A client whose packets have up to room bytes, and which keeps up to kept of them until the broker
confirms them.

```
type Card: record {
    name: Bounded<u8, 32>
    user: Bounded<u8, 32>
    password: Bounded<u8, 64>
    last_topic: Bounded<u8, 64>
    last_words: Bounded<u8, 64>
}
```

Who the client is, where each client of a broker has another name. An empty user stands for none.
The broker sends last_words to last_topic when the client goes quiet.

```
type KeepAlive: u16 ? 2..32_000
```

A time in seconds, up to 9 hours.

```
make_card(name: [u8; ..32]) = Card
```

```
add_password(card: Card, user: [u8; ..32], password: [u8; ..64]) = Card
```

```
add_last_words(card: Card, topic: [u8; ..64], words: [u8; ..64]) = Card
```

Gives the card with the message that the broker sends to a topic when the client goes quiet.

```
open(change client: Client<room, kept>, keep_alive: KeepAlive) = none
```

Empties the client. keep_alive is the time after which the broker takes a quiet client for gone. The
client sends something at least every half of it.

```
begin(change client: Client<room, kept>, card: Card, now: Time::Moment) = bool
```

Greets the broker. Call it each time that the line is new. Gives false when the card has no name, a
wrong topic, something else than text, or no room in a packet.

```
has_room(client: Client<room, kept>) = bool
```

```
count_waiting(client: Client<room, kept>) = usize
```

How many packets the broker has not confirmed yet, or that have not gone out.

```
publish(
    change client: Client<room, kept>,
    topic: [u8; ..256],
    message: [u8; ..16_000],
    quality: Quality,
    is_kept_there: bool,
) = Outcome
```

Sends a message to everybody who has subscribed to its topic. The broker keeps the last message that
is_kept_there for those who come later.

```
take_number(change client: Client<room, kept>) = u16
```

Takes the number for the next packet, which is never 0 and never one that still waits for an answer
(MQTT 3.1.1, 2.3.1).

```
subscribe(change client: Client<room, kept>, topic: [u8; ..256], quality: Quality) = Outcome
```

Asks for all messages to a topic, where + stands for one part between two slashes and # for all that
follows. The client keeps its wishes. Full means that all of them don't fit in a packet.

```
receive(change client: Client<room, kept>, byte: untrusted u8, now: Time::Moment) = News
```

Takes one byte from the line and says what it brought. The client confirms a message that comes,
unless the program calls put_back. After Broken and Refused the line is of no use.

```
put_back(change client: Client<room, kept>) = none
```

Leaves the message that came last without an answer, and takes no other one on this line, so their
order stays. A message that was sent AtMostOnce does not come again.

```
transmit(
    change client: Client<room, kept>,
    now: Time::Moment,
    change line: Bounded<u8, space>,
) = bool
```

Adds the next packet that is due to a line, when that has room free bytes. Gives true when it added
one. Call it until it gives false, and at least once a second.

```
is_open(client: Client<room, kept>) = bool
```

```
is_lost(client: Client<room, kept>, now: Time::Moment) = bool
```

Tells whether the client needs a new line and another begin: it never began, the broker is gone or
has refused it, or a message has to come again and all others are confirmed.

```
leave(change client: Client<room, kept>, change line: Bounded<u8, space>) = none
```

Says goodbye, so the broker does not send the last words. The line needs two free bytes. Send it,
and close it.
