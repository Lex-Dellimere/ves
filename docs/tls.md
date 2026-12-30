# TLS

TLS seals a stream from a board to a server after TLS 1.3, and knows the server by its public key or
by a shared secret. Nobody outside of this project has checked it yet. Its modules are in
`stdlib/tls`. What it checks and what it leaves out is in `docs/tls_guide.md`.

```
use Cable
use Crypto::Units::RP2350Noise
use MQTT
use Net::TCP
use Random::Keys
use Seeds
use TLS
use Talk
use Text::NumberText

noise: RP2350Noise::TRNG at 0x400F_0000

var cable_memory: Cable::Cable $ {
    zeroed
}

var talk_memory: Talk::Talk $ {
    zeroed
}

@function """
The temperature of the chip in tenths of a degree Celsius, from 64 samples. The sensor gives 706,000
microvolts at 27 degrees and 1,721 fewer for each degree more.
"""
measure(change converter: ADC in On) = i16 {
    total = for _ in 1..64, reduce total: u32 = 0 {
        when ADC::read(converter, 4) {
            Done(steps) -> total +| (validate(steps) & 0xFFF)
            Late -> total
        }
    }

    microvolts: u32 = clamp((total as u64) *| 3_300_000 / (64 * 4096), u32)
    above = clamp(microvolts, i32) -| 706_000

    clamp(270 - (above as i64) * 10 / 1721, i16)
}

@doc """
A board that is a network card for the laptop, and tells an MQTT broker there every two seconds how
warm its chip is. All of it is sealed by TLS 1.3, with a secret that both ends know.
"""
reactor Main {
    owns converter: ADC = adc
    owns device: RP2350Noise::TRNG = noise
    owns cable: Cable::Cable = cable_memory
    owns talk: Talk::Talk = talk_memory
    var client: TLS::Client = TLS::make_closed()
    var generator: Maybe<Keys::Generator> = Nothing

    on start {
        converter = ADC::start(converter)
        Cable::begin(cable)
        Talk::begin(talk)

        when Seeds::open_generator(device) {
            Some(opened) -> Seeds::keep(generator, opened)
            Nothing -> Log::info("the noise of the chip fails its tests, and is asked again")
        }
    }

    on every 2s {
        report(talk, measure(converter))
    }

    on every 1s {
        when exchange(generator, Nothing) {
            Some(source) -> Seeds::keep(generator, source)
            Nothing -> when Seeds::open_generator(device) {
                Some(opened) -> {
                    Log::info("the noise of the chip passes its tests")
                    Seeds::keep(generator, opened)
                }
                Nothing -> none
            }
        }
    }

    on every 1ms {
        now = wrap(Bare::time_now() / 1_000_000, u32)
        Cable::take_frames(cable, talk.stream, now)

        when exchange(generator, Nothing) {
            Some(source) -> {
                var held = source
                Talk::keep_open(talk, client, held, now)
                Seeds::keep(generator, held)
            }
            Nothing -> none
        }

        Talk::go_on(talk, client, now)

        for _ in 1..4 {
            var packet: Bounded<u8, 1500> = Bounded()

            when Cable::can_send(cable) and TCP::transmit(talk.stream, cable.host, now, packet) {
                true -> Cable::send(cable, packet, now)
                false -> ret
            }
        }
    } $ {
        overrun drop
    }
}

@function """
Writes a temperature such as 27.1 and gives it to the broker. As long as an older one waits, the new
one is left out, so after a cut of the line the newest comes at once.
"""
report(change talk: Talk::Talk, tenths: i16) = none {
    when MQTT::count_waiting(talk.broker) {
        0 -> none
        _ -> ret
    }

    var words: Bounded<u8, 32> = Bounded()

    when tenths < 0 {
        true -> Bounded::append(words, 0x2D)
        false -> none
    }

    signed: i32 = tenths
    size: u32 = clamp(max([signed, 0 - signed]), u32)
    put(words, NumberText::from_u64(size / 10))
    put(words, ".")
    put(words, NumberText::from_u64(size % 10))

    _ = MQTT::publish(talk.broker, "board/temperature", words, AtLeastOnce, true)
}

put(change list: Bounded<u8, 32>, words: [u8; ..32]) = none {
    when length(list) + length(words) <= 32 {
        true -> Bounded::append_all(list, words)
        false -> none
    }
}
```

## Reference

### TLS

A client for TLS 1.3 (RFC 8446) over any stream. It knows the server by a public key or a secret.

```
type Stage: choice -> u8 {
    Greeting
    Choosing
    Naming
    Proving
    Ending
    Open
    Over
}
```

Which message of the server comes next.

```
type Proof: choice -> u8 {
    ByKey: Signature::Key
    BySecret
}
```

How the server proves who it is. The client reads no certificate, so it checks no chain, no name and
no date. The shared secret itself goes to open_by_secret only.

```
type Debt: record {
    has_certificate: bool
    has_finish: bool
    has_new_keys: bool
    asks_for_keys: bool
    has_alert: bool
    alert: u8
}
```

What the client has to send by itself, in this order. asks_for_keys goes with the new keys and wants
some of the server too. alert is a number of RFC 8446, 6.

```
type Trouble: choice -> u8 {
    NoTrouble
    NoAgreement
    NotProven
    Damaged
    TooLong
    Unexpected
    Refused
}
```

Why a stream ended early. NotProven: this is not the server that you want. Refused: refusal is the
number of the cause, and before Opened anybody on the way may have sent it.

```
type News: choice -> u8 {
    NoNews
    Opened
    Arrived
    Ended
    Broken
}
```

Opened: messages may go out. Arrived: buffer.body holds a message, which the next byte clears.
Ended: the server sends nothing more. Broken: trouble says why, and the stream has to end.

```
type Client: record {
    stage: Stage
    proof: Proof
    own_key: X25519::PrivateKey
    root: HKDF::Root
    sender: Traffic::Traffic
    taker: Traffic::Traffic
    transcript: SHA256::Hasher
    message: Message::Message
    digest: SHA256::Digest
    own_proof: SHA256::Digest
    debt: Debt
    trouble: Trouble
    refusal: u8
    most: usize
    protocol: Bounded<u8, 32>
    has_protocol: bool
    has_asked: bool
    has_keys: bool
    has_ended: bool
}
```

root is the newest secret that both ends have, and most the longest message for one record.
has_protocol says that the server agreed to the protocol of the wish. Many servers name none.

```
no_debt: Debt = Debt {
    has_certificate = false,
    has_finish = false,
    has_new_keys = false,
    asks_for_keys = false,
    has_alert = false,
    alert = 0,
}
```

```
overhead: usize = 22
```

How many bytes a record has more than its message.

```
open_by_key(
    change client: Client,
    take seeds: Secrets::Held<u8, 64>,
    wish: Hello::Wish,
    key: Signature::Key,
    change line: Bounded<u8, room>,
) = bool ? room >= 600
```

Begins with a server that has this public key, and writes the first record into a line. seeds are 64
new random bytes, whose first half nobody else may see. A wish for a secret gives false.

```
open_by_secret(
    change client: Client,
    take seeds: Secrets::Held<u8, 64>,
    wish: Hello::Wish,
    shared: secret [u8; ..64],
    change line: Bounded<u8, room>,
) = bool ? room >= 600
```

Begins with a server that has the same secret, which wish.secret_name names. Fewer than 16 bytes
give false, and so do bytes that are all the same, as in memory where nobody has put any.

```
make_closed() = Client
```

A client without a server, which a program holds until it opens one.

```
make_no_key() = X25519::PrivateKey
```

```
make_no_root() = HKDF::Root
```

A root that stands where no secret is yet.

```
forget(take client: Client) = none
```

Erases all secrets of a stream that is over.

```
receive(change client: Client, change buffer: Buffer::Buffer<room>, byte: untrusted u8) = News
```

Reads the next byte of the stream.

```
transmit(change client: Client, change line: Bounded<u8, room>) = bool ? room >= 80
```

Adds a record that the client owes to a line with 80 free bytes, and says whether there was one.
Call it after each news until it gives false. With the last record it erases the last keys.

```
send(change client: Client, message: [u8; ..16_384], change line: Bounded<u8, room>) = bool
```

Adds a message to a line as one record, which has 22 bytes more. Gives false before the stream is
open, while transmit has something, and without room.

```
end(change client: Client) = none
```

Says that this end sends nothing more. transmit gives the record for that. A stream that ends
without one from the server may have been cut by somebody else.

### TLS::Pipe

Stands between a stream and a client, so that no record is lost when the stream has no room.

```
type Pipe<room: Buffer::Room, space: Space>: record {
    coming: Bounded<u8, 256>
    read: usize
    buffer: Buffer::Buffer<room>
    going: Bounded<u8, space>
}
```

The program reads the stream into coming, and writes all of going to it at once, so the stream needs
as much room. A record of the server has up to room bytes, and one of the client space.

```
type Space: usize ? 600..20_000
```

```
clear(change pipe: Pipe<room, space>) = none
```

Empties the pipe and erases the last message in it. Call it before and after each talk.

```
go_on(change client: TLS::Client, change pipe: Pipe<room, space>) = TLS::News
```

Goes on with the bytes that have come, up to the next news. After Arrived read the message in
pipe.buffer.body, and call this again until it gives NoNews.

```
send(
    change client: TLS::Client,
    change pipe: Pipe<room, space>,
    message: [u8; ..16_384],
) = bool
```

Seals a message into going. Gives false, and changes nothing, before the stream is open, after its
end, or when going has no room for the message until the stream has taken what waits there.

### TLS::Hello

Writes the first message of a client (RFC 8446, 4.1.2), as a whole record.

```
type Wish: record {
    name: Bounded<u8, 255>
    protocol: Bounded<u8, 32>
    secret_name: Bounded<u8, 64>
    most: u16
}
```

name is that of the server, protocol what the stream carries, such as mqtt, and secret_name that of
a shared secret. Each may be empty. most is the longest message that a record may bring.

```
front_size: usize = 5
```

The bytes of a record before its content.

```
chacha_20_poly_1305: u16 = 0x1303
```

```
x_25519: u16 = 0x001D
```

```
ed_25519: u16 = 0x0807
```

```
ecdsa_p_256: u16 = 0x0403
```

```
write(change line: Bounded<u8, room>, wish: Wish, random: [u8; 32], share: [u8; 32]) = bool
```

Writes the hello into a line. Gives false without room for all of it.

```
prove(change line: Bounded<u8, room>, root: HKDF::Root) = none
```

Puts the proof of a shared secret in its place. It covers all that stands before the proofs (RFC
8446, 4.2.11.2).

### TLS::Signature

How a server proves that it has the private half of a key (RFC 8446, 4.4.3).

```
type Key: choice -> u8 {
    OfEd25519: [u8; 32]
    OfP256: P256Keys::PublicKey
}
```

The public key of a server.

```
is_right(key: Key, message: [u8; ..256], digest: SHA256::Digest) = bool
```

Tells whether a message holds a signature of this key over the digest.
