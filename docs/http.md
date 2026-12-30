# HTTP

HTTP lets a board show a page in a browser, take a form from it, and ask other web servers. It runs
over TCP and TLS. Its modules are in `stdlib/http`. Longer explanations are in `docs/http_guide.md`.

```
use HTTP
use HTTP::WebServer
use Net::IP
use Net::IP::SLIP
use Net::TCP
use Page

var server_memory: WebServer::WebServer<4, 2048, 64> $ {
    zeroed
}

var question_memory: HTTP::Question<64> $ {
    zeroed
}

var reader_memory: SLIP::Reader<576> $ {
    zeroed
}

@function """
The temperature of the chip in hundredths of a degree Celsius, from 64 samples. The sensor gives
706,000 microvolts at 27 degrees and 1,721 fewer for each degree more.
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

    clamp(2700 - (above as i64) * 100 / 1721, i16)
}

@function """
Does what a visitor asks for, and shows the page or says why not.
"""
answer(
    change server: WebServer::WebServer<4, 2048, 64>,
    ticket: WebServer::Ticket,
    question: HTTP::Question<64>,
    change led: Pin,
    hundredths: i16,
) = none {
    seconds = wrap(Bare::time_now() / 1_000_000_000, u32)
    status = carry_out(question, led)
    var page: Bounded<u8, 1400> = Bounded()

    when status {
        Fine -> Page::write(page, hundredths, seconds, GPIO::read(led))
        NotFound -> Page::write_nothing(page)
        _ -> Page::write_refusal(page)
    }

    _ = WebServer::answer(server, ticket, status, "text/html", page)
}

@function """
/on and /off switch the light, but only for a POST. A browser may load a link before anybody has
clicked it, and so do programs that show a preview.
"""
carry_out(question: HTTP::Question<64>, change led: Pin) = HTTP::Status {
    is_reading = question.method == Get or question.method == Head

    when question.path {
        [0x2F] -> when is_reading {
            true -> Fine
            false -> OnlyGet
        }
        [0x2F, 0x6F, 0x6E] -> switch_light(question.method, led, true)
        [0x2F, 0x6F, 0x66, 0x66] -> switch_light(question.method, led, false)
        _ -> NotFound
    }
}

switch_light(method: HTTP::Method, change led: Pin, is_on: bool) = HTTP::Status {
    when method {
        Post -> none
        _ -> ret OnlyPost
    }

    when is_on {
        true -> GPIO::high(led)
        false -> GPIO::low(led)
    }

    Fine
}

@doc """
A web page over the USB cable. The board has the address 10.7.0.2, and the page is at port 80.
"""
reactor Main {
    owns led: Pin = Board::led
    owns converter: ADC = adc
    owns server: WebServer::WebServer<4, 2048, 64> = server_memory
    owns question: HTTP::Question<64> = question_memory
    owns reader: SLIP::Reader<576> = reader_memory
    var host: IP::Host = IP::Host { address = [10, 7, 0, 2], number = 0 }
    var hundredths: i16 = 0
    var mark: u32 = 1

    on start {
        converter = ADC::start(converter)

        for _ in 1..8 {
            mark = mark *% 31 +% bits(measure(converter) as i32, u32)
        }

        hundredths = measure(converter)
        WebServer::open(server, 80)
    }

    on every 1s {
        hundredths = measure(converter)
    }

    on every 1ms {
        now = wrap(Bare::time_now() / 1_000_000, u32)
        take_input(reader, host, server, now)
        mark = mark *% 1_664_525 +% now +% 1_013_904_223
        WebServer::update(server, mark, now)

        when WebServer::take_question(server, question) {
            Some(ticket) -> answer(server, ticket, question, led, hundredths)
            Nothing -> none
        }

        var packet: Bounded<u8, 576> = Bounded()

        when WebServer::transmit(server, host, now, packet) {
            true -> send(packet)
            false -> none
        }
    }
}

@function """
Reads what has come over the cable.
"""
take_input(
    change reader: SLIP::Reader<576>,
    change host: IP::Host,
    change server: WebServer::WebServer<4, 2048, 64>,
    now: u32,
) = none {
    for _ in 1..256 {
        when LogPort::read() {
            Some(byte) -> when SLIP::receive(reader, byte) {
                true -> hear(reader.packet, host, server, now)
                false -> none
            }
            Nothing -> ret
        }
    }
}

send(packet: Bounded<u8, 576>) = none {
    var line: Bounded<u8, 1154> = Bounded()
    SLIP::write(line, packet)
    each(line, (byte) -> LogPort::write_byte(byte))
}

hear(
    packet: Bounded<u8, 576>,
    change host: IP::Host,
    change server: WebServer::WebServer<4, 2048, 64>,
    now: u32,
) = none {
    var answer: Bounded<u8, 576> = Bounded()

    when IP::receive(host, packet, answer) {
        Answer -> send(answer)
        Came(part) -> {
            is_taken = WebServer::receive(server, packet, part, now)

            when not is_taken and TCP::refuse(host, packet, part, answer) {
                true -> send(answer)
                false -> none
            }
        }
        NoNews -> none
    }
}
```

## A web server

### HTTP::WebServer

A small web server over TCP: it lets visitors in, reads their questions and sends the answers.

```
type Count: usize ? 1..32
```

How many visitors are there at once. A browser opens some streams together, so four are good.

```
type Room: usize ? 512..65_535
```

The bytes that a visitor's stream keeps. A whole answer with its front has to fit.

```
type WebServer<places: Count, room: Room, body: usize>: record {
    visitors: [Visitor::Visitor<room, body>; places]
    backlog: TCP::Backlog<8>
    port: u16
    last_number: u32
}
```

body is how many bytes a Post may bring.

```
type Ticket: record {
    place: usize
    number: u32
}
```

Names the visitor who has asked, for the answer.

```
open(change server: WebServer<places, room, body>, port: u16) = none
```

Opens a server without visitors. Call it once before anything else here.

```
receive(
    change server: WebServer<places, room, body>,
    packet: [u8; ..1500],
    part: Header::Part,
    now: Time::Moment,
) = bool
```

Gives a packet to the visitor it is for. Gives false when it is for nobody here, and TCP::refuse can
say so to its sender then.

```
update(change server: WebServer<places, room, body>, start: u32, now: Time::Moment) = none
```

Lets the visitors go on, and the next one in. Call it every few milliseconds, with a random start
each time, as for TCP::open.

```
take_question(
    change server: WebServer<places, room, body>,
    change question: HTTP::Question<body>,
) = Maybe<Ticket>
```

Gives each question once. Call it until it gives Nothing. The answer may come later, but the visitor
leaves 15 seconds after it came.

```
answer(
    change server: WebServer<places, room, body>,
    ticket: Ticket,
    status: HTTP::Status,
    kind: [u8; ..64],
    page: [u8; ..65_535],
) = bool
```

Sends an answer. kind names what the page is, such as text/html. Gives false when the visitor has
left, or when the answer has no room and the visitor was told of a failure.

```
transmit(
    change server: WebServer<places, room, body>,
    change host: IP::Host,
    now: Time::Moment,
    change packet: Bounded<u8, size>,
) = bool
```

Fills a packet with the next segment that is due, and gives true when there is one. Call it until it
gives false.

### HTTP

A small web server's half of HTTP 1.1 (RFC 9112): it reads what a browser asks, and answers.

```
type Method: choice -> u8 {
    Get
    Head
    Post
    Other
}
```

What the browser wants to do. Get and Head ask for a page, and Head wants the front alone. Post
sends a body.

```
type News: choice -> u8 {
    NoNews
    Asked
    Broken
}
```

Asked: the question is whole. Broken: this is no HTTP, or a name or a body is too long. Send an
answer with BadQuestion then, and close the stream.

```
type Question<room: usize>: record {
    method: Method
    path: Bounded<u8, 128>
    body: Bounded<u8, room>
    reader: Reader::State
}
```

path is what stands behind the name of the computer in the address, such as /light?on, and body
holds up to room bytes that a Post sends.

```
type Status: choice -> u16 {
    Fine
    BadQuestion
    NotFound
    OnlyGet
    OnlyPost
    Failed
}
```

What an answer says about the question. OnlyGet refuses every method but Get and Head for this path,
and OnlyPost every one but Post. A Get may not change anything (RFC 9110, 9.2.1).

```
clear(change question: Question<room>) = none
```

```
receive(change question: Question<room>, byte: untrusted u8) = News
```

Reads the next byte of a question. Bytes behind a whole or a broken one bring no news.

```
answer(
    change page: Bounded<u8, space>,
    question: Question<room>,
    status: Status,
    kind: [u8; ..64],
    body: [u8; ..65_535],
) = bool
```

Writes a whole answer into a page: its front, and the body unless the browser asked for the front
alone. kind names what the body is, such as text/html. Without room the page stays empty.

## Asking a web server

### HTTP::Client

The asking half of HTTP 1.1 (RFC 9112): it writes a question to a server and reads the reply.

```
type Stage: choice -> u8 {
    InVersion
    InStatus
    InReason
    InName
    InValue
    InBody
    InPieceSize
    InPieceNote
    InPiece
    BehindPiece
    InTrailer
    Over
}
```

What comes next in a reply.

```
type Length: choice -> u8 {
    NoBody
    BySize
    ByPieces
    ByEnd
}
```

How the end of a body is known: there is none, by its size, by pieces with a size each, or by the
end of the stream (RFC 9112, 6.3).

```
type Reply<room: usize>: record {
    status: u16
    body: Bounded<u8, room>
    count: u32
    is_cut: bool
    stage: Stage
    length: Length
    left: u32
    has_digit: bool
    is_head: bool
    front: ReplyFront::Front
}
```

status is a number such as 200 or 404, and count that of all bytes in the body. body holds the first
of them, or those since the program has cleared it. is_cut says that some had no room.

```
type News: choice -> u8 {
    NoNews
    Whole
    Broken
}
```

Whole: the reply is there. is_cut says that body had no room for all of it. Broken: this is no HTTP,
or it ended too early.

```
ask(change line: Bounded<u8, space>, host: [u8; ..256], path: [u8; ..256]) = bool
```

Writes a question into a line. host is the name of the server, with :port when that is not 80. Gives
false, and leaves the line empty, without room or when a text has a wrong letter.

```
send(
    change line: Bounded<u8, space>,
    host: [u8; ..256],
    path: [u8; ..256],
    kind: [u8; ..64],
    body: [u8; ..65_535],
) = bool
```

Like ask, with a body for the server. kind names what the body is, such as application/json.

```
clear(change reply: Reply<room>, is_head: bool) = none
```

Call it before each question. is_head says that it was a HEAD, whose reply has no body.

```
receive(change reply: Reply<room>, byte: untrusted u8) = News
```

Reads the next byte of a reply. Bytes behind a whole or a broken one bring no news.

```
end(change reply: Reply<room>) = News
```

Call it once when the stream has ended. A body without a size ends with it.
