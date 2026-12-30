# Guide to Net

Longer explanations to the modules in `docs/net.md`.

## Net::IP

The module serves a board with one line to the rest of the world. The program gives every packet that arrives to `receive`, and learns
what to do with it: a part for UDP or TCP, or an answer to send. Pings are answered here.

`receive` takes whole packets. What carries them is the business of the program: SLIP on a serial line or a USB cable, Ethernet on a
network card.

A packet from a group of computers, from 127.x.x.x, or from 0.0.0.0 is left out (RFC 1122, 3.2.1.3). UDP from 0.0.0.0 passes, since a
computer that asks for an address with DHCP has none yet. The host doesn't know the size of its own network, so it can't tell that
10.7.0.255 stands for all computers of 10.7.0.0/24.

Pieces of a larger packet are left out. This library doesn't join them.

## Net::IP::Header

Every number in the front stands with its higher byte first. `adjust_sum` costs the same for a long packet as for a short one, which is
why the router uses it. `put` leaves a byte out when the packet is full, so a caller checks the room before `begin`.

## Net::IP::SLIP

Linux speaks SLIP with `slattach`. SLIP finds no damage. The sums of IP, UDP and TCP do that.

## Net::UDP

A message may be lost or come twice, and the order of two of them may change. UDP suits a question that is asked again, or a value that
the next one replaces.

## Net::TCP

A stream keeps what it sends until the other end has it, so its size is memory for bytes that are on their way, once in each direction.
More than 65,535 bytes can't be on their way.

The program passes on what `IP::receive` says is for TCP, and puts what `transmit` gives on the line. It calls `transmit` until that
gives false, at least every 100 ms. The calls are those of Linux::Sockets, so a part such as MQTT runs over both.

```mermaid
stateDiagram-v2
    Closed --> Listening: listen
    Closed --> Joining: open
    Listening --> Answering: a wish comes
    Joining --> Open: it is welcomed
    Joining --> Answering: both ends open at once
    Answering --> Open: the welcome is answered
    Open --> Resting: this end stopped first
    Open --> Closed: this end stopped second
    Open --> Cutting: cut
    Answering --> Cutting: cut
    Cutting --> Closed: the other end is told
    Resting --> Closed: after 10 seconds
```

A stream goes to Closed from every stage when the other end resets it, or when nine sendings of the same bytes bring no answer.

- `open` and `listen` take the number of the first byte. Take a random one each time (RFC 6528).
- `cut` is for somebody who holds a stream and says nothing. `measure_open_time` says how long that has been.
- `is_idle` is true for a stream that rests. It only answers an end that is told twice, and the other computer has all bytes already.
- `take_wish` belongs right behind `listen`. Without it a wish that came while all streams were busy waits for the next try of its sender.
- After `close` bytes still come in until the other end ends as well. A stream on which the other end says nothing for a minute closes.

The files under `tcp/` hold one concern each:

```mermaid
flowchart TD
    tcp["tcp.ves: the calls of a program"] --> hearing["hearing.ves: what a segment does to a stream"]
    tcp --> sending["sending.ves: which segment goes next"]
    tcp --> wishes["wishes.ves: wishes for a port whose streams are busy"]
    tcp --> refusal["refusal.ves: the reset for a segment that no stream takes"]
    hearing --> incoming["incoming.ves: bytes from the other end, and the room offered for them"]
    hearing --> outgoing["outgoing.ves: bytes until the other end has them, and how many it takes"]
    sending --> incoming
    sending --> outgoing
    outgoing --> timer["timer.ves: the wait for an answer and the count of tries"]
    outgoing --> pace["pace.ves: how long to wait and how much to send"]
    incoming --> ring["ring.ves: bytes in a ring"]
    outgoing --> ring
    hearing --> segment["segment.ves: the front of a segment"]
    sending --> segment
```

Bytes that come before others which are missing go to their place in the ring, and one stretch of them is remembered. A
second stretch that doesn't touch it is left out, and comes again from its sender.

Two waits are shorter than the standards ask. The least wait for an answer is 200 ms, where RFC 6298 asks for a second and Linux takes
200 ms as well. A stream rests for 10 seconds, where RFC 9293 asks for 4 minutes, because a board has few streams.

## Net::Ethernet

A frame is a front of 14 bytes and what it carries. Both are kept apart, so a packet stays where it is while it gets another front.

The board learns the cards of others from what they send, so an answer goes out at once. For an address that nobody has been heard from,
`find_front` gives Nothing. The program sends what `ask` gives, and the packet again later. A neighbor that was quiet for a minute is
asked for again, since its address may have moved to another card.

## Net::Card::ESPHosted

An ESP32 beside the board becomes its Wi-Fi card. It runs ESP-Hosted 3, a program by Espressif, and passes on whole Ethernet frames over a
serial port. So everything above Ethernet runs in Ves on the board: DHCP, TCP, TLS and the rest.

Two wires carry the bytes, and a third one goes to the pin EN of the ESP32, which starts it.

```mermaid
sequenceDiagram
    participant Board
    participant ESP32
    Board->>ESP32: the pin EN rises
    ESP32->>Board: greeting with its kind, its version and the room for bytes
    Board->>ESP32: answer
    Board->>ESP32: six requests, one after the other
    ESP32->>Board: an answer to each
    ESP32->>Board: the network has let us in
    Note left of Board: Joined
    Board->>ESP32: Ethernet frames
    ESP32->>Board: Ethernet frames
```

**The two ends of the port.** Give `receive` every byte that arrives, and send what `transmit` gives. At 921,600 baud a byte comes every 11
microseconds and the port holds 32 of them, so let DMA collect them, as `examples/http/page_over_wifi` does.

**Room.** The ESP32 says how many bytes it can hold and how many it has read. `send` gives false while there is no room. Then whoever has the
packet keeps it, or a protocol above sends it again.

**After Joined.** The card has its address in `card.address`. Open Ethernet with it, and ask for an address with DHCP. Do the same after each
later Joined, since the network may be another one.

**When something goes wrong.** After Left and Refused the card tries again by itself, first after one second and then after twice as long each
time, up to 32 seconds. The message that brings Joined or Left can get lost on the line. So the card asks after five seconds of joining, and
every ten seconds in the network, whether it is in there. An ESP32 that hangs is noticed after 16 seconds. Then `needs_reset` gives true, and the
program holds the pin EN low for a moment and calls `open`.

**What it costs.** A card takes about 3,300 bytes of memory. On a RISC-V processor of 32 bits a full frame takes 100,000 instructions to receive
and 67,000 to send. A line at 921,600 baud that never rests brings 60 full frames a second, so receiving takes 6 million instructions a second.

**Damaged bytes.** ESP-Hosted adds up the bytes of each frame. That finds every single changed byte, and misses some pairs of them. The sums of
IP, UDP and TCP find most of those. Keep the sums switched on in the settings of the ESP32, since the card takes no frame without one.

**Secrets.** The password goes over the wires between the two chips as it is, and stays in the memory of both. Wi-Fi seals what goes through the
air. From the router on, only TLS or Seal does.

## Net::Card::W5500

The W5500 by WIZnet joins a board to a network cable over SPI. It can run TCP by itself, but this driver only lets it pass on whole Ethernet
frames, so everything above Ethernet runs in Ves, as it does over the other cards. `examples/http/page_over_cable` shows a web page this way.

**The bus.** Set it to mode 0 before the first call. The datasheet guarantees 33.3 MHz. On a Pico 2 a slowdown of 2 gives 25 MHz.

**The reset pin.** Hold the pin RSTn low while the board starts, and let it rise in `on start`. The driver then waits until the clock of the
chip runs. A board on which RSTn is not joined works too, since the driver also resets the chip by an order.

**The cable.** Call `update` each millisecond. It looks at the cable and at the chip every 100 milliseconds. After each Joined open Ethernet and ask for an
address with DHCP, since the cable may end in another network.

**When something goes wrong.** A dip of the voltage takes all settings from the chip. The driver notices that at its next look, starts the chip
again, and tells of it with Left and Joined. It also starts the chip again when a frame has not gone out in half a second. Silent means that
nothing answers with the number of a W5500, so look at the wires.

## Net::Card::Queue

Firmware for a network card has a computer at its other end. Both share memory with a queue in it, in the form that the drivers of Linux,
Windows and the BSDs know from Virtio. The computer lends buffers, and the card fills them or reads them and gives them back.

```mermaid
sequenceDiagram
    participant Computer
    participant Card
    Computer->>Card: lends a buffer, as a chain of up to eight pieces
    Note right of Card: take_buffer checks every number
    Card->>Card: read or write
    Card->>Computer: give_back, with the count of bytes
```

**A computer that lies.** Its driver may have a fault, or somebody else may have taken it over. So an address outside the shared memory, a chain
that goes in a circle, a piece in the wrong order or a count that jumps makes `take_buffer` give Broken. The card reads each entry once and works with its
own copy, so a change after the check comes too late.

**What it leaves to you.** A driver first reads the registers of a card, to learn what it can do and to say where the queues lie. Those depend on
how the card is joined to the computer, such as PCI Express, and are not in this module.

**A buffer goes back once.** `Buffer` is linear. A program that forgets to give one back stops the build with V0701, and one that gives it back
twice stops it with V0521.

## Net::Card::Frame, Filter and Spread

These three are the steps between a frame from the cable and the queue that it goes to:

1. `Frame::read` finds the address, the tag of a virtual network and the kind.
2. `Filter::lets_in` says whether the computer wants the frame. A new filter lets in only what goes to this card or to everybody, and no virtual network.
3. `Spread::find_hash` and `find_queue` choose the queue, so all frames of one conversation reach the same processor. The computer sends the key.

`Spread` works out a table of 1,536 bytes when the key comes. After that, the hash of a packet of TCP or UDP takes 24 looks into it.

## Net::Card::VirtIO

QEMU has up to eight of these cards on its machine `virt`, from 0x1000_1000 on, one every 4,096 bytes. Start it with
`-global virtio-mmio.force-legacy=false`, since the driver speaks version 2.

The card and the program share a region of memory. Two rings lie in it, one for each direction, with 16 places and a buffer of 2,048
bytes for each. The program gives a place to the card, and the card gives it back.

## Net::Card::NCM

A block of up to 2,048 bytes holds one or more frames, and a table says where. That is the smallest size that the class allows for the
largest block. Linux, macOS and Windows 11 have a driver for this class.

What moves the blocks is the USB controller of the board. The module only reads and writes them. In a block that the card sends, the
frame begins at byte 30, so the packet in it begins at a word.

## Net::DHCP

A field of a message that is missing is 0.0.0.0 or 0. `mask`, `way_out` and `names` describe the network: its size, its router and its name server. `number` is the same in a question and its answer, and `card` names the client. `seconds` is how long the address is good.

Each packet with a message has 328 bytes: 300 of the message and 28 before it. Old programs expect a message of 300 bytes at least.

The flag for an answer to everybody is set in each question, because a client without an address gets no other one.

## Net::DHCP::Client

The program sends what `transmit` gives, and gives `receive` every UDP message to port 68. The address stands in the host, and it is `DHCP::nobody` until there is one. `receive` says when it has changed. `transmit` takes it away when its time is over, so compare the address of the host before and behind the call.

```mermaid
stateDiagram-v2
    Looking --> Asking: an offer has come
    Asking --> Bound: the server agrees
    Asking --> Looking: the server refuses, or four questions stay without an answer
    Bound --> Bound: more time
    Bound --> Looking: the time is over, or the server refuses
```

**Time.** An address counts from the first question for it, since the server may have begun then. The client counts on it for at most 2,000,000 seconds, about 23 days, because a `Time::Span` ends at 24 days. It asks the server from half of the time on, and everybody when an eighth is left. A lost question is asked again after half of what is left. A minute passes at least, or a sixteenth of the whole time when that is shorter.

**Two servers.** The client takes the first answer to a question and leaves the others out.

**The way out.** `find_next_computer` gives the computer that a packet goes to first. When the server didn't say how large the network is, each packet goes to the router.

**A stranger with the same address.** The client doesn't ask by ARP whether somebody has the address already.

## Net::DHCP::Server

A program gives it every UDP message to port 67. It has to be the only server on its cable, since it refuses addresses that it doesn't give itself.

It gives `count` addresses from `first` on. It leaves out its own address, those in `way_out` and `names`, the first and the last address of the network, and each one outside of the network of `first`.

A client gets the first of these that there is: the address that its card had, the one that it asks for, one that nobody had, one whose time is over. An offer waits for a minute.

It answers no question that comes through a relay.

An address that a client declines rests for a whole lease. A client gives back only the address that it names, and only when that belongs to its card.

An old lease stays over as long as a message comes at least once in 49 days. After a longer silence one may look alive again for up to its own span.

## Net::DNS

`find` takes a name, or an address in the place of a name, which is known at once. The full form of a name may end with a dot.

Each question has another number and port, taken from `seed`. Somebody who can guess them can forge an answer.

The question goes out five times, after 1, 2, 4 and 8 seconds, and 16 seconds behind the last one the stage is Silent.

**How long.** An address is good for the shortest time among its own and those of the names before it, and for a day at most. A time of 0 counts as one second, so the address can be used once.

**A cut answer.** When it holds an address, that one counts. When it holds none, the name is asked for again. The module doesn't ask over TCP.

**What it leaves unchecked.** The first address in an answer counts, also when it stands behind a name that has nothing to do with the question. Such an answer comes from the server that was asked, which could as well give a wrong address for the right name.

## Net::SNTP

The program calls `transmit` often, also when no server answers, and gives `receive` each UDP message. `find_time` gives the time of day as long as the board runs.

A question goes out after 16 seconds without an answer, then after 32, up to 1,024, and an hour after each answer. A server that wants to be left alone is asked every 1,024 seconds until it tells the time again.

`seed` stands in the question in the place of the time, and the answer repeats it. So nobody who hasn't seen the question can set the clock.

RFC 4330, 10 asks a client to wait for one to five minutes by lot after it starts. The module asks at once.

The count of seconds in the messages begins again on 7 February 2036. A count in the lower half belongs to the time after that, so the clock is right until 2104.

## Net::Router

The program gives the rules as a function. It is asked once for each new conversation, and all later packets of it pass in both directions. Since the rules are a function without memory, a check line can prove what they let through when the program is built.

```mermaid
flowchart TD
    A[A packet comes in] --> B{Whole, between two single computers, and from the right side?}
    B -->|no| C[Leave]
    B -->|yes| D{A report about another packet?}
    D -->|yes| E[It follows that packet back, or Leave]
    D -->|no| F{For an address of the router?}
    F -->|yes, in a hidden conversation| G[Carry to the inner end]
    F -->|yes| H[Here]
    F -->|no| I{A known conversation, or do the rules let it begin?}
    I -->|no| J[Leave or Reply]
    I -->|yes| K{Too old, or too long for the next cable?}
    K -->|yes| L[Reply]
    K -->|no| M[Carry]
```

**Sides.** `most` is the longest packet that a cable carries. With `hides`, all that leaves by it seems to come from the router's address there.

**Silence.** A sender whom the rules ignore hears nothing, also when the packet is too old or too long. Only a packet that no route fits is reported before the rules are asked, because a wish names the side to which it goes.

**What it leaves out.** Pieces of packets, addresses of groups, 127.x.x.x, 169.254.x.x, the first and the last address of a network on one of its cables, senders that live elsewhere, and its own addresses as a sender. ICMP passes as a ping or as a report about a packet of a known conversation. Other kinds of ICMP stay out, also when they hold the number of a ping.

**Reports.** A report goes to the end that sent the packet in it, in both directions. When a network is hidden, the router puts the right address, port and sums into the packet that the report quotes. A damaged report is left, and a report is never answered with a report. The router sends at most 100 reports of its own in a second.

**Old conversations.** `forward` clears them out once a day. A router that carries nothing for 49 days could take an old one for a new one.

## Net::Router::Flows

A table is full when all its conversations are alive, so a flood of new ones never ends an old one.

**One port for one port.** All conversations of a port at home show the same port outside, whomever they talk to (RFC 4787, REQ-1). So two boards behind
two routers can meet: each asks a computer outside which port it shows, tells the other one, and both send to that port at the same time. A
packet gets in only from an end that the home has sent something to, at that address and that port. Two ports at home never show the
same one for the same protocol. A port at home shows its last one again as a rule.

The router doesn't let a computer at home reach another one by the port that this one shows outside (RFC 4787, REQ-9). They have to use their
addresses at home.

An open stream of TCP is remembered for 2 hours and 4 minutes. One that begins, or that both ends have ended, is remembered for 4 minutes. A stream that only one end has ended stays open, because the other end may still send. A reset ends both directions, and a first segment from the inner end opens the stream again.

## Net::Router::Routes

The route with the most bits in common with the address wins, so a route for one network goes before the one for all others. Among two with as many bits the later one wins.

## Linux::Sockets

A read gives what has come, a write keeps what does not go at once, and a connection that is cut says so. The stream carries bytes in
order and nothing else. Give them to MQTT or to another part that knows where a message ends. Link stays right over it as well.

A program that ends has to wait until `update_stage` says Closed, or bytes that still wait are lost.

`measure_open_time` and `measure_silence` read the clock themselves. Don't compare `opened_at` or `moved_at` with a moment that the program has read
before: the stream may have noted a later one, and the difference goes round to 49 days.

## Linux::Sockets::Sleep

A program on Linux fills a list with its streams and listeners, and `Handles::wait_for_any` sleeps until one of them has something. Say with
`takes_bytes` whether the program has room for more, or it wakes again and again for bytes that it can't take. A reaction that sleeps needs
`overrun drop`, so that the rounds it has missed don't run one after the other.

Don't sleep while something is left to send. Streams of `Net::TCP` have clocks of their own, so a program with one of them open sleeps for
10 milliseconds at most.
