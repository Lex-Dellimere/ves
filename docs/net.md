# Net

Net is the network of a board without an operating system: drivers for network cards, for a cable at
a W5500 and for Wi-Fi through an ESP32, Ethernet, IP, UDP and TCP, the services that give a board
its address and the time, a router with NAT, and parts for the firmware of a network card. The
protocols take bytes and give bytes, so they run over any card or line, and a program holds only the
parts that it calls. Its modules are in `stdlib/net`. Longer explanations are in
`docs/net_guide.md`.

```
use Net::Card::VirtIO
use Net::Ethernet
use Net::IP

network_card: VirtIO::Registers at 0x1000_1000

@type """
What the machine knows of its network card and of the computers on the cable.
"""
type Network: record {
    driver: VirtIO::Driver
    port: Ethernet::Port<8>
    host: IP::Host
    pings: u32
}

var network_memory: Network $ {
    zeroed
}

own_address: IP::Address = [10, 0, 2, 15]

@doc """
A machine without an operating system that drives its network card and answers pings.
"""
reactor Main {
    owns card: VirtIO::Registers = network_card
    owns memory: Region = packets
    owns network: Network = network_memory
    var ready: Maybe<VirtIO::Ready> = Nothing

    on start {
        ready = VirtIO::start(network.driver, card, memory)
        Ethernet::open(network.port, VirtIO::read_name(card), own_address)
        IP::open(network.host, own_address)
    }

    on every 1ms {
        when ready {
            Some(running) -> take_frame(running, network, card, memory)
            Nothing -> none
        }
    }

    on every 10s {
        pings = network.pings
        Log::info("{pings} pings answered")
    }
}

take_frame(
    running: VirtIO::Ready,
    change network: Network,
    change card: VirtIO::Registers,
    change memory: Region,
) = none {
    var front: Ethernet::Front = map(0..13, (_) -> 0)
    var packet: Bounded<u8, 1500> = Bounded()

    when VirtIO::receive(running, network.driver, card, memory, front, packet) {
        true -> none
        false -> ret
    }

    now = wrap(Bare::time_now() / 1_000_000, u32)
    var back: Ethernet::Front = front
    var answer: Bounded<u8, 28> = Bounded()

    when Ethernet::receive(network.port, front, packet, now, back, answer) {
        NoNews -> none
        Answer -> {
            _ = VirtIO::send(running, network.driver, card, memory, back, answer)
        }
        Packet -> answer_ping(running, network, card, memory, front, packet)
    }
}

answer_ping(
    running: VirtIO::Ready,
    change network: Network,
    change card: VirtIO::Registers,
    change memory: Region,
    front: Ethernet::Front,
    packet: Bounded<u8, 1500>,
) = none {
    var answer: Bounded<u8, 1500> = Bounded()

    when IP::receive(network.host, packet, answer) {
        Answer -> {
            network.pings = network.pings +% 1
            back = Ethernet::make_answer_front(network.port, front)
            _ = VirtIO::send(running, network.driver, card, memory, back, answer)
        }
        _ -> none
    }
}
```

## Network cards

### Net::Ethernet

Ethernet frames for a board with a network card, and the cards that belong to addresses.

```
type Card: [u8; 6]
```

The six numbers that name a network card.

```
type Front: [u8; 14]
```

What stands before a packet: the card it goes to, the one it comes from, and what it is.

```
type Port<count: usize>: record {
    card: Card
    address: IP::Address
    neighbors: [Neighbors::Neighbor; count]
}
```

The board's end of a cable, with up to count neighbors.

```
type News: choice -> u8 {
    NoNews
    Answer
    Packet
}
```

What a frame was. Answer: send the front and the answer that receive has filled. Packet: it carries
an IP packet.

```
everybody: Card = [0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF]
```

```
front_size: usize = 14
```

```
least: usize = 60
```

The smallest frame that a cable carries, without its sum. The driver of a card adds zeros to a
shorter one.

```
open(change port: Port<count>, card: Card, address: IP::Address) = none
```

```
receive(
    change port: Port<count>,
    front: Front,
    packet: [u8; ..1500],
    now: Time::Moment,
    change answer_front: Front,
    change answer: Bounded<u8, room>,
) = News
```

Reads a frame. A question for this board's address is answered in answer, which goes behind
answer_front and needs room for 28 bytes. An IP packet stays in packet.

```
learn(change port: Port<count>, address: IP::Address, card: Card, now: Time::Moment) = none
```

Notes the card of a neighbor, in the place of the one that was quiet for longest when all are taken.
Call it for the sender of a packet that came straight from it.

```
read_sender(front: Front) = Card
```

```
make_answer_front(port: Port<count>, front: Front) = Front
```

The front for a packet back to the card that a frame came from.

```
find_front(port: Port<count>, address: IP::Address, now: Time::Moment) = Maybe<Front>
```

The front for a packet to a neighbor or to everybody, or Nothing when the neighbor's card is not
known. Then send what ask gives, and the packet again once the neighbor has answered.

```
ask(port: Port<count>, change question: Bounded<u8, room>, address: IP::Address) = Front
```

Writes a question to everybody who has an address, and gives the front for it. The question needs
room for 28 bytes.

### Net::Card::W5500

A driver for the W5500 by WIZnet, which joins a board to an Ethernet cable over SPI in mode 0.

```
type Card: record {
    address: Ethernet::Card
    stage: Stage
    since: Time::Moment
    is_joined: bool
    is_sending: bool
    given: u16
    taken: u16
    sent_at: Time::Moment
}
```

given and taken are the ends of the frames in the memory of the chip that the program has written
and read.

```
type News: choice -> u8 {
    NoNews
    Joined
    Left
    Silent
}
```

Joined and Left tell of the cable. Silent means that no W5500 answers, and comes each second until
one does.

```
make_card(address: Ethernet::Card) = Card
```

Takes the address that the card has on the cable. The chip has none of its own.

```
is_open(card: Card) = bool
```

```
update(change card: Card, change bus: SPI, change select: Pin, now: Time::Moment) = News
```

Starts the chip, looks at the cable, and starts the chip again when it has lost its settings. Call
it each millisecond.

```
receive(
    change card: Card,
    change bus: SPI,
    change select: Pin,
    change front: Ethernet::Front,
    change packet: Bounded<u8, room>,
) = bool
```

Takes the next frame that has come. Gives false when there is none. A frame that is too long for
packet leaves it empty.

```
send(
    change card: Card,
    change bus: SPI,
    change select: Pin,
    front: Ethernet::Front,
    packet: [u8; ..1500],
    now: Time::Moment,
) = bool
```

Sends a frame with this front and what it carries, with zeros behind one that is too short for a
cable. Gives false without a cable, and while the frame before still goes out.

### Net::Card::ESPHosted

Wi-Fi from an ESP32 beside this board, which runs ESP-Hosted by Espressif, over a serial port.

```
type Card: record {
    arriving: Arriving::Arriving
    leaving: Leaving::Leaving
    credit: Credit::Credit
    talk: Talk::Talk
    greeting: Greeting::Greeting
    login: Request::Login
    address: Ethernet::Card
    signal: i8
}
```

address is that of the card once Joined has come, and signal the strength of the network in dBm,
such as -60. The password stays in memory, since the ESP32 needs it again after each start.

```
type News: choice -> u8 {
    NoNews
    Packet
    Joined
    Left: u8
    Refused: i32
    WrongVersion
}
```

Packet has filled front and packet. Left brings the reason that the standard of Wi-Fi numbers, or 0
when nobody has given one, and Refused an error code of Espressif. After both the card tries again
by itself. WrongVersion asks for ESP-Hosted 3 on the ESP32.

```
open(change card: Card, name: [u8; ..32], password: [u8; ..64], now: Time::Moment) = none
```

Call it in on start and each time needs_reset gives true, and hold the pin EN of the ESP32 low for a
millisecond. A network without a password takes an empty one.

```
needs_reset(card: Card, now: Time::Moment) = bool
```

Tells that the ESP32 has never greeted, or has answered nothing three times.

```
is_open(card: Card) = bool
```

```
receive(
    change card: Card,
    byte: u8,
    now: Time::Moment,
    change front: Ethernet::Front,
    change packet: Bounded<u8, 1500>,
) = News
```

Takes a byte from the serial port.

```
is_free(card: Card) = bool
```

Tells whether send takes a packet at this moment, as far as this board knows.

```
send(
    change card: Card,
    front: Ethernet::Front,
    packet: [u8; ..1500],
    now: Time::Moment,
) = bool
```

Takes a packet with its front, as Ethernet makes them. Gives false while the one before is still
going out, while the ESP32 has no room, and without a network.

```
transmit(change card: Card, now: Time::Moment, change line: Bounded<u8, room>) = bool
```

Fills line with the next bytes for the serial port, as many as it holds. Gives false when there are
none. Call it often, since it also asks again and tries again.

### Net::Card::VirtIO

A driver for the network cards of virtual machines (Virtio 1.2, with registers in memory).

```
type Registers: layout {
    magic: u32 at byte 0 read
    version: u32 at byte 4 read
    kind: u32 at byte 8 read
    offers: u32 at byte 16 read
    offers_part: u32 at byte 20 write
    wants: u32 at byte 32 write
    wants_part: u32 at byte 36 write
    ring: u32 at byte 48 write
    most_places: u32 at byte 52 read
    places: u32 at byte 56 write
    is_ready: u32 at byte 68
    look: u32 at byte 80 write
    events: u32 at byte 96 read
    seen: u32 at byte 100 write
    status: u32 at byte 112
    table_low: u32 at byte 128 write
    table_high: u32 at byte 132 write
    given_low: u32 at byte 144 write
    given_high: u32 at byte 148 write
    back_low: u32 at byte 160 write
    back_high: u32 at byte 164 write
    card_low: u32 at byte 256 read
    card_high: u32 at byte 260 read
}
```

```
type Driver: record {
    given: [u16; 2]
    back: [u16; 2]
}
```

given counts the places that the card got, for incoming and outgoing frames, and back those that it
has returned and the program has seen.

```
type Ready: record {
    start: usize
}
```

Says that a card runs, and where its memory begins. Only start gives one, so the build refuses a
program that uses a card which may not be there.

```
memory_size: usize = 0x1_1000
```

What the driver takes of the region that it shares with the card, which begins at a multiple of 16.

```
start(change driver: Driver, change card: Registers, change memory: Region) = Maybe<Ready>
```

Starts the card, and gives it all places for incoming frames. Gives Nothing when there is no card or
it refuses. The region needs memory_size bytes that nothing else uses.

```
receive(
    ready: Ready,
    change driver: Driver,
    change card: Registers,
    change memory: Region,
    change front: Ethernet::Front,
    change packet: Bounded<u8, room>,
) = bool
```

Takes the next frame that has come: its front, and what it carries into packet. Gives false when
there is none. A frame that is too short or doesn't fit leaves packet empty.

```
send(
    ready: Ready,
    change driver: Driver,
    change card: Registers,
    change memory: Region,
    front: Ethernet::Front,
    packet: [u8; ..1500],
) = bool
```

Sends a frame with this front and what it carries. Gives false when all places still wait for the
card. A frame that is shorter than 60 bytes gets zeros behind it.

```
answer_interrupt(change card: Registers) = none
```

Tells the card that its interrupt was seen.

```
read_name(card: Registers) = Ethernet::Card
```

### Net::Card::NCM

The blocks of frames that a USB network card carries, by the class CDC-NCM 1.0.

```
most: usize = 2048
```

The largest block in both directions, which is the smallest that the class allows for it.

```
type Reader: record {
    table: usize
    item: usize
    left: usize
}
```

table is the place of the current table, and 0 at the end. item counts the frames in it, and left
the steps that the reader may still make, so tables in a ring end.

```
open(block: [u8; ..2048]) = Reader
```

Begins to read a block that has come. One that is damaged holds no frames.

```
receive(
    change reader: Reader,
    block: [u8; ..2048],
    change front: Ethernet::Front,
    change packet: Bounded<u8, room>,
) = bool
```

Takes the next frame: its front, and what it carries into packet. Gives false when there is none
left. A frame that is too short, too long or outside of the block leaves packet empty.

```
write(
    change block: Bounded<u8, room>,
    number: u16,
    front: Ethernet::Front,
    packet: [u8; ..1500],
) = bool
```

Fills a block with one frame. number is another one for each block. Gives false when the block has
no room for it.

## Firmware of a network card

### Net::Card::Queue

The card's side of a queue that a computer shares with it and may fill with lies (Virtio 1.2, 2.7).

```
type Shape: record {
    table: u64
    given: u64
    returned: u64
    places: u32
}
```

Where the computer has put the three parts of a queue, as it says.

```
type Places: u16 ? 1..1024
```

```
type Queue: record {
    table: usize
    given: usize
    returned: usize
    places: Places
    taken: u16
    back: u16
}
```

taken counts the buffers that the card has taken, and back those that it has given back. Only open
makes one, after a look at each number.

```
type Piece: record {
    first: usize
    size: usize
}
```

A part of a buffer in the memory that both share.

```
type Buffer: record {
    head: u16
    full: Bounded<Piece, 8>
    empty: Bounded<Piece, 8>
}
```

A buffer that the computer has lent: full pieces for the card, and empty ones that it may fill. The
build refuses a program that loses a buffer, or gives one back twice.

```
type News: choice -> u8 {
    NoBuffer
    Lent: Buffer
    Broken
}
```

Broken means that the computer has broken the rules of the queue. Stop the card then, and tell the
computer to start it again.

```
open(memory: Region, shape: Shape) = Maybe<Queue>
```

Gives Nothing when a part lies outside the shared memory or at a wrong address, or when the count of
places is no power of two up to 1024.

```
take_buffer(change queue: Queue, change memory: Region) = News
```

Takes the next buffer that the computer has lent.

```
count_bytes(pieces: Bounded<Piece, 8>) = usize
```

```
read(
    buffer: Buffer,
    change memory: Region,
    start: usize,
    change bytes: Bounded<u8, room>,
) = bool
```

Copies what the computer has filled, from its byte number start on, behind the bytes that are there.
Gives false when they have no room for all of it.

```
write(buffer: Buffer, change memory: Region, start: usize, bytes: [u8; ..1518]) = bool
```

Writes bytes into the empty pieces, from their byte number start on. Gives false, and writes
nothing, when they have no room for all.

```
give_back(
    change queue: Queue,
    change memory: Region,
    take buffer: Buffer,
    written: usize,
) = bool
```

Gives a buffer back, with the count of bytes that the card has written. Gives true when the computer
wants an interrupt for it.

### Net::Card::Frame

The front of a whole Ethernet frame, also with the tag of a virtual network (IEEE 802.1Q).

```
type Network: u16 ? 0..4094
```

The number of a virtual network. 0 stands for none, for a tag that gives only a priority.

```
type Tag: record {
    network: Network
    priority: u8 ? 0..7
    may_drop: bool
}
```

may_drop says that this frame goes first when a line is full.

```
type Front: record {
    to: Ethernet::Card
    tag: Maybe<Tag>
    kind: u16
    first: usize
}
```

kind says what the frame carries, as 0x0800 for IP, and first where that begins.

```
type TaggedFront: [u8; 18]
```

An Ethernet::Front with a tag in it.

```
read(frame: [u8; ..1518]) = Maybe<Front>
```

Gives Nothing for a frame that is too short, and for one with the network 4095, which no frame may
have.

```
take_tag_out(change frame: Bounded<u8, room>) = usize
```

Moves both cards over the tag, so the frame begins without it at the place that this gives: 4, or 0
when it has no tag.

```
put_tag_in(front: Ethernet::Front, tag: Tag) = TaggedFront
```

```
read_pair(frame: [u8; ..1518], place: usize) = u16
```

Two bytes of a frame as a number, or zeros behind its end.

```
read_byte(frame: [u8; ..1518], place: usize) = u8
```

### Net::Card::Filter

Which frames a card hands to its computer.

```
type Filter: record {
    card: Ethernet::Card
    groups: Bounded<Ethernet::Card, 16>
    networks: Bounded<Frame::Network, 16>
    takes_groups: bool
    takes_all: bool
}
```

groups are the cards with an odd first number that the computer listens to. takes_groups lets in
every group, and takes_all every frame.

```
make_filter(card: Ethernet::Card) = Filter
```

A filter that lets in frames for this card and for everybody, without a tag.

```
add_group(change filter: Filter, group: Ethernet::Card) = bool
```

Gives false when all places are taken. Then set takes_groups, and let the computer choose.

```
remove_group(change filter: Filter, group: Ethernet::Card) = none
```

```
add_network(change filter: Filter, network: Frame::Network) = bool
```

Lets in the frames with the tag of this network. Gives false when all places are taken.

```
remove_network(change filter: Filter, network: Frame::Network) = none
```

```
lets_in(filter: Filter, front: Frame::Front) = bool
```

A tag with the network 0 gives only a priority, so its frame counts as one without a tag.

### Net::Card::Spread

Gives all frames of a conversation one queue of several, by the hash of Toeplitz.

```
type Key: [u8; 40]
```

The computer chooses it by lot, so nobody outside can send all frames to one queue.

```
type Count: u8 ? 1..128
```

```
type Spread: record {
    parts: [[u32; 16]; 24]
    queues: [u8; 128]
}
```

parts has a row for each half byte of both addresses and both ports, which holds what each of its 16
values adds to the hash. queues gives the queue for the last seven bits of a hash.

```
prepare(change spread: Spread, key: Key, count: Count) = none
```

Works out the parts for a key, and gives the queues from 0 on their turns.

```
find_hash(spread: Spread, frame: [u8; ..1518], front: Frame::Front) = Maybe<u32>
```

The hash over both addresses of an IPv4 packet, and also over both ports when it is a whole one of
TCP or UDP. Gives Nothing for any other frame, which goes to queue 0.

```
find_queue(spread: Spread, hash: u32) = u8
```

## Packets

### Net::IP

The Internet Protocol, version 4, for a board with one line to the rest of the world.

```
type Address: [u8; 4]
```

The four numbers that name a computer, such as 10.7.0.2.

```
type Host: record {
    address: Address
    number: u16
}
```

This board on its line. number counts the packets that it sends.

```
type News: choice -> u8 {
    NoNews
    Answer
    Came: Header::Part
}
```

What a packet was. Answer: send the packet that receive has filled. Came: a part for UDP or TCP.

```
type Bits: u8 ? 0..32
```

How many bits of an address name its network.

```
everybody: Address = [255, 255, 255, 255]
```

The address that means every computer on this line.

```
nobody: Address = [0, 0, 0, 0]
```

The address of a computer that has none yet.

```
most: usize = 1500
```

The largest packet, which is what Ethernet carries.

```
open(change host: Host, address: Address) = none
```

```
make_word(address: Address) = u32
```

An address as one number, so addresses can be counted and compared by their networks.

```
make_address(word: u32) = Address
```

```
make_mask(bits: Bits) = Address
```

The address that has a 1 in each bit of the network, such as 255.255.255.0 for 24.

```
make_mask_word(bits: Bits) = u32
```

The same mask as one number.

```
count_bits(mask: Address) = Bits
```

How many bits of a mask are 1 from its beginning on.

```
is_same_network(one: Address, other: Address, bits: Bits) = bool
```

```
take_next_number(change host: Host) = u16
```

The number for the next packet. The first one is 1, and 0 comes behind 65,535.

```
receive(change host: Host, packet: [u8; ..1500], change answer: Bounded<u8, room>) = News
```

Reads a packet that has arrived. A ping is answered in answer, when it has room for that. A UDP
message to everybody counts as one for this board.

### Net::IP::Header

The front of an IPv4 packet (RFC 791), and the sums that IP, UDP and TCP share (RFC 1071).

```
type Part: record {
    protocol: u8
    from: IP::Address
    to: IP::Address
    first: usize
    count: usize
}
```

What a packet carries, and where it stands in the packet: count bytes from the place first on.

```
size: usize = 20
```

The bytes of a front without options.

```
read(packet: [u8; ..1500]) = Maybe<Part>
```

Reads the front of a packet. Gives Nothing when the sum or a length is wrong, and for a piece of a
larger packet, which this library doesn't join.

```
begin(
    change packet: Bounded<u8, room>,
    protocol: u8,
    from: IP::Address,
    to: IP::Address,
    count: usize,
    number: u16,
) = none
```

Begins a packet with a front for count bytes that follow. number is another one for each packet.

```
put(change packet: Bounded<u8, room>, byte: u8) = none
```

```
put_number(change packet: Bounded<u8, room>, number: u16) = none
```

```
set_sum(change packet: Bounded<u8, room>, place: usize, value: u16) = none
```

Puts a sum into its two bytes, which held zeros while it was worked out.

```
adjust_sum(change packet: Bounded<u8, room>, place: usize, old: u16, value: u16) = none
```

Makes a sum right after two bytes under it went from old to value (RFC 1624).

```
read_pair(packet: [u8; ..1500], place: usize) = u16
```

Two bytes of a packet as a number, or zeros behind its end.

```
add_up(packet: [u8; ..1500], first: usize, count: usize, start: u32) = u32
```

Adds count bytes from a place on to a sum, two at a time.

```
add_up_ends(from: IP::Address, to: IP::Address, protocol: u8, count: usize) = u32
```

The sum that UDP and TCP begin with: both addresses, the protocol and the count of bytes.

```
read_byte(packet: [u8; ..1500], place: usize) = u8
```

A byte of a packet, or 0 behind its end.

```
finish(total: u32) = u16
```

Folds a sum into 16 bits and turns it over. A packet with its right sum in it gives 0.

### Net::IP::Text

Reads an IPv4 address that is written as four numbers with dots.

```
read_address(text: [u8; ..256]) = Maybe<IP::Address>
```

Gives Nothing for anything else, also for a number above 255 or with a 0 in front.

### Net::IP::SLIP

Marks where a packet ends on a serial line or a USB cable (RFC 1055).

```
type Reader<room: usize>: record {
    packet: Bounded<u8, room>
    is_marked: bool
    is_whole: bool
    is_lost: bool
}
```

is_marked says that the last byte was the mark for a special one, is_whole that the packet has
ended, and is_lost that it is damaged or too long.

```
clear(change reader: Reader<room>) = none
```

```
receive(change reader: Reader<room>, byte: untrusted u8) = bool
```

Takes a byte from the line. After true a whole packet is in reader.packet, until the next byte.
Damage inside of it is found by the sums of IP, UDP and TCP.

```
write(change line: Bounded<u8, space>, packet: [u8; ..1500]) = none
```

Adds a packet to a line. The line needs room for twice its length and 2 bytes.

### Net::UDP

UDP: single messages between ports of two computers, which may get lost or come twice (RFC 768).

```
type Message: record {
    from: IP::Address
    from_port: u16
    to_port: u16
    first: usize
    count: usize
}
```

One message in a packet: count bytes from the place first on.

```
protocol: u8 = 17
```

```
read(packet: [u8; ..1500], part: Header::Part) = Maybe<Message>
```

Reads the message in a packet that IP::receive has passed on. Gives Nothing when it is no UDP or is
damaged.

```
write(
    change host: IP::Host,
    change packet: Bounded<u8, room>,
    to: IP::Address,
    to_port: u16,
    from_port: u16,
    message: [u8; ..1472],
) = bool
```

Fills a packet with a message. Gives false when the packet has no room for it.

```
refuse(
    change host: IP::Host,
    packet: [u8; ..1500],
    part: Header::Part,
    change answer: Bounded<u8, room>,
) = bool
```

Fills an answer that tells the sender of a message that nobody here serves its port (RFC 1122,
4.1.3.1). Gives false when nothing has to be said, or the answer has no room for 96 bytes.

### Net::TCP

TCP: a stream of bytes to a port of another computer, in order and without gaps, after RFC 9293.

```
type Stage: choice -> u8 {
    Closed
    Listening
    Joining
    Answering
    Open
    Resting
    Cutting
}
```

Joining and Answering wait for the other end to agree. Open carries bytes, also when one end sends
no more. Resting only answers for a while, and Cutting tells the other end of the end.

```
type Room: usize ? 64..65_535
```

The bytes that a stream keeps in each direction.

```
type Stream<room: Room>: record {
    stage: Stage
    address: IP::Address
    port: u16
    own_port: u16
    outgoing: Outgoing::Outgoing<room>
    incoming: Incoming::Incoming<room>
    was_ended_first: bool
    opened_at: Time::Moment
    heard_at: Time::Moment
}
```

heard_at is when the other end said something last while the stream waits for its end, or when the
stream began to rest.

```
type Backlog<count: usize>: record {
    wishes: Bounded<Wishes::Wish, count>
}
```

Wishes to open a stream that came while all streams of their port were busy.

```
clear(change stream: Stream<room>) = none
```

Makes a stream that is closed. Call it once before anything else here.

```
open(
    change stream: Stream<room>,
    address: IP::Address,
    port: u16,
    own_port: u16,
    start: u32,
    now: Time::Moment,
) = none
```

Begins to open a stream. own_port is one that no other stream here has. start is the number of the
first byte: take a random one each time, so nobody can guess it (RFC 6528).

```
listen(change stream: Stream<room>, own_port: u16, start: u32, now: Time::Moment) = none
```

Waits for somebody who opens a stream to own_port. start is as for open.

```
close(change stream: Stream<room>) = none
```

Says that no more bytes follow. Those that were written still go out, and bytes still come in until
the other end ends as well or says nothing for a minute.

```
cut(change stream: Stream<room>) = none
```

Ends a stream at once. Bytes that are on their way are lost, and the other end is told.

```
measure_open_time(stream: Stream<room>, now: Time::Moment) = Time::Span
```

How long ago a stream was opened, as long as it is open, and 0 otherwise.

```
is_idle(stream: Stream<room>) = bool
```

Tells whether a stream can be used for a new one. The other end of one that rests has all bytes.

```
has_ended(stream: Stream<room>) = bool
```

Tells whether the other end sends nothing more and all of its bytes were read.

```
count_free_bytes(stream: Stream<room>) = usize
```

How many bytes write takes at this moment.

```
is_free(stream: Stream<room>) = bool
```

Tells whether the other end has all that was written before.

```
write(change stream: Stream<room>, bytes: [u8; ..65_535]) = bool
```

Keeps bytes until the other end has them. Gives false, and keeps nothing, when there is no room for
all of them.

```
read(change stream: Stream<room>, change list: Bounded<u8, size>) = usize
```

Adds the bytes that have come to a list, as far as it has room, and gives their count.

```
receive(
    change stream: Stream<room>,
    packet: [u8; ..1500],
    part: Header::Part,
    now: Time::Moment,
) = bool
```

Reads a segment. Gives false when it is for another stream, or nobody listens at its port. When no
stream of the program takes a segment, refuse says so to the sender.

```
update_stage(change stream: Stream<room>, now: Time::Moment) = Stage
```

Says how far a stream is, and closes one that has rested or waited for long enough.

```
transmit(
    change stream: Stream<room>,
    change host: IP::Host,
    now: Time::Moment,
    change packet: Bounded<u8, size>,
) = bool
```

Fills a packet with the next segment that is due, and gives true when there is one. The packet needs
room for 44 bytes. Call it until it gives false, at least every 100 ms.

```
read_port(packet: [u8; ..1500], part: Header::Part) = u16
```

The port that a segment is for, or 0 when it is damaged.

```
refuse(
    change host: IP::Host,
    packet: [u8; ..1500],
    part: Header::Part,
    change answer: Bounded<u8, size>,
) = bool
```

Fills a packet that tells the sender of a segment that nobody here knows its stream. Gives false
when nothing has to be said, or the packet has no room for 40 bytes.

```
keep_wish(
    change backlog: Backlog<count>,
    packet: [u8; ..1500],
    part: Header::Part,
    port: u16,
    now: Time::Moment,
) = bool
```

Keeps a segment that no stream has taken, when it is a wish for this port, and gives false
otherwise. Without room the wish is left out, and its sender asks again by itself.

```
take_wish(
    change backlog: Backlog<count>,
    change stream: Stream<room>,
    now: Time::Moment,
) = none
```

Lets a stream that listens take the wish that has waited longest. Call it right after listen.

## Services

### Net::DHCP

The messages by which a computer gets its address on a network (RFC 2131 and RFC 2132).

```
server_port: u16 = 67
```

```
client_port: u16 = 68
```

```
discover: u8 = 1
```

The kinds of messages. A client sends discover, request, decline, release and inform. A server sends
offer, agree and refuse.

```
offer: u8 = 2
```

```
request: u8 = 3
```

```
decline: u8 = 4
```

```
agree: u8 = 5
```

```
refuse: u8 = 6
```

```
release: u8 = 7
```

```
inform: u8 = 8
```

```
nobody: IP::Address = [0, 0, 0, 0]
```

The address of a computer that has none yet, and what stands for a missing one in a message.

```
packet_size: usize = 328
```

The bytes of a packet with a message in it.

```
type Message: record {
    kind: u8
    is_question: bool
    number: u32
    card: Ethernet::Card
    current: IP::Address
    given: IP::Address
    relay: IP::Address
    wanted: IP::Address
    server: IP::Address
    mask: IP::Address
    way_out: IP::Address
    names: IP::Address
    seconds: u32
}
```

current is the address that the client has, given the one that it gets, and wanted the one that it
asks for. A field that a message doesn't have is 0.

```
begin(kind: u8, is_question: bool, number: u32, card: Ethernet::Card) = Message
```

A message with nothing in it but its kind and what names the client.

```
read(packet: [u8; ..1500], message: UDP::Message) = Maybe<Message>
```

Gives Nothing for a UDP message that is none of these, has no kind, or is for a card of another sort
than Ethernet.

```
write(
    change host: IP::Host,
    change packet: Bounded<u8, room>,
    to: IP::Address,
    message: Message,
) = bool
```

Gives false when the packet has less room than packet_size.

### Net::DHCP::Client

Gets an address for this board and keeps it as long as the network allows (RFC 2131, 4.4).

```
type Stage: choice -> u8 {
    Looking
    Asking
    Bound
}
```

Looking: it asks everybody for an address. Asking: it has an offer and accepts it. Bound: it has an
address.

```
type Client: record {
    stage: Stage
    card: Ethernet::Card
    number: u32
    network: DHCP::Message
    begun_at: Time::Moment
    span: Time::Span
    asked_at: Time::Moment
    pause: Time::Span
    tries: u8
    is_waiting: bool
}
```

network is what the client was told, with its address in given. It holds for span from begun_at on.
asked_at, pause, tries and is_waiting, for an answer, belong to the last question.

```
clear(change client: Client, change host: IP::Host, card: Ethernet::Card, seed: u32) = none
```

Begins to look for an address. seed should be another number after each start, so that two boards
that start together don't ask in step.

```
has_address(client: Client, now: Time::Moment) = bool
```

```
find_next_computer(client: Client, address: IP::Address) = IP::Address
```

The computer that a packet to an address goes to first. It is the router for one outside of this
network, and for all when the server didn't say how large the network is.

```
transmit(
    change client: Client,
    change host: IP::Host,
    now: Time::Moment,
    change packet: Bounded<u8, room>,
) = bool
```

Fills a packet with room for DHCP::packet_size bytes with the next question, when one is due. Call
it often. When the time of the address is over, it takes the address from the host.

```
receive(
    change client: Client,
    change host: IP::Host,
    packet: [u8; ..1500],
    message: UDP::Message,
    now: Time::Moment,
) = bool
```

Reads a message that has come. Gives true when the address of the host has changed, so every stream
that is open has lost its end here.

### Net::DHCP::Server

Gives addresses to the computers on a cable (RFC 2131, 4.3).

```
type Size: usize ? 1..250
```

```
type Place<count: Size>: usize ? 0..(count - 1)
```

```
type Lease: record {
    card: Ethernet::Card
    is_used: bool
    is_blocked: bool
    begun_at: Time::Moment
    span: Time::Span
}
```

An address that is given away. A card that had one gets it again, also when its time is over, as
long as nobody else needs it. is_blocked says that a stranger was seen with it.

```
type Server<count: Size>: record {
    first: IP::Address
    bits: u8 ? 0..30
    way_out: IP::Address
    names: IP::Address
    span: Time::Span
    leases: [Lease; count]
}
```

The server gives count addresses from first on, in a network of bits, for span. DHCP::nobody for the
router in way_out or the name server in names leaves that one out.

```
clear(change server: Server<count>) = none
```

```
receive(
    change server: Server<count>,
    change host: IP::Host,
    packet: [u8; ..1500],
    message: UDP::Message,
    now: Time::Moment,
    change answer: Bounded<u8, room>,
) = bool
```

Gives true when answer holds a packet to send. A question counts for nothing when answer has less
room than DHCP::packet_size.

### Net::DNS

Finds the address of a computer by its name (RFC 1035).

```
type Stage: choice -> u8 {
    Idle
    Asking
    Known
    Missing
    Silent
}
```

Idle: nobody has asked. Missing: the network says that no computer has this name. Silent: no server
has answered.

```
type Finder: record {
    stage: Stage
    is_written: bool
    name: Bounded<u8, 253>
    address: IP::Address
    number: u16
    port: u16
    asked_at: Time::Moment
    pause: Time::Span
    tries: u8
    known_at: Time::Moment
    span: Time::Span
}
```

number and port are other ones for each question. span is how long the address is good, and
is_written says that the address stood in the place of the name, so it is always good.

```
server_port: u16 = 53
```

```
clear(change finder: Finder) = none
```

```
find(change finder: Finder, name: [u8; ..256], seed: u32) = bool
```

seed has to be a number that nobody can guess. An address in the place of a name is known at once.
Gives false for a text that is neither, and leaves the finder as it was.

```
find_address(finder: Finder, now: Time::Moment) = Maybe<IP::Address>
```

Gives Nothing when the address is not known or its time is over.

```
transmit(
    change finder: Finder,
    change host: IP::Host,
    server: IP::Address,
    now: Time::Moment,
    change packet: Bounded<u8, room>,
) = bool
```

Fills a packet with the question for a server, when it is time to ask. Call it often. Room for 300
bytes is enough for each name.

```
receive(
    change finder: Finder,
    server: IP::Address,
    packet: [u8; ..1500],
    message: UDP::Message,
    now: Time::Moment,
) = bool
```

Gives true when the message answers the question, so stage says what is known. A server that has
trouble is asked again.

### Net::SNTP

Gets the time of day from a server (RFC 4330), to about the time that a message takes.

```
type Stamp: record {
    seconds: u64
    thousandths: Part
}
```

A time of day: the seconds since the beginning of 1970 in UTC, and the thousandths behind them.

```
type Part: u16 ? 0..999
```

```
type Clock: record {
    is_set: bool
    is_asking: bool
    heard: Stamp
    heard_at: Time::Moment
    silent_for: u64
    number: u64
    port: u16
    asked_at: Time::Moment
    pause: Time::Span
    tries: u8
}
```

heard is the time of day at the moment heard_at, and silent_for is how many seconds before that
moment the server spoke last.

```
server_port: u16 = 123
```

```
clear(change clock: Clock) = none
```

```
find_time(clock: Clock, now: Time::Moment) = Maybe<Stamp>
```

Nothing until a server has told the time. It holds for 49 days without a call of transmit.

```
find_age(clock: Clock, now: Time::Moment) = Maybe<u64>
```

The seconds since the server spoke last. A crystal drifts by up to some seconds in a day.

```
transmit(
    change clock: Clock,
    change host: IP::Host,
    server: IP::Address,
    seed: u64,
    now: Time::Moment,
    change packet: Bounded<u8, room>,
) = bool
```

Gives true when packet, which needs room for 76 bytes, holds a question. Call it often, also when no
server answers. seed is a number that nobody can guess, another one each time.

```
receive(
    change clock: Clock,
    server: IP::Address,
    packet: [u8; ..1500],
    message: UDP::Message,
    now: Time::Moment,
) = bool
```

Gives true when the message has set the clock. A server that isn't sure of the time sets nothing,
and one that wants to be left alone is asked as seldom as can be.

## Routers

### Net::Router

Decides which packets go from one cable to another, and hides a network behind one address (NAT).

```
type Side: record {
    address: IP::Address
    most: u16
    hides: bool
}
```

One cable, and the router's own address on it. most is the longest packet that it carries. With
hides, all that leaves by it seems to come from that address.

```
type Counts: record {
    carried: u32
    damaged: u32
    refused: u32
    lost_way: u32
    full: u32
}
```

```
type Router<sides: usize, flows: Flows::Size>: record {
    sides: [Side; sides]
    table: Flows::Table<flows>
    tidied_at: Time::Moment
    host: IP::Host
    report_pace: ReportPace::ReportPace
    counts: Counts
}
```

```
type Wish: record {
    from_side: u8
    to_side: u8
    protocol: u8
    from: IP::Address
    to: IP::Address
    to_port: u16
}
```

A conversation that somebody wants to begin. to_port is 0 for a ping.

```
type Verdict: choice -> u8 {
    Pass
    Refuse
    Ignore
}
```

Refuse tells the sender, and Ignore stays silent.

```
type Decision: choice -> u8 {
    Leave
    Here
    Reply
    Carry: Routes::Way
}
```

Carry: send the packet, which has changed in place, on this way. Here: it is for the router itself.
Reply: send answer back where the packet came from.

```
open(change router: Router<sides, flows>) = none
```

Leaves the sides as they are. The program sets them.

```
forward(
    change router: Router<sides, flows>,
    routes: [Routes::Route; ..256],
    from_side: u8,
    change packet: Bounded<u8, room>,
    change answer: Bounded<u8, space>,
    now: Time::Moment,
    rules: (Wish) -> Verdict,
) = Decision
```

Decides about a packet that has come in by a side. The rules are asked once for each new
conversation. An answer with room for 96 bytes fits every reply.

```
is_own(router: Router<sides, flows>, address: IP::Address) = bool
```

```
find_longest_packet(router: Router<sides, flows>, side: u8) = u16
```

```
find_address(router: Router<sides, flows>, side: u8) = IP::Address
```

```
is_hiding(router: Router<sides, flows>, side: u8) = bool
```

### Net::Router::Routes

Which way a packet goes. The route that shares the longest part of the address wins.

```
type Route: record {
    network: IP::Address
    bits: IP::Bits
    side: u8
    next: IP::Address
}
```

A route: the addresses that begin with the first bits of network lie behind side. next is the router
to give the packet to, or 0.0.0.0 when the computer is on that cable itself.

```
type Way: record {
    side: u8
    next: IP::Address
}
```

Where to send a packet: the side, and the computer on its cable that gets it.

```
direct: IP::Address = [0, 0, 0, 0]
```

```
find(routes: [Route; ..256], address: IP::Address) = Maybe<Way>
```

```
lies_behind(routes: [Route; ..256], address: IP::Address, side: u8) = bool
```

```
is_whole_network(routes: [Route; ..256], address: IP::Address) = bool
```

Tells whether an address stands for all computers on a cable of the router. A network of two
computers has none (RFC 3021).

### Net::Router::Flows

The conversations that go through a router, and who began each one (RFC 3022).

```
type Ends: record {
    protocol: u8
    from: IP::Address
    from_port: u16
    to: IP::Address
    to_port: u16
}
```

The two ends of a packet. A ping has its number as the port of the end that asks.

```
type Flow: record {
    is_used: bool
    protocol: u8
    inner: IP::Address
    inner_port: u16
    outer: IP::Address
    outer_port: u16
    shown: u16
    side: u8
    has_answer: bool
    has_inner_end: bool
    has_outer_end: bool
    heard_at: Time::Moment
}
```

A conversation that inner began with outer from a side. shown is the port that the outer end sees
when the inner network is hidden, and otherwise 0.

```
type Size: usize ? 1..32_768
```

How many conversations a table can hold. The ports that they show lie from 32,768 up.

```
type Table<count: Size>: record {
    flows: [Flow; count]
    by_ends: Links::Links<count>
    by_port: Links::Links<count>
    turn: Place<count>
}
```

by_ends leads from both ends of a conversation to its place, and by_port from the port that it
shows. turn is the place that was given out last.

```
type Place<count: Size>: usize ? 0..(count - 1)
```

```
type Known<count: Size>: record {
    place: Place<count>
    is_answer: bool
}
```

The conversation of a packet. is_answer says that the packet comes from its outer end.

```
clear(change table: Table<count>) = none
```

```
turn_ends(ends: Ends) = Ends
```

The ends of a packet that goes the other way.

```
find_inner_ends(flow: Flow) = Ends
```

```
forget_old(change table: Table<count>, now: Time::Moment) = none
```

Forgets the conversations that are over. Without a call in 48 days an old one looks new.

```
is_alive(flow: Flow, now: Time::Moment) = bool
```

```
find_known(table: Table<count>, ends: Ends, now: Time::Moment) = Maybe<Known<count>>
```

Finds the conversation of a packet between two ends that see each other's true addresses.

```
find_going_out(table: Table<count>, ends: Ends, now: Time::Moment) = Maybe<Place<count>>
```

Finds the conversation of a packet that comes from its inner end.

```
find_coming_in(
    table: Table<count>,
    ends: Ends,
    is_hidden: bool,
    now: Time::Moment,
) = Maybe<Place<count>>
```

Finds the conversation of a packet that comes from its outer end. is_hidden says that the packet was
sent to the router's own address and to the port that it shows.

```
begin(
    change table: Table<count>,
    ends: Ends,
    side: u8,
    is_hidden: bool,
    now: Time::Moment,
) = Maybe<Place<count>>
```

Remembers a new conversation. Gives Nothing when the table is full of ones that are alive, so a
flood of new ones never ends an old one.

```
note(
    change table: Table<count>,
    place: Place<count>,
    is_answer: bool,
    is_end: bool,
    now: Time::Moment,
) = none
```

Notes a packet of a conversation. is_end says that its sender has ended a stream of TCP.

```
cut(change table: Table<count>, place: Place<count>) = none
```

Notes that a stream has ended in both directions at once.

```
begin_again(change table: Table<count>, place: Place<count>) = none
```

Notes that the inner end opens a stream between the same ends again.

## Tools on Linux

### Linux::Sockets

TCP connections of a program on Linux, without ever waiting for them.

```
type Address: record {
    host: [u8; 4]
    port: u16
}
```

Where a connection leads: four numbers that name a computer, and a port on it.

```
type Stage: choice -> u8 {
    Closed
    Joining
    Open
}
```

```
type Stream<room: usize>: record {
    stage: Stage
    handle: usize
    address: Address
    waiting: Bounded<u8, room>
    wants_end: bool
    has_sent_end: bool
    other_ended: bool
    opened_at: Time::Moment
    moved_at: Time::Moment
}
```

waiting holds up to room bytes that the network has not taken yet, and moved_at is when it last took
or brought some. After close a stream stays Open until both ends have ended.

```
type Listener: record {
    handle: usize
}
```

A port on which a program waits for others.

```
read_address(text: [u8; ..64]) = Maybe<Address>
```

Reads an address such as 192.168.1.20:1883. Nothing stands for any other text.

```
clear(change stream: Stream<room>) = none
```

Makes a stream that is closed. Call it once before anything else here.

```
open(change stream: Stream<room>, address: Address) = none
```

Begins to open a connection. Ask update_stage for the rest. One that is open is cut first.

```
update_stage(change stream: Stream<room>) = Stage
```

Says how far a connection is, and sends what waits. It goes back to Closed when nobody answers at
the address, and after both ends have ended.

```
close(change stream: Stream<room>) = none
```

Says that no more bytes follow. Those that were written still go out while the program calls
update_stage, and bytes still come in. A stream on which nothing moves for a minute then is cut.

```
cut(change stream: Stream<room>) = none
```

Ends a connection at once. Bytes that wait are lost, and the other end is told that it broke.

```
has_ended(stream: Stream<room>) = bool
```

Tells whether the other end sends nothing more and all of its bytes were read.

```
measure_open_time(stream: Stream<room>) = Time::Span
```

How long ago a stream was opened, as long as it is open, and 0 otherwise.

```
measure_silence(stream: Stream<room>) = Time::Span
```

How long ago the network last took or brought some bytes, as long as a stream is open, and 0
otherwise.

```
read(change stream: Stream<room>, change list: Bounded<u8, size>) = usize
```

Adds the bytes that have come to a list, as far as it has room, and gives their count. After the
last ones has_ended is true, and the program can still answer.

```
is_free(change stream: Stream<room>) = bool
```

Tells whether the network has all that was written before.

```
count_free_bytes(change stream: Stream<room>) = usize
```

How many bytes write takes at this moment.

```
write(change stream: Stream<room>, bytes: [u8; ..65_536]) = bool
```

Keeps bytes until the network has them. Gives false, and keeps nothing, when there is no room for
all of them.

```
clear_listener(change listener: Listener) = none
```

Makes a listener that waits for nobody. Call it once before anything else with it.

```
listen(change listener: Listener, address: Address) = bool
```

Lets others connect to an address of this computer. The host 0.0.0.0 stands for all of its networks,
and 127.0.0.1 for programs on this computer alone. With the port 0, Linux chooses one.

```
find_port(listener: Listener) = u16
```

The port on which a listener waits, or 0 when it waits for nobody.

```
accept(change listener: Listener, change stream: Stream<room>) = bool
```

Takes the next connection that somebody has made, into a stream that is closed. Gives false when
there is none.

```
stop(change listener: Listener) = none
```

Lets nobody connect any more. Connections that were taken stay.

### Linux::Sockets::Sleep

Fills a list for Linux::Handles::wait_for_any, which sleeps until something comes for a connection.

```
add_listener(change list: Bounded<Handles::Watched, 32>, listener: Sockets::Listener) = none
```

Wakes the program when somebody connects.

```
add_stream(
    change list: Bounded<Handles::Watched, 32>,
    stream: Sockets::Stream<room>,
    takes_bytes: bool,
) = none
```

Wakes the program when bytes have come, unless takes_bytes says that it has no room for them, and
when Linux takes bytes that wait or a connection is made.
