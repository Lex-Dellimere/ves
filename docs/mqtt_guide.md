# Guide to MQTT

Longer explanations to the module in `docs/mqtt.md`.

## MQTT

The client speaks MQTT 3.1.1 over any line of bytes that keeps them in order, such as TCP or a serial line to a modem.

A reactor calls `open` once, in `on start`, and `begin` each time the line is new. Then it gives each byte that arrives to `receive`, and calls `transmit` until it gives false, with its bytes going out on the line. When `is_lost` says true, it closes the line and opens another one.

```mermaid
sequenceDiagram
    participant Program
    participant Client
    participant Broker
    Program->>Client: begin
    Client->>Broker: greeting with the name of the client
    Broker->>Client: welcome
    Client->>Broker: all wishes in one packet
    Client->>Broker: messages without an answer, in their old order
    Broker->>Client: messages for the client
    Client->>Broker: answers to them
```

**Secrets.** MQTT carries none. The broker and everybody on the way can read the messages and the password. A message that Seal has sealed stays closed to them.

**Twice.** After `begin`, messages that nobody has confirmed go out again. So a message that is sent AtLeastOnce arrives, and it may come twice. Use Command inside of the messages for what must be done once.

**Memory.** Keep the client outside of the reactor, in a var whose claim is `zeroed`, and let the reactor own it. `room` is the longest packet. `kept` is how many messages wait for the broker.

**How many to keep.** Where each message that comes makes the program send one, take for `kept` twice the number of messages that the broker sends without an answer. That is 40 for Mosquitto. The client confirms late when it is half full, so `publish` says Full only after a cut of the line. Call `put_back` then.

**put_back.** The broker sends the message again on the next line, and until then the client takes no other message, so their order stays. `is_lost` asks for a new line once half of the places are free and every other message is confirmed.

**Only the newest value.** A full client keeps the oldest messages and refuses new ones. After a minute without a line, the broker would first get values that are a minute old. Where only the newest value counts, such as a temperature, publish while `count_waiting` is 0 and leave the value out otherwise. Where every value counts, put its time or its number into the message, or keep it in Readings.

**A broker that sends much at once.** 32 messages can wait for their answer. The client leaves the next one as if the program had put it back, confirms the 32, and asks for a new line, where the rest comes. MQTT 3.1.1 has no word by which a client limits the broker.

**Wishes.** Call `subscribe` once for each topic, best before `begin`. The client tells the broker all wishes each time the line is new, since a broker may have forgotten them. The broker then sends the messages that are kept there once more. All wishes together have to fit into one packet. Subscribed is false when the broker refuses one, or grants it AtMostOnce where AtLeastOnce was asked for.

**Topics.** `+` stands for one part between two slashes, and `#` for all that follows. Each takes a whole part. A topic has to be UTF-8. A broker cuts the line for any other one, and it would come again on each new line, so the client refuses it.

**Card.** The broker keeps the wishes of a name while its client is away, so each client has another name. When the client goes quiet, the broker sends `last_words` to `last_topic`, unless that is empty. A password without a user is left out.

**Silence.** The client pings when it was quiet for half of `keep_alive`, and also when it has heard nothing for as long. The broker counts as gone half of `keep_alive` after the first ping without an answer. A greeting without an answer counts as lost after all of it.

**Delivered.** It names the number of the packet. `last_number` of the client holds the number of a message right after `publish` has kept it. The answers come in the order of the messages from a broker that keeps MQTT-4.6.0-2.
