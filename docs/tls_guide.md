# Guide to TLS

Longer explanations to the modules in `docs/tls.md`.

## TLS

**Nobody outside of this project has checked this client yet.** Read this part before you trust it with anything.

What it checks, and what ends the talk when it doesn't hold:

- The server has the private half of the public key that the program names in `open_by_key`, or the secret that it gives to `open_by_secret`.
  There is no function that opens a talk without one of the two.
- Both ends have seen the same messages of the handshake, byte for byte.
- No sealed record was changed, repeated, left out or moved, and none came from somebody without the keys.
- The version is 1.3, and the server has chosen nothing that the client did not offer.

What it doesn't check:

- **The certificate.** The client passes over it. It reads no chain and no authority, so it can't know a server whose key the program doesn't have.
- **The name and the port.** `wish.name` only tells the server which name you want. A certificate for another name is taken when the key is right.
  One key often serves several ports, and somebody on the way can lead the stream to another one of them. Name what the stream carries in
  `wish.protocol`, such as mqtt. A server that names another protocol is refused, but many name none, and only `client.has_protocol` tells you
  that this one agreed. Look at it before the first message goes out, when that holds a password.
- **The date.** A certificate that is over, or was called back, is taken when the key is right. When a key is stolen, the programs that know it need
  a new one.
- **Who else has the secret.** Everybody who has a shared secret can play the server for all others with the same one. Give each board its own.
- **The end of the stream.** When somebody cuts the stream, no record says so. Ask `has_ended` of the stream in each round, and take a stream that ends
  before Ended came as cut off. Ended comes only after Opened, and only from the server itself.
- **Who refuses.** Before Opened anybody on the way can end the talk, and then it is Broken with Refused.
- **The time.** Somebody who changes the size of a record lets both ends wait for each other. Give the talk a limit, with `Sockets::measure_silence` on Linux
  or `TCP::measure_open_time` on a board.
- **Your random bytes.** Whoever can guess the first 32 seeds of a talk that `open_by_key` has begun can read all of it. The build refuses a program that
  gives the same seeds to two talks, but it can't see where they come from.

It works over `Net::TCP` on a board and over `Linux::Sockets` on Linux, with X25519 and ChaCha20-Poly1305 with SHA-256.

**The proof of the server.** `open_by_key` takes the public key of the server, Ed25519 or P-256, and the server has to sign with it. `open_by_secret` takes a
secret of 16 to 64 random bytes that both ends have, with a name for it. A password is not safe there, since whoever hears the first record
can try guesses. Bytes that are all the same are refused, since a board reads such ones from memory where nobody has put a secret.
A server has to keep its key when it renews its certificate, and `certbot --reuse-key` does that. Give the
program a second key, or a way to get one, before the first one goes.

This command prints the key of a server for `open_by_key`, 65 bytes for P-256. For Ed25519 write 32 in place of 65. Compare it with the
one on the server itself, since somebody on the way could show you another one:

```bash
openssl s_client -connect ves.test:443 < /dev/null | openssl x509 -pubkey -noout | openssl pkey -pubin -outform DER | tail -c 65 | od -An -v -tx1 | tr -d ' \n'
```

**The order.** `TLS::Pipe` stands between a stream and the client. Open the client with `pipe.going` as its line. Then a program does this in
each round:

1. It reads the stream into `pipe.coming`.
2. It calls `Pipe::go_on` until that gives NoNews. After Opened it may send, and after Arrived the message is in `pipe.buffer.body`.
3. It writes messages with `Pipe::send`, which gives false while there is no room.
4. It writes all of `pipe.going` to the stream, and clears it when the stream has taken it. The stream needs as much room as `going`.

**Secrets in memory.** The keys go with the last record of the client, so call `transmit` or `Pipe::go_on` after Ended and Broken too. `TLS::forget` and
the next open erase them as well. The last message of the server stays in the buffer until `Pipe::clear` erases it.


A record that is sealed has to reach the server, or the talk ends there. That is why a message without room gives false before it is sealed.
A program can also call `receive`, `transmit` and `send` of `TLS` by itself. Then it calls `transmit` after each news and each `send`, until that
gives false.

**The buffer.** A server may send records of up to 16,384 bytes, and then the buffer needs 16,640. The client asks for shorter ones in `most`, and
OpenSSL and GnuTLS follow that. With `most` at 1024 a buffer of 1041 bytes is enough. When a server doesn't follow, the client ends the talk with
TooLong.

**Random bytes.** The 64 seeds are new for each stream. `Random::Keys` gives them on Linux, and on a chip with `open_from` and a source that has been
tested.

**What it costs.** A client takes 808 bytes of memory beside its buffer, and less than 2,000 bytes of stack. On a RISC-V processor of 32 bits a handshake
takes 13.6 million instructions, 10.2 million of them in one call of `receive`, so its reaction needs `overrun drop`. A message of 512
bytes takes 64,000.

**How it was tested.** The key schedule gives the values of RFC 8448, which the IETF has published. The client talks to OpenSSL and GnuTLS, with a
million bytes in each direction, and to a server in Python that breaks one rule at a time. A handshake with one changed bit in any message
opens no talk. Other tests search the memory for keys that should be gone.

It has no certificate of its own and doesn't go on with an earlier talk. After Ended it can't send any more either, though TLS would allow that.

`examples/tls/ask_over_tls` asks a web server for a page. In `examples/tls/report_over_tls` a Pico 2 tells an MQTT broker how warm it is. Give the
handshake a limit of its own there, since `MQTT::is_lost` is true until `MQTT::begin`, which comes after Opened.
