# A page over TLS

A program on your computer asks a web server for a page over TLS 1.3, and knows the server by its public key.

Type every command in the folder `veslang`.

## 1. Build the program

```bash
build/ves build examples/tls/ask_over_tls
```

## 2. Start a server

These commands make a key and a certificate in `/tmp`, and a server that gives out the files of this folder:

```bash
openssl genpkey -algorithm ed25519 -out /tmp/ves.key
```

```bash
openssl req -new -x509 -key /tmp/ves.key -subj /CN=ves.test -days 30 -out /tmp/ves.pem
```

```bash
openssl s_server -accept 127.0.0.1:4433 -cert /tmp/ves.pem -key /tmp/ves.key -tls1_3 -WWW
```

## 3. Ask it for a page

In a second terminal, the first command keeps the public key of the server, and the second one asks for a file:

```bash
key=$(openssl pkey -in /tmp/ves.key -pubout -outform DER | tail -c 32 | od -An -v -tx1 | tr -d ' \n')
```

```bash
examples/tls/ask_over_tls/build/program 127.0.0.1:4433 ves.test /README.md $key
```

The file appears. With another digit in the key the program writes `this server has another key`, and asks for nothing.
