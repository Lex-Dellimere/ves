# Guide to HTTP

Longer explanations to the modules in `docs/http.md`.

## HTTP

The module takes bytes and gives bytes, so it runs over Net::TCP on a board and over Linux::Sockets on Linux. On a board, use
`HTTP::WebServer`, which also looks after the streams.

One stream carries one question. After the answer the program closes the stream, and the browser opens another one for its next
question. Browsers also open streams ahead and stay silent on them. Give each one a few seconds, and then cut it off.

It carries no secret and proves nobody, so a page that switches something belongs on a line that you trust.

**What switches something takes a POST.** A browser may load a link before anybody has clicked it, and so do programs that search or show a
preview. So a GET only reads. `answer` with OnlyPost refuses every other method for a path that changes something, and OnlyGet those for a path
that only shows. `examples/http/web_page` has both.

A page from somewhere else in the same browser can send the same POST to the board. Where that does harm, put a random word into the form, and
do nothing for a body without it.

## HTTP::WebServer

The server keeps a fixed number of places for visitors, a list of up to eight more who wait, and their questions. A program does this
every millisecond:

1. It gives each packet that comes to `receive`, and calls `TCP::refuse` for one that is for nobody.
2. It calls `update` with a random number.
3. It calls `take_question` until that gives Nothing, and gives an answer to each ticket.
4. It calls `transmit` until that gives false, and sends each packet.

The answer may come later than the question, for example after a sensor was read. A ticket whose visitor has left answers nobody, also when
somebody else has the place by then. A visitor has five seconds to ask, and leaves 15 seconds after it came.

An answer has to fit into the stream with its front, which takes up to 200 bytes. The visitor gets the status 500 when it doesn't.
`examples/http/web_page` is a whole program.

## HTTP::Client

A program writes a question with `ask` or `send`, gives it to a stream, and gives each byte that comes back to `receive`. When the stream
has ended, it calls `end` once, because a server may end a page by closing the stream.

The body of a reply comes with a size, in pieces, or up to the end of the stream, and the module puts all three into `body`. A reply that is
longer than `body` needs a program that clears it after each round. An update of 200 kilobytes then passes through 4 kilobytes of memory.

Each question asks the server to close the stream afterwards. The module follows no redirection: a status from 301 to 308 is a reply like
any other. It doesn't ask for packed pages, and a page that a server packs anyway comes as it was sent.

It carries no secret either. For a server that asks for TLS, put `TLS` between it and the stream.
