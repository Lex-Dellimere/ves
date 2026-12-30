# Reports over TLS

A Pico 2 shows itself to your computer as a network card. Every two seconds it tells an MQTT broker there how warm its chip is, sealed
by TLS 1.3 with a secret that both ends know.

Type every command in the folder `veslang`. What to do when a step doesn't go as written stands in
`examples/alph/usb_light/how to run.md`.

## 1. Give the board a secret of its own

Everybody can read the secret in `src/secret.ves`. This command writes 32 new bytes. Put them in the place of the old ones:

```bash
openssl rand 32 | od -An -v -tx1 | tr a-f A-F | sed 's/ \(..\)/ 0x\1,/g'
```

## 2. Put the program on the board

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/tls/report_over_tls
```

## 3. Read the reports

Wait about five seconds until the computer has its address, `10.7.0.2`. Then start the small broker, which needs
SBCL and OpenSSL. On Debian and Ubuntu `apt install sbcl openssl` brings both:

```bash
sbcl --script examples/tls/report_over_tls/show_reports.lisp
```

It writes `the board is there, over TLSv1.3`, and then a line such as `board/temperature 27.1` every two seconds. With another secret on
one of the two sides it writes that the board is gone, and no report comes.

So far this has run on the simulated board, with the network of Linux at the other end. The noise of a true chip has not been measured.
