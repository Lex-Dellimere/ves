# The board as a network card

A Pico 2 shows itself to your computer as a network card. It gives the computer an address and answers a browser, with nothing
installed and no admin rights. The page shows how warm the chip is and switches the green light. Everything on the board, from the
USB blocks to HTTP, is written in Ves.

Type every command in the folder `veslang`. What to do when a step doesn't go as written stands in
`examples/alph/usb_light/how to run.md`.

## 1. Put the program on the board

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/net/usb_network_card
```

## 2. Open the page

Wait about five seconds, and open `http://10.7.0.1` in a browser. Your Wi-Fi goes on as before, since the board gives no way to the
Internet.

- **The browser finds nothing.** Type `ip -brief address`. A line with `enx020000000702` and `10.7.0.2/24` means that the card and its
  address are there. A line without an address means that no program on the computer asks for one. NetworkManager does, and most
  desktops have it.
- **There is no such line.** Unplug the board and plug it in again without the button.

## 3. Read the log over the same cable

```bash
build/ves listen
```

It shows `the laptop uses the network card` when the computer has switched the card on. Ctrl C ends it.

So far this has run on the simulated board, with the network of Linux at the other end.
