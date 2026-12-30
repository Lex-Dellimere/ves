# A web page from the board

A Pico 2 answers a browser on your computer over its USB cable. The page shows how warm the chip is and switches the green
light. HTTP, TCP and IP on the board are Alph, written in Ves.

Type every command in the folder `veslang`. What to do when a step doesn't go as written stands in
`examples/alph/usb_light/how to run.md`.

## 1. Build the program for the computer

```bash
build/ves build examples/http/web_page/desk
```

## 2. Put the other one on the board

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/http/web_page/board
```

## 3. Open the page

```bash
sbcl --script examples/http/web_page/show.lisp
```

This needs SBCL, which `apt install sbcl` brings on Debian and Ubuntu. It sets the port `/dev/ttyACM0` and writes `the page is at http://127.0.0.1:8010`. For another port, write its name behind it.
Open that address in a browser. The page loads itself again every 5 seconds, and its button switches the light. Ctrl C in the
terminal ends it.

- **The browser waits and nothing comes.** Stop the script with Ctrl C, unplug the board, plug it in without the button, and
  start the script again.
- **`another program uses the port 8010`.** The script may run in another terminal already.

## Without the program on the computer

Linux can speak to the board itself, when you have admin rights and the package `net-tools`:

```bash
sudo slattach -L -p slip /dev/ttyACM0
```

In a second terminal:

```bash
sudo ip addr add 10.7.0.1 peer 10.7.0.2 dev sl0
```

```bash
sudo ip link set sl0 mtu 576 up
```

Then `ping 10.7.0.2` gets answers from the board, and the page is at `http://10.7.0.2`. Nobody has tried this way yet.
