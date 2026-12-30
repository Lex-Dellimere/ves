# A web page over Wi-Fi

A Pico 2 has no radio. An ESP32-C6 beside it lends it one, and a browser in your network shows the temperature of the Pico 2.

Type the commands in the folder `veslang`. This has run on the simulated Pico 2 with a model of the ESP32. Nobody has tried it on two
physical boards yet.

## 1. Put ESP-Hosted on the ESP32

This program comes from Espressif, and needs their tools ESP-IDF. Their page
[Getting started](https://github.com/espressif/esp-hosted-mcu/blob/main/docs/getting-started-mcu.md) explains it in part 4, UART. Take version 3,
the example `examples/wifi/sta/cp`, and these settings:

- the transport is UART
- the speed is 921600 baud
- TX is GPIO 21 and RX is GPIO 20
- the checksum is on

## 2. Join the two boards with four wires

```mermaid
flowchart LR
    subgraph pico[Pico 2]
        send[pin 1, GP0]
        receive[pin 2, GP1]
        ground[pin 3, GND]
        start[pin 4, GP2]
    end
    subgraph radio[ESP32-C6]
        radio_receive[GPIO 20]
        radio_send[GPIO 21]
        radio_ground[GND]
        radio_start[EN or RST]
    end
    send --- radio_receive
    receive --- radio_send
    ground --- radio_ground
    start --- radio_start
```

Each board gets its power over its own USB cable. Join only these four pins, and never the 5 volts of both.

## 3. Name your network

Write its name and its password into `src/home.ves`.

## 4. Put the program on the Pico 2

Hold the BOOTSEL button, plug in the USB cable, and let the button go. Then type:

```bash
build/ves put examples/http/page_over_wifi
```

## 5. Open the page

The log says where the page is, such as `the page is at http://192.168.1.42`. This command shows the log:

```bash
cat /dev/ttyACM0
```

## What the log means

- `the ESP32 is silent, so it starts again`: no greeting came within five seconds. Look at the wires for GP0 and GP1, which go crosswise, and at
  the speed.
- `the network is gone, reason 201`: the ESP32 hears no network of this name. It uses 2.4 GHz only.
- `the network is gone, reason 15`: the password is wrong.
- `the ESP32 needs ESP-Hosted 3`: an older version is on it.
