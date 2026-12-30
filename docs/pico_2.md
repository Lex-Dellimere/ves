# A Pico 2, step by step

Each step below adds one new part of the chip and needs only what the steps before it have proven. So when a step fails, look at its new part first.

```mermaid
flowchart TB
    blink[1. blink: the chip starts] --> hello[2. hello: text over the USB cable]
    hello --> light[3. usb_light: messages in both directions]
    hello --> values[4. chip_values: the converter]
    light --> log[5. temperature_log: the flash]
    values --> log
    light --> picture[6. shared_picture: work shared with a computer]
    hello --> card[7. usb_network_card: a network over the USB cable]
    values --> card
    card --> tls[8. report_over_tls: the source of noise and TLS]
    hello --> place[9. satellite_place: a serial port and a second part]
```

1. **`examples/blink`.** The light goes on and off every half second. The chip has found its program, its crystal and its clocks run, and a pin moves. `boards/Pico2/first light.md` says what other flashes mean.
2. **`examples/hello`.** A line comes each second. The USB cable carries text to the computer. When the light of step 1 works and no port appears, the fault is in the cable or in the USB part.
3. **`examples/alph/usb_light`.** Ten commands switch the light ten times, though every third frame is damaged on purpose. Bytes come through in both directions, and no command is carried out twice.
4. **`examples/telemetry/chip_values`.** The temperature of the chip comes and moves when you lay a finger on it. The converter measures.
5. **`examples/readings/temperature_log`.** Measurements outlive a pulled cable. The flash takes them while the program runs. When the light flashes and the numbers begin again at 1 after each start, look at the flash.
6. **`examples/alph/shared_picture`.** The board and the computer each do a part of one picture, and one goes on alone when the cable is pulled.
7. **`examples/net/usb_network_card`.** A browser shows a page from `http://10.7.0.1`. The board has become a network card and speaks IP, TCP and HTTP.
8. **`examples/tls/report_over_tls`.** Temperatures arrive sealed. New here are the source of noise, whose tests the log reports, and the arithmetic of TLS, which takes some time at each new stream.
9. **`examples/nmea/satellite_place`.** A receiver on pins 1 and 2 tells its place. This is the first step with wires, so look at them first.

Each folder but the first two holds a page `how to run.md` with every command. All nine have run on the simulated Pico 2. None has run on a physical one yet.
