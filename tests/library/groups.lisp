;;;; What the page of the library says at its head, and which files stand in which group.

(in-package :library-reference)

(defparameter *head*
  (format
   nil
   "~{~A~%~}"
   (list "# The library"
         ""
         (concatenate 'string
                      "Written by `tests/library/reference.lisp` from the sources. "
                      "The basic types and functions that need no module,")
         (concatenate 'string
                      "such as `Bounded`, `wrap` and `map`, stand in the "
                      "[reference](reference.md), and the cryptography in")
         (concatenate 'string
                      "[crypto_reference.md](crypto_reference.md). "
                      "These modules have pages of their own: [Net](net.md),")
         (concatenate 'string
                      "[HTTP](http.md), [MQTT](mqtt.md), [TLS](tls.md), [Link](link.md), "
                      "[Readings](readings.md), [Alph](alph.md), [Flight](flight.md),")
         (concatenate 'string
                      "[RadioControl](radio_control.md), [Rocket](rocket.md), "
                      "[Motor](motor.md), [Lidar](lidar.md), [Sensor](sensor.md)")
         (concatenate 'string
                      "and [Appliance](appliance.md) for the doors, heaters, mains, keys and "
                      "digits of ovens and washing machines.")
         (concatenate 'string
                      "[Telemetry](telemetry.md), [Signal](signal.md), "
                      "[Encoding](encoding.md), [Modbus](modbus.md), [Pattern](pattern.md)")
         (concatenate 'string
                      "and [NMEA](nmea.md) carry and read data, and "
                      "[the card logger](../examples/card_logger) shows how to use an SD card.")
         (concatenate 'string
                      "[Crypto](crypto.md) tells which function fits which job. The "
                      "[Pico 2](pico_2.md) and the [Pico](pico.md) have a page each."))))

(defparameter *own-pages*
  '("appliance" "flight" "http" "lidar" "link" "motor" "mqtt" "radio_control" "readings"
    "rocket" "sensor" "time" "tls"))

(defparameter *groups*
  '(("On every target"
     "core/atomic.ves" "stdlib/button.ves" "core/checksum.ves" "core/journal.ves" "core/memory.ves"
     "core/pool.ves" "stdlib/transform.ves" "core/allocator.ves" "stdlib/software_watchdog.ves"
     "stdlib/value_number.ves")
    ("Text, lists and queues"
     "stdlib/text.ves" "stdlib/list.ves" "stdlib/queue.ves" "stdlib/map.ves" "stdlib/set.ves")
    ("Sensors" "stdlib/sensor/bmp280.ves" "stdlib/sensor/lis3dh.ves")
    ("Files on a card"
     "stdlib/fat.ves" "stdlib/fat/formatting.ves" "stdlib/sd_card.ves" "stdlib/sd_card/bus.ves"
     "stdlib/sd_card/files.ves")
    ("Storage and pages of a kernel"
     "stdlib/ata_disk.ves" "stdlib/ata_disk/files.ves" "stdlib/block_cache.ves" "stdlib/block_cache/files.ves"
     "stdlib/pages.ves"
     "stdlib/pages/frames.ves" "stdlib/pages/user_space.ves" "stdlib/pages/user_memory.ves"
     "stdlib/elf.ves" "targets/BareX86_64/firmware.ves" "targets/BareX86_64/user_mode.ves")
    ("Readings, control and dates" "stdlib/filter.ves" "stdlib/pid.ves" "stdlib/date.ves")
    ("Telemetry" "stdlib/telemetry.ves")
    ("Signals" "stdlib/signal/*.ves")
    ("Encodings and Modbus" "stdlib/encoding/*.ves" "stdlib/modbus/*.ves")
    ("Patterns in text" "stdlib/pattern.ves" "stdlib/pattern/*.ves")
    ("Satellite receivers" "stdlib/nmea.ves" "stdlib/nmea/*.ves")
    ("Numbers" "stdlib/math/*.ves")
    ("Numbers and text" "stdlib/text/number_text.ves")
    ("Random numbers" "stdlib/random/*.ves")
    ("On a chip"
     "core/clock.ves" "stdlib/flash_pages.ves" "targets/Bare/boot.ves" "targets/Bare/pwm.ves")
    ("The STM32F405"
     "chips/STM32F405/stm32f405.ves" "chips/STM32F405/gpio.ves" "chips/STM32F405/uart.ves"
     "chips/STM32F405/i2c.ves" "chips/STM32F405/spi.ves" "chips/STM32F405/dma.ves"
     "chips/STM32F405/crashlog.ves")
    ("The RP2350" "chips/RP2350/rp2350.ves")
    ("The RP2040" "chips/RP2040/rp2040.ves")
    ("The RP2350 and the RP2040"
     "chips/RP2/rp2.ves" "chips/RP2/gpio.ves" "chips/RP2/uart.ves" "chips/RP2/i2c.ves"
     "chips/RP2/spi.ves" "chips/RP2/dma.ves" "chips/RP2/usb_serial.ves" "chips/RP2/crashlog.ves")
    ("A Linux process" "targets/Linux/linux.ves")
    ("Instructions" "core/arm.ves" "core/x86.ves")))

(defparameter *inner*
  '(("Linux" "log_" "report_fault" "end_by_policy" "wait_until" "wait_for_ever" "write_all")
    ("Memory" "may_change")
    ("Pool" "regain")
    ("SDCard" "fail" "judge")
    ("Chips::STM32F405" "has_float_unit" "has_memory_protection")
    ("Chips::RP2350"
     "has_float_unit" "has_memory_protection" "boot_block" "line_count" "cortex" "family")
    ("Chips::RP2040"
     "has_float_unit" "has_free_ticker" "boot_stage" "boot_place" "line_count" "family")))
