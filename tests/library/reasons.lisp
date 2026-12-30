;;;; The functions that may change what their caller does not own, and why.

(in-package :closed-names)

(defparameter *reasons*
  (let ((ends "ends the program and gives nothing back")
        (log "writes to the log, which every reactor shares")
        (usb "the USB controller has no owner yet"))
    (list (cons "Bare::exit" ends)
          (cons "Bare::end_by_policy" ends)
          (cons "DoubleSteps::open" "opens the helper unit of its own core, and changes no value")
          (cons "Pending::set"
                "asks for an interrupt that the program has, as the tests of boards do")
          (cons "Pending::is_set" "holds the interrupts back only while it looks")
          (cons "UserMode::pause"
                "stops only a program of a user, and the kernel lets it go on or not")
          (cons "DMA::is_done" "its token belongs to the caller, who owns the transfer")
          (cons "GPIO::take_interrupt" "the build lets only the owner of the pin call it (V1503)")
          (cons "LogPort::flush" log)
          (cons "LogPort::is_open" usb)
          (cons "LogPort::read" usb)
          (cons "LogPort::write_byte" log)
          (cons "Bare::log_line" log)
          (cons "Bare::log_signed" log)
          (cons "Bare::log_text" log)
          (cons "Bare::log_unsigned" log)
          (cons "USBNetwork::send" usb)
          (cons "USBNetwork::start" usb)
          (cons "USBSerial::append" usb)
          (cons "USBSerial::read" usb)
          (cons "USBSerial::serve" usb)
          (cons "USBSerial::start" usb)
          (cons "USBSerial::write" usb))))
