;;;; How a Raspberry Pi Pico of each revision gets onto a busy USB bus:
;;;; sbcl --script rp2040_bus_tests.lisp

;; VES names the compiler. The model of the bus is rp2040_bus.lisp.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "load_simulator.lisp" *load-truename*))

(defpackage :rp2040-bus-tests
  (:use :cl :ves-base)
  (:shadowing-import-from :pico2 #:start-program)
  (:import-from :chip-state #:held)
  (:import-from :core-state #:run-stopped #:stop-reason)
  (:import-from :uf2-image #:load-uf2)
  (:import-from :rp2040 #:make-pico)
  (:import-from :rp2040-bus #:make-bus-side #:bus-side-show-count #:bus-side-longest-show)
  (:import-from :pico2 #:run-to #:find-host)
  (:import-from :stories #:end-story)
  (:import-from :usb-host #:host-log #:host-story))

(in-package :rp2040-bus-tests)

(defconstant +control-of-pin-15+ #x7C)
(defconstant +unused+ #x1F)
(defconstant +software+ 5 "The function of a pin that the program itself sets.")

(defparameter *user-of-pin-15*
  "out: Pin = gp15 $ {
    output
}

reactor Main {
    owns pin: Pin = out

    on every 50ms {
        GPIO::toggle(pin)
        Log::info(\"beat\")
    }
}
")

(defparameter *user-of-the-button*
  "reactor Main {
    owns button: Pin = Board::button

    on every 50ms {
        is_up = GPIO::read(button)
        Log::info(\"up {is_up}\")
    }
}
")

(defparameter *steady-log*
  "reactor Main {
    var beat: u32 = 0

    on every 700us {
        beat = beat +| 1
        Log::info(\"beat {beat}\")
    }
}
")

(defparameter *own-board*
  "module Boards::Rover {
    use Chips::RP2040

    button: Pin = ~A $ {
        public
        input
    }
}
"
  "A board that a project describes itself.")

(defun describe-own-board (folder pin)
  (write-text (join-path folder "src/boards/rover.ves") (format nil *own-board* pin))

  (let ((path (join-path folder "build.ves")))
    (write-text path (replace-text (read-text path) "board = Pico" "board = Rover"))))

(defun build-project (folder &key source button)
  "The path of the UF2 file of the project beside a busy device, or of one with another source, or
on a board of its own with a button at a pin."
  (copy-folder (project-path "tests/boards/pico_beside_a_busy_device") folder)

  (when source
    (write-text (join-path folder "src/main.ves") source))

  (when button
    (describe-own-board folder button))

  (let ((outcome (run-program (list (find-compiler) "build" folder) :seconds 60)))
    (unless (has-succeeded outcome)
      (error "~A does not build: ~A" folder (outcome-errors outcome))))

  (join-path folder "build/program.uf2"))

(defun run-beside (path &rest options)
  "Runs a program for a second on a chip whose bus the options describe. Gives why it stopped, the
chip and its bus."
  (let* ((side (apply #'make-bus-side options))
         (chip (make-pico :bus-side side)))
    (load-uf2 chip path)
    (start-program chip)

    (values (handler-case (or (run-to chip 1d0) "")
              (run-stopped (stop)
                (stop-reason stop)))
            chip
            side)))

(defun has-shown-up (chip)
  (find-if (lambda (entry) (contains "the host found" (cdr entry)))
           (host-log (find-host chip))))

(defun read-pin-function (chip)
  (ldb (byte 5 0) (held chip :io-bank0 +control-of-pin-15+)))

(defun check-shown-up (said chip)
  (unless (has-shown-up chip)
    (format nil "the board does not show up: ~A" said)))

(defun check-first-revision (folder)
  "B0 and B1 show up beside a busy device, and pin 15 is free again behind it."
  (multiple-value-bind (said chip side)
      (run-beside (build-project folder) :revision 1 :is-busy t)
    (cond ((check-shown-up said chip))
          ((zerop (bus-side-show-count side)) "pin 15 shows no rest")
          ((> (bus-side-longest-show side) 1d-3)
           (format nil "pin 15 stands in for ~,2F ms" (* 1d3 (bus-side-longest-show side))))
          ((/= (read-pin-function chip) +unused+) "pin 15 is not free again"))))

(defun check-second-revision (folder)
  "B2 needs no cure and leaves pin 15 alone."
  (multiple-value-bind (said chip side)
      (run-beside (build-project folder) :revision 2 :is-busy t)
    (cond ((check-shown-up said chip))
          ((plusp (bus-side-show-count side)) "pin 15 shows a rest that nobody needs"))))

(defun check-quiet-bus (folder)
  "Without a busy device the first revisions show up as well."
  (multiple-value-bind (said chip) (run-beside (build-project folder) :revision 1)
    (check-shown-up said chip)))

(defun check-kept-pin (path)
  "Somebody else has pin 15, and then B0 and B1 need a quiet bus."
  (multiple-value-bind (said chip side) (run-beside path :revision 1 :is-busy t)
    (cond ((has-shown-up chip) "the board shows up though pin 15 is taken")
          ((not (contains "the host gives up" said)) (format nil "the chip says ~A" said))
          ((plusp (bus-side-show-count side)) "the cure takes a pin that is taken")
          ((/= (read-pin-function chip) +software+) "pin 15 loses its function")
          (t (multiple-value-bind (said chip) (run-beside path :revision 1)
               (check-shown-up said chip))))))

(defun check-pin-of-the-program (folder)
  (check-kept-pin (build-project folder :source *user-of-pin-15*)))

(defun check-pin-of-an-own-board (folder)
  (check-kept-pin (build-project folder :source *user-of-the-button* :button "gp15")))

(defun check-own-board (folder)
  "A board of the project gets the cure as well when it leaves pin 15 free."
  (multiple-value-bind (said chip)
      (run-beside (build-project folder :source *user-of-the-button* :button "gp14")
                  :revision 1 :is-busy t)
    (check-shown-up said chip)))

(defun count-openings (chip)
  (count "the host opened the port" (host-log (find-host chip)) :key #'cdr :test #'string=))

(defun reset-again-and-again (chip count)
  "Lets the host begin anew every 0.4 s. Gives why the chip stopped, or NIL."
  (handler-case (loop for index from 1 to count
                      for reason = (run-to chip (* index 0.40037d0))
                      when reason
                        return reason
                      do (end-story (host-story (find-host chip))))
    (run-stopped (stop)
      (stop-reason stop))))

(defun check-later-resets (folder)
  "The host resets the bus while the log leaves. The frames from before say nothing behind it."
  (let ((chip (make-pico :bus-side (make-bus-side :revision 2 :has-old-hub t))))
    (load-uf2 chip (build-project folder :source *steady-log*))
    (start-program chip)

    (let ((reason (reset-again-and-again chip 9)))
      (cond (reason (format nil "the chip stops: ~A" reason))
            ((/= (count-openings chip) 9)
             (format nil "the host opened the port ~D times and not 9" (count-openings chip)))))))

(defun main ()
  (with-work-folder (folder)
    (report-tally (check-all (lambda (check)
                               (funcall check (join-path folder (string-downcase check))))
                             '(check-first-revision check-second-revision check-quiet-bus
                               check-pin-of-the-program check-own-board
                               check-pin-of-an-own-board check-later-resets)
                             :jobs 1
                             :name #'string-downcase)
                  "checks of the bus hold")))

(run-driver #'main
            :about "Tests how a simulated Raspberry Pi Pico gets onto a busy USB bus.")
