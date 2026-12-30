;;;; Lets an urgent reaction end the program while a line of the log is on its way, and reads what
;;;; still reaches the host: sbcl --script fault_in_the_port_tests.lisp

;; VES names the compiler. The faults come at many moments, in the interrupt of the USB port, in the
;; reaction that writes the lines and in the start of the port. After a fault the board flashes its
;; light, and the log leaves meanwhile. When the program uses the light itself, the log has to leave
;; before the end.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "load_simulator.lisp" *load-truename*))

(defpackage :fault-in-the-port-tests
  (:use :cl :ves-base)
  (:shadowing-import-from :pico2 #:start-program)
  (:import-from :pico2 #:make-pico2 #:run-to #:find-host)
  (:import-from :rp2040 #:make-pico)
  (:import-from :chip-state #:chip-core #:chip-world #:world-wishes)
  (:import-from :core-state #:core-exceptions #:core-progress #:exceptions-active
                #:progress-is-waiting)
  (:import-from :rp2040-bus #:make-bus-side)
  (:import-from :uf2-image #:load-uf2)
  (:import-from :usb-host #:host-plan #:host-received #:plan-open-at))

(in-package :fault-in-the-port-tests)

(defconstant +pin+ 2)
(defconstant +opening+ 0.23d0)
(defconstant +start-time+ 70d-6 "The first line starts the port, and that takes so long.")
(defconstant +begin+ 0.28d0 "The host reads the log by then.")
(defconstant +end+ 0.283d0)
(defconstant +step+ 0.5d-6 "The time between two looks at what the core does.")
(defconstant +rest+ 0.01d0 "What has not left so long after the fault is lost.")
(defconstant +cut-count+ 40 "How many moments each place gets.")
(defconstant +start-count+ 10 "The start gets fewer, since the host takes long to find the board.")
(defconstant +line-count+ 20)

(defstruct board
  "Port-exception is the number of the interrupt of the USB port."
  (name nil :type string)
  (flash nil :type string)
  (ram nil :type string)
  (port-exception nil :type integer)
  (make-chip nil :type function))

(defun make-first-pico ()
  "A Pico of revision B0 at an old hub beside a busy device, so that it needs every cure."
  (make-pico :bus-side (make-bus-side :revision 1 :is-busy t :has-old-hub t)))

(defparameter *boards*
  (list (make-board :name "Pico2" :flash "4MiB" :ram "520KiB" :port-exception 30
                    :make-chip #'make-pico2)
        (make-board :name "Pico" :flash "2MiB" :ram "256KiB" :port-exception 21
                    :make-chip #'make-first-pico)))

(defparameter *project*
  "flash: Region = Region { start = 0x1000_0000, size = ~A }
sram: Region = Region { start = 0x2000_0000, size = ~A }

build: Project = Project {
    entry = \"src/main.ves\",
    board = ~A,
    regions = [flash, sram],
    proof = Flow,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
")

(defparameter *program*
  "pulse: Pin = gp2 $ {
    input
    interrupt pulse_came rising
}

~A

written: atomic u32 = 0

breaks: atomic u32 = 0

reactor Breaker {
    on interrupt pulse_came {
        pairs = Atomic::read(written)
        Log::info(\"after {pairs} pairs\")
        zero = Atomic::read_and_add(breaks, 1)
        whole: u32 = 100 / zero
        Log::info(\"never {whole}\")
    } $ {
        priority 1
    }
}

reactor Main {
    ~A
    var pair: u32 = 0

    on every 500us {
        pair = pair +| 1
        Log::info(\"first {pair} of two lines, and this one takes more than a packet of 64 bytes\")
        Log::info(\"second {pair} of two\")
        Atomic::write(written, pair)
    }
}
")

(defparameter *light*
  "light: Pin = gp25 $ {
    output
}")

(defun write-program (uses-light)
  (if uses-light
      (format nil *program* *light* "owns lamp: Pin = light")
      (format nil *program* "" "")))

(defun build-program (board folder uses-light)
  "The path of the UF2 file."
  (write-text (join-path folder "build.ves")
              (format nil *project* (board-flash board) (board-ram board) (board-name board)))
  (write-text (join-path folder "src/main.ves") (write-program uses-light))

  (let ((outcome (run-program (list (find-compiler) "build" folder) :seconds 60)))
    (unless (has-succeeded outcome)
      (error "the program does not build: ~A" (outcome-errors outcome))))

  (join-path folder "build/program.uf2"))

(defun start-board (board path wishes)
  "A board whose pin follows the wishes, and whose host opens the port."
  (let ((chip (funcall (board-make-chip board))))
    (setf (world-wishes (chip-world chip)) (cons (list 0.001d0 +pin+ 0) wishes))
    (load-uf2 chip path)
    (start-program chip)
    (setf (plan-open-at (host-plan (find-host chip))) +opening+)

    chip))

;;; The moments

(defun find-place (board chip)
  "What the core does: :PORT, :WRITER for the reaction that writes, or NIL."
  (let* ((core (chip-core chip))
         (active (exceptions-active (core-exceptions core))))
    (cond ((member (board-port-exception board) active) :port)
          (active nil)
          ((progress-is-waiting (core-progress core)) nil)
          (t :writer))))

(defun list-moments (board path place)
  "The times at which the core is at a place, while no pulse comes."
  (let ((chip (start-board board path '())))
    (loop for moment from +begin+ below +end+ by +step+
          do (run-to chip moment)
          when (eq (find-place board chip) place)
            collect moment)))

(defun find-first-line (board path)
  "The time at which the reaction wakes up that writes the first line and so starts the port."
  (let ((chip (start-board board path '()))
        (has-slept nil))
    (loop for moment from 0d0 by +step+
          do (run-to chip moment)
             (cond ((progress-is-waiting (core-progress (chip-core chip))) (setf has-slept t))
                   (has-slept (return moment))))))

(defun list-start-moments (board path)
  (loop with first = (find-first-line board path)
        for moment from first below (+ first +start-time+) by +step+
        collect moment))

(defun choose-evenly (moments count)
  (loop with all = (coerce moments 'vector)
        for index below count
        collect (aref all (floor (* index (length all)) count))))

;;; What the host reads

(defun read-number (start line end)
  "The number between two texts that make up the line, or NIL."
  (when (and (starts-with start line)
             (uiop:string-suffix-p line end))
    (parse-integer line :start (length start) :end (- (length line) (length end))
                        :junk-allowed t)))

(defun read-place (line)
  "The place of a line of the writer among all of its lines, or NIL."
  (let ((first (read-number "first " line
                            " of two lines, and this one takes more than a packet of 64 bytes"))
        (second (read-number "second " line " of two")))
    (cond (first (* 2 first))
          (second (1+ (* 2 second))))))

(defun find-odd-line (lines)
  "A line that nobody has written so, if there is one."
  (find-if-not (lambda (line)
                 (or (read-place line)
                     (read-number "lines lost: " line "")
                     (read-number "after " line " pairs")
                     (starts-with "a check failed at 0x" line)))
               lines))

(defun count-missing (places)
  (- (1+ (- (car (last places)) (first places)))
     (length places)))

(defun judge-lines (lines)
  "NIL, or what is wrong."
  (let* ((places (remove nil (mapcar #'read-place lines)))
         (told (loop for line in lines
                     sum (or (read-number "lines lost: " line "") 0)))
         (pairs (some (lambda (line) (read-number "after " line " pairs")) lines))
         (odd-line (find-odd-line lines)))
    (cond (odd-line (format nil "a line is broken: ~S" odd-line))
          ((null places) "no line has come")
          ((not (apply #'< places)) "the lines are out of order")
          ((null pairs) "the last line of the urgent reaction is lost")
          ((notany (lambda (line) (starts-with "a check failed" line)) lines)
           "the fault is not told")
          ((< (car (last places)) (1+ (* 2 pairs)))
           (format nil "~D pairs were written, and the last line is ~D" pairs (car (last places))))
          ((> (count-missing places) told)
           (format nil "~D lines are missing, and ~D are told" (count-missing places) told)))))

(defun read-lines (chip)
  "The last lines. Those before them tell how the host found a full ring."
  (last (remove "" (split-lines (map 'string #'code-char (host-received (find-host chip))))
                :test #'string=)
        +line-count+))

(defun judge-end (lines)
  "NIL, or what is wrong with the last two lines, when the program had written none before."
  (cond ((notany (lambda (line) (read-number "after " line " pairs")) lines)
         "the line of the urgent reaction is lost")
        ((notany (lambda (line) (starts-with "a check failed at 0x" line)) lines)
         "the fault is not told")))

(defun check-moment (board path moment)
  (let ((chip (start-board board path (list (list moment +pin+ 1)))))
    (or (run-to chip (+ moment +rest+))
        (judge-lines (read-lines chip)))))

(defun check-start (board path moment)
  (let ((chip (start-board board path (list (list moment +pin+ 1)))))
    (or (run-to chip (+ +opening+ +rest+))
        (judge-end (read-lines chip)))))

(defun list-checks (board path place)
  "The moments to try at a place, and the check that each of them needs."
  (if (eq place :start)
      (values (choose-evenly (list-start-moments board path) +start-count+) #'check-start)
      (values (choose-evenly (list-moments board path place) +cut-count+) #'check-moment)))

(defun check-place (board path place)
  "Breaks the program at many moments of one place. Gives the first thing that is wrong."
  (loop with (moments check) = (multiple-value-list (list-checks board path place))
        for moment in moments
        for wrong = (funcall check board path moment)
        when wrong
          collect (format nil "~,4F ms: ~A" (* moment 1000) wrong) into faults
        finally (when faults
                  (return (format nil "~D of ~D moments: ~A"
                                  (length faults) (length moments) (first faults))))))

(defun list-cases (folder)
  "Lists of a name, a board, the path of its program and a place."
  (loop for board in *boards*
        append (loop for uses-light in '(nil t)
                     for name = (format nil "~A~:[~; without its light~]"
                                        (board-name board) uses-light)
                     for path = (build-program board (join-path folder name) uses-light)
                     append (loop for place in '(:port :writer :start)
                                  collect (list (format nil "~A, a fault in the ~(~A~)" name place)
                                                board path place)))))

(defun main (&key jobs)
  (with-work-folder (folder)
    (report-tally (check-all (lambda (case) (apply #'check-place (rest case)))
                             (list-cases folder)
                             :jobs jobs
                             :name #'first)
                  "places keep the last lines")))

(run-driver #'main
            :about "Ends a program in the middle of a line of the log and reads what still leaves."
            :options '(("--jobs N" :whole 2 "how many places run at a time")))
