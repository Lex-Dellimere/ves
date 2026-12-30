;;;; Fires an interrupt, a fault and a reset at the instructions of a call on secrets.

(defpackage :interrupt-sweep
  (:use :cl :ves-base :remote-core :traces :secret-boards :secret-projects)
  (:export #:test-sweep #:test-sweep-on-virt #:test-sweep-on-virt-64))

(in-package :interrupt-sweep)

(defparameter *projects* '(("sweep" . "Main") ("carved" . "worker"))
  "Each project with the function that does the secret work. In the first one the reactor holds the
key. In the second one the work runs on a carved stack, and the key is a number in the source.")

(defparameter *stack-size* 1024)

(defparameter *instructions-between-faults* 3)

(defparameter *instructions-between-resets* 7)

(defparameter *most-clock-bytes* 8)

(defstruct places
  "Functions of the program: the secret work, its inner part, the clearing and the first of all."
  work
  inner
  clearing
  startup)

(defstruct run
  "A board that runs the work again and again. The end is where the work goes back to."
  board
  core
  places
  trace
  end
  key
  key-place)

(defstruct sample
  "What is left after one event: the registers, if they count, and the bytes of the stack below the
caller and of the room for faults."
  event
  index
  registers
  bytes)

(defun find-places (program project)
  (make-places :work (find-function program (cdr (assoc project *projects* :test #'string=)))
               :inner (find-function program "mixed")
               :clearing (find-function program "clear_secrets")
               :startup (find-function program "prepare_core")))

(defun give-key (run)
  "Puts the key back, since a fault or a reset clears it. Some programs have none of their own."
  (when (run-key run)
    (write-memory (run-core run) (run-key-place run) (run-key run))))

(defun start-run (board core places key)
  "Runs the work once and keeps the place of each of its instructions."
  (run-to core (places-inner places))

  (let ((run (make-run :board board
                       :core core
                       :places places
                       :key key
                       :key-place (read-register core (board-first-argument board)))))
    (give-key run)
    (run-to core (places-clearing places))
    (setf (run-end run) (read-link core board))
    (run-to core (places-work places))
    (setf (run-trace run) (trace-until core (run-end run)))

    run))

(defun read-stack-pointer (run)
  (read-register (run-core run) (board-stack-pointer (run-board run))))

(defun clear-stack (run top)
  (write-memory (run-core run)
                (- top *stack-size*)
                (make-array *stack-size* :element-type '(unsigned-byte 8) :initial-element 0)))

(defun read-stack (run top)
  (read-memory (run-core run) (- top *stack-size*) *stack-size*))

(defun read-stack-and-room (run top)
  (let ((board (run-board run)))
    (concatenate 'vector
                 (read-stack run top)
                 (read-memory (run-core run)
                              (board-memory-start board)
                              (board-fault-room-size board)))))

(defun go-to-work (run)
  "Runs to the next start of the work and gives the stack pointer there."
  (run-to (run-core run) (places-work (run-places run)))
  (read-stack-pointer run))

(defun sample-interrupt (run index)
  (let ((core (run-core run))
        (board (run-board run))
        (top (go-to-work run)))
    (clear-stack run top)
    (go-to-step core (run-trace run) index)
    (raise-interrupt core board)
    (run-to core (run-end run))

    (unless (= (read-stack-pointer run) top)
      (error "the work ends with another stack pointer"))

    (make-sample :event "interrupt"
                 :index index
                 :registers (read-registers core board)
                 :bytes (read-stack run top))))

(defun sample-fault (run index)
  "The reactor starts again after a fault, so the stack is read at the next start of the work."
  (let ((core (run-core run))
        (top (go-to-work run)))
    (give-key run)
    (clear-stack run top)
    (go-to-step core (run-trace run) index)
    (jump-to-nowhere core (run-board run))

    (make-sample :event "fault"
                 :index index
                 :bytes (read-stack-and-room run (go-to-work run)))))

(defun reset-with-registers (run)
  "A chip may keep its registers over a reset and QEMU sets them to zero, so they are put back."
  (let* ((core (run-core run))
         (board (run-board run))
         (first-place (find-first-instruction core board))
         (registers (read-registers core board)))
    (ask-for-reset core board)
    (run-through-reset core first-place)
    (write-registers core board registers)
    (run-to core (places-startup (run-places run)))))

(defun sample-reset (run index)
  (let ((top (go-to-work run)))
    (give-key run)
    (go-to-step (run-core run) (run-trace run) index)
    (reset-with-registers run)

    (make-sample :event "reset"
                 :index index
                 :registers (read-registers (run-core run) (run-board run))
                 :bytes (read-stack-and-room run top))))

(defun list-indexes (run step)
  (loop for index from 1 below (1- (length (run-trace run))) by step
        collect index))

(defun list-samples (compiler project board folder key)
  (let ((program (build-for-board compiler project board folder key)))
    (with-board (core board program)
      (let ((run (start-run board
                            core
                            (find-places program project)
                            (when (string= project "sweep") key))))
        (append (loop for index below (length (run-trace run))
                      collect (sample-interrupt run index))
                (loop for index in (list-indexes run *instructions-between-faults*)
                      collect (sample-fault run index))
                (loop for index in (list-indexes run *instructions-between-resets*)
                      collect (sample-reset run index)))))))

(defun list-different-bytes (one two)
  (loop for one-byte across (sample-bytes one)
        for other-byte across (sample-bytes two)
        for place from 0
        unless (= one-byte other-byte)
          collect place))

(defun list-different-registers (board one two)
  (loop for (name . nil) in (board-general-registers board)
        for one-value in (sample-registers one)
        for other-value in (sample-registers two)
        unless (= one-value other-value)
          collect name))

(defun find-clock-bytes (samples again)
  "The bytes that differ between two runs with the same key. A restart keeps its time there."
  (remove-duplicates (loop for one in samples
                           for other in again
                           unless (string= (sample-event one) "interrupt")
                             append (list-different-bytes one other))))

(defun compare-samples (board one two clock-bytes)
  "NIL when both keys leave the same, else what differs."
  (let ((registers (list-different-registers board one two))
        (places (if (string= (sample-event one) "interrupt")
                    (list-different-bytes one two)
                    (set-difference (list-different-bytes one two) clock-bytes))))
    (when (or registers places)
      (format nil "~a before instruction ~d leaves~{ ~a~}~@[ ~d bytes~]~@[ from sp~d on~]"
              (sample-event one)
              (sample-index one)
              registers
              (when places (length places))
              (when places (- (reduce #'min places) *stack-size*))))))

(defun list-complaints (board first-samples second-samples clock-bytes)
  (append (when (> (length clock-bytes) *most-clock-bytes*)
            (list (format nil "~d bytes differ with the same key" (length clock-bytes))))
          (loop for one in first-samples
                for two in second-samples
                for complaint = (compare-samples board one two clock-bytes)
                when complaint
                  collect complaint)))

(defun sweep-project (compiler project board)
  "How many events a program got, and what each of them leaves."
  (destructuring-bind (first-samples second-samples &optional again)
      (run-with-keys (lambda (folder key) (list-samples compiler project board folder key))
                     :with-first-again (board-shows-clock board))
    (values (length first-samples)
            (loop for complaint in (list-complaints board
                                                    first-samples
                                                    second-samples
                                                    (find-clock-bytes first-samples again))
                  collect (format nil "~a, ~a" project complaint)))))

(defun sweep-board (compiler board)
  "Boards run in step with two keys. What differs after an event was made from the key."
  (loop for (project . nil) in *projects*
        for (count complaints) = (multiple-value-list (sweep-project compiler project board))
        sum count into total
        append complaints into all-complaints
        finally (return (values total all-complaints))))

(defun test-sweep (compiler)
  (sweep-board compiler *feather*))

(defun test-sweep-on-virt (compiler)
  (sweep-board compiler (find-virt-board 32)))

(defun test-sweep-on-virt-64 (compiler)
  (sweep-board compiler (find-virt-board 64)))
