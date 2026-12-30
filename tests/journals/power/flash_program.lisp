;;;; A program built by Ves. One process carries out many starts, each with fresh memory.

(in-package :journal-power)

(defconstant +shared-size+ #x4000000)
(defconstant +first-memory+ #x10000)
(defconstant +noise-at+ #x100000)
(defconstant +first-slot+ #x200000)
(defconstant +command-at+ #x100)
(defconstant +seen-at+ #x1000)
(defconstant +pattern-size+ #x20000)
(defconstant +cut-code+ 75)

(defparameter *target* (environment-text "TARGET" "LinuxX86_64"))

(defparameter *runner*
  (cond ((string= *target* "LinuxX86_64") '())
        ((string= *target* "LinuxThumb") '("qemu-arm"))
        (t (error "TARGET is LinuxX86_64 or LinuxThumb"))))

;; How the doubtful bits of a start read: the first pattern, the later one and after which read.
(defparameter *calm* (list +each+ +each+ 0))

(defparameter *misuses*
  '((71 . "the log is full")
    (72 . "the program reaches outside the flash")
    (76 . "no such register")
    (77 . "the control register is wrong for this step")
    (78 . "no sector of the region")
    (79 . "a wrong key")
    (80 . "a read finds old words in the data cache")
    (81 . "a write while the flash is busy")
    (82 . "the cache is emptied while it is on")
    (83 . "an interrupt could break into this step")
    (84 . "interrupts are held back while the flash works")))

(defstruct ask
  "A start that a history asks for, and what goes on with its result."
  state
  commands
  (cut 0)
  (noise *calm*)
  (failing (list 0 0))
  program
  then)

(defstruct started
  events
  after
  was-cut)

(defstruct flash-program
  shape
  path
  memory
  running
  (starts 0))

(defun draw-lying-words (chance)
  "Readings that look like the marks, states and labels of a journal."
  (let ((kinds (coerce (append (list #x7C0000 #x807C0000 #x80000000 #xC3 #xA5 #x25A 0 +forever+)
                               (loop for state below 6
                                     collect (ash state 16)))
                       'vector)))
    (pack-words (loop repeat (floor +pattern-size+ 4)
                      collect (choose chance kinds)))))

(defun put-noise (memory seed)
  (let ((chance (make-chance seed)))
    (put-octets memory
                (+ +noise-at+ (* +ones+ +pattern-size+))
                (make-filled +pattern-size+ #xFF))

    (loop for place from 2 below 8
          do (put-octets memory
                         (+ +noise-at+ (* place +pattern-size+))
                         (if (member place (list 2 3 +each+))
                             (draw-bytes chance +pattern-size+)
                             (draw-lying-words chance))))))

(defun make-program-on-flash (path shape &key (seed 1))
  (let ((memory (open-shared-memory +shared-size+))
        (image (read-image path)))
    (put-noise memory seed)
    (put-octets memory +first-memory+ (image-memory image))
    (put-words memory 0 (list 0 0 0 (shape-size shape) 0
                              (image-entry image)
                              (image-start image)
                              (length (image-memory image))))

    (make-flash-program :shape shape :path path :memory memory)))

(defun open-process (program)
  (let ((running (start-program (append *runner* (list (flash-program-path program)))
                                :handed-descriptor (shared-memory-descriptor
                                                    (flash-program-memory program))
                                :take-error-piece (lambda (bytes)
                                                    (declare (ignore bytes))))))
    (setf (flash-program-running program) running)
    (read-output-piece running)))

(defun close-program (program)
  (let ((running (flash-program-running program)))
    (when running
      (finish-program running)
      (setf (flash-program-running program) nil)))

  (close-shared-memory (flash-program-memory program)))

(defun find-slot-size (program log-size)
  (+ +seen-at+ (* 2 (shape-size (flash-program-shape program))) log-size))

(defun count-slots (program log-size)
  (min 256 (floor (- +shared-size+ +first-slot+) (find-slot-size program log-size))))

(defun put-slot (program ask base)
  (let ((memory (flash-program-memory program))
        (size (shape-size (flash-program-shape program))))
    (destructuring-bind (first-pattern later-pattern turn) (ask-noise ask)
      (destructuring-bind (failing-step failing-kind) (ask-failing ask)
        (put-words memory base (list 0 (ask-cut ask) 0 0 turn failing-step
                                     (length (ask-commands ask)) 0
                                     first-pattern later-pattern failing-kind))))

    (put-words memory
               (+ base +command-at+)
               (loop for (what value) in (ask-commands ask)
                     collect what
                     collect value))
    (put-octets memory (+ base +seen-at+) (state-seen (ask-state ask)))
    (put-octets memory (+ base +seen-at+ size) (state-doubt (ask-state ask)))))

(defun read-events (program log end)
  "The events in the log of a slot."
  (let* ((memory (flash-program-memory program))
         (unit (shape-unit (flash-program-shape program)))
         (at log)
         (limit (+ log end))
         (events '()))
    (loop while (< at limit)
          do (let ((kind (take-word memory at)))
               (cond ((= kind +program+)
                      (push (list +program+
                                  (take-word memory (+ at 4))
                                  (take-octets memory (+ at 8) unit))
                            events)
                      (incf at (+ 8 unit)))
                     ((= kind +erase+)
                      (push (list +erase+ (take-word memory (+ at 4))) events)
                      (incf at 8))
                     (t
                      (push (list +tell+
                                  (take-word memory (+ at 4))
                                  (take-word memory (+ at 8)))
                            events)
                      (incf at 12)))))

    (nreverse events)))

(defun read-slot (program base)
  "What a start made, or a code when the flash was used wrongly."
  (let* ((memory (flash-program-memory program))
         (size (shape-size (flash-program-shape program)))
         (end (take-word memory (+ base 8)))
         (code (1- (take-word memory (+ base 28)))))
    (if (member code (list 0 +cut-code+))
        (make-started
         :events (read-events program (+ base +seen-at+ (* 2 size)) end)
         :after (make-state (take-octets memory (+ base +seen-at+) size)
                            (take-octets memory (+ base +seen-at+ size) size))
         :was-cut (= code +cut-code+))
        code)))

(defun has-answered (program)
  "Whether the process carried the batch out, and did not end in it."
  (send-input (flash-program-running program) "g")

  (not (null (read-output-piece (flash-program-running program)))))

(defun run-starts (program asks &optional (log-size #x4000))
  "For each ask what the start made, a code when the flash was used wrongly, or NIL after a fault."
  (unless (flash-program-running program)
    (open-process program))

  (let ((memory (flash-program-memory program))
        (step (find-slot-size program log-size))
        (bases '()))
    (loop for ask in asks
          for base from +first-slot+ by step
          do (put-slot program ask base)
             (push base bases))

    (put-words memory 0 (list 0 (length asks) step))
    (put-words memory 16 (list log-size))

    (cond ((has-answered program)
           (incf (flash-program-starts program) (length asks))
           (mapcar (lambda (base) (read-slot program base)) (nreverse bases)))
          (t
           (run-around-fault program asks log-size)))))

(defun run-around-fault (program asks log-size)
  "Runs again those before and after the start in which the process ended."
  (let ((slot (take-word (flash-program-memory program) 0)))
    (finish-program (flash-program-running program))
    (setf (flash-program-running program) nil)

    (let ((before (subseq asks 0 slot))
          (after (subseq asks (1+ slot))))
      (append (when before
                (run-starts program before log-size))
              (list nil)
              (when after
                (run-starts program after log-size))))))

(defun check-start (made)
  (cond ((null made)
         (fail-wrong "the program ended in the middle of a start, as after a fault"))
        ((integerp made)
         (fail-wrong "~A" (or (rest (assoc made *misuses*))
                              (format nil "code ~D" made))))
        (t made)))

(defun run-one-start (program state commands &key (cut 0) (noise *calm*))
  "One start, with room for a long log."
  (check-start (first (run-starts program
                                  (list (make-ask :state state
                                                  :commands commands
                                                  :cut cut
                                                  :noise noise))
                                  #x1800000))))
