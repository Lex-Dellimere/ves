;;;; Moves a program from the reaction on start into a slow interrupt, under an urgent timer.

(defpackage :interrupts-urgent
  (:use :cl :ves-base :interrupts-boards)
  (:export #:*shared-rounds* #:reshape-text))

(in-package :interrupts-urgent)

(defparameter *urgent-part* "beats: atomic u32 = 0

broken: atomic u32 = 0

slow_seed: atomic u32 = 0

slow_broken: atomic u32 = 0

shared_word: atomic u32 = 0

shared_half: atomic HALF = 0

byte_below: atomic BYTE = 0

byte_above: atomic BYTE = 0

churn(seed: u32) = u64 {
FILLING
MIXING
    level: f32 = (value3 & 0xFFFF) as f32
    half: f32 = level * 0.5 + 3.25
    kept = bits(half, u32) ^ value7
    long: u64 = (value1 as u64) *% 0x1_0000_01B3
    long ^ (mixed0 +% kept)
}

reactor Urgent {
    var firsts: [u64; 4] = [0, 0, 0, 0]
    var rounds: u32 = 0

    on every PERIODus {
        place = wrap(rounds & 3, usize)
        made = churn(rounds & 3)
        when rounds < 4 {
            true -> firsts[place] = made
            false -> when firsts[place] == made {
                true -> none
                false -> Atomic::add(broken, 1)
            }
        }

        rounds = rounds +% 1
        Atomic::add(shared_word, 7)
        Atomic::add(shared_half, 9)
        Atomic::add(byte_above, 1)
        Atomic::add(beats, 1)
    } $ {
        priority 0
    }
}

")

(defparameter *shared-rounds* 200
  "How often the slow reaction adds to the shared values.")

(defparameter *shared-loop* "        first_made = churn(Atomic::read(slow_seed))
        for _ in 1..200 {
            when churn(Atomic::read(slow_seed)) == first_made {
                true -> none
                false -> Atomic::add(slow_broken, 1)
            }

            Atomic::add(shared_word, 3)
            Atomic::add(shared_half, 5)
            Atomic::add(byte_below, 1)
        }

")

(defparameter *last-lines* "        beats_before = Atomic::read(beats)
        seen_word = Atomic::read(shared_word)
        seen_half = Atomic::read(shared_half)
        seen_below = Atomic::read(byte_below)
        seen_above = Atomic::read(byte_above)
        seen_broken = Atomic::read(broken)
        slow_wrong = Atomic::read(slow_broken)
        beats_after = Atomic::read(beats)
        Log::info(\"beats {beats_before} {beats_after} broken {seen_broken} {slow_wrong}\")
        Log::info(\"shared {seen_word} {seen_half} {seen_below} {seen_above}\")
        Bare::exit(0)
    } $ {
        priority 5
    }
}
")

(defparameter *live-count* 30
  "So many values of the urgent reaction live at the same time, more than there are registers.")

(defun print-filling ()
  "Each value hangs on the one before it."
  (format nil "    value0 = seed +% 0x1234_5678~%~{    ~a~%~}"
          (loop for index from 1 below *live-count*
                collect (format nil "value~d = (value~d *% ~d) ^ (value~d >> ~d)"
                                index (1- index) (+ 3 (* 2 index)) (1- index)
                                (1+ (mod index 15))))))

(defun print-mixing ()
  "Reads the values from the last to the first, so that all of them live until the last is made."
  (let ((last-index (1- *live-count*)))
    (format nil "    mixed~d = value~d~%~{    ~a~%~}" last-index last-index
            (loop for index from (1- last-index) downto 0
                  collect (format nil "mixed~d = (mixed~d *% 5) ^ value~d"
                                  index (1+ index) index)))))

(defun print-urgent-part (board period)
  (let ((text *urgent-part*)
        (has-parts (board-changes-parts board)))
    (loop for (word replacement) in (list (list "FILLING" (print-filling))
                                          (list "MIXING" (print-mixing))
                                          (list "PERIOD" (format nil "~d" period))
                                          (list "HALF" (if has-parts "u16" "u32"))
                                          (list "BYTE" (if has-parts "u8" "u32")))
          do (setf text (replace-text text word replacement)))

    text))

(defun print-first-lines (board)
  (format nil "reactor Main {
~a
    on start {
        ~a
    }

    on interrupt ~a {
~a"
          (board-owned board) (board-raising board) (board-line board) *shared-loop*))

(defun reshape-text (text board period)
  "The program of the reaction on start becomes that of a slow interrupt."
  (let* ((start (format nil "reactor Main {~%    on start {~%"))
         (end (format nil "        Linux::exit(0)~%    }~%}~%"))
         (moved (replace-once text start (print-first-lines board)))
         (ended (replace-once moved end *last-lines*)))
    (concatenate 'string
                 (board-before board)
                 (print-urgent-part board period)
                 ended)))
