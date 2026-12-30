;;;; Follows every way through a program and finds the instructions that ARMv6-M lacks.

(in-package :small-thumb)

(defstruct walk
  "SEEN holds each address whose instruction was read, LITERALS each address that a load reads,
RETURNING the starts of the functions that come back, and WAITING what follows calls of the others."
  image
  (seen (make-hash-table))
  (literals (make-hash-table))
  (returning (make-hash-table))
  (waiting (make-hash-table))
  (ways '())
  (faults '()))

(defun describe-place (walk address)
  (let ((place (place-at (walk-image walk) address)))
    (format nil "~8,'0X in ~A" address (if place (place-name place) "the start"))))

(defun note-fault (walk address reason)
  (push (format nil "~A at ~A" reason (describe-place walk address)) (walk-faults walk)))

(defun add-way (walk address)
  (push address (walk-ways walk)))

(defun note-return (walk address)
  "The function at an address comes back, so what stands behind its calls runs."
  (let ((place (place-at (walk-image walk) address)))
    (when place
      (let ((start (place-start place)))
        (unless (gethash start (walk-returning walk))
          (setf (gethash start (walk-returning walk)) t)
          (dolist (after (gethash start (walk-waiting walk)))
            (add-way walk after)))))))

(defun is-inside (walk address target)
  "Whether a call is a jump of 32 bits inside its own function."
  (let ((place (place-at (walk-image walk) address)))
    (and place
         (< (place-start place) target)
         (< target (place-end place)))))

(defun take-call (walk address step)
  (let ((target (step-target step))
        (after (+ address (step-size step))))
    (cond
      ((null target) (add-way walk after))
      ((is-inside walk address target) (add-way walk target))
      (t
       (add-way walk target)
       (if (gethash target (walk-returning walk))
           (add-way walk after)
           (push after (gethash target (walk-waiting walk))))))))

(defun take-step (walk address step)
  (when (step-literal step)
    (setf (gethash (step-literal step) (walk-literals walk)) address))

  (ecase (step-kind step)
    (:next (add-way walk (+ address (step-size step))))
    (:branch
     (add-way walk (+ address (step-size step)))
     (add-way walk (step-target step)))
    (:jump (when (step-target step) (add-way walk (step-target step))))
    (:call (take-call walk address step))
    (:return (note-return walk address))
    (:stop)
    (:refused (note-fault walk address (step-reason step)))))

(defun follow-ways (walk)
  (loop while (walk-ways walk)
        do (let ((address (pop (walk-ways walk))))
             (unless (gethash address (walk-seen walk))
               (setf (gethash address (walk-seen walk)) t)
               (take-step walk address (decode (walk-image walk) address))))))

(defun find-read-numbers (walk)
  "A word that a load reads is never an instruction that runs."
  (loop for literal being the hash-keys of (walk-literals walk)
        do (loop for address from literal below (+ literal 4) by 2
                 when (gethash address (walk-seen walk))
                   do (note-fault walk address "a number runs as an instruction"))))

(defun read-vectors (image)
  "The handlers in the vector table of a program for a chip: words with bit 0 set that name code."
  (let* ((entry (image-entry image))
         (part (find-part image entry)))
    (when part
      (loop for at from 4 below (min 192 (- (length (part-bytes part)) 3)) by 4
            for word = (read-word (part-bytes part) at)
            when (and (oddp word) (place-at image (1- word)))
              collect (1- word)))))

(defun walk-image-code (image)
  (let ((walk (make-walk :image image)))
    (add-way walk (image-entry image))
    (dolist (place (image-places image))
      (add-way walk (place-start place)))

    (dolist (handler (read-vectors image))
      (add-way walk handler))

    (follow-ways walk)
    (find-read-numbers walk)

    walk))

(defun count-steps (walk)
  (hash-table-count (walk-seen walk)))

(defun is-read (walk address)
  (or (gethash address (walk-seen walk))
      (gethash (logandc2 address 3) (walk-literals walk))))

(defun find-second-halves (walk)
  "The second halves of the instructions of 32 bits that were read."
  (let ((halves (make-hash-table)))
    (loop for address being the hash-keys of (walk-seen walk)
          for code = (half-at (walk-image walk) address)
          when (and code (>= code #xE800))
            do (setf (gethash (+ address 2) halves) t))

    halves))

(defun find-unread (walk)
  "The addresses inside functions that hold neither an instruction that runs nor a number, apart
from the NOP that fills a place."
  (let ((halves (find-second-halves walk))
        (filler #xBF00))
    (loop for place in (image-places (walk-image walk))
          append (loop for address from (place-start place) below (place-end place) by 2
                       unless (or (is-read walk address)
                                  (gethash address halves)
                                  (eql (half-at (walk-image walk) address) filler))
                         collect address))))
