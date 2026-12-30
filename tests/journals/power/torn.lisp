;;;; What a cut in the middle of a write or an erase may leave.

(in-package :journal-power)

(defun list-set-bits (octets)
  (loop for i below (length octets)
        append (loop for bit below 8
                     when (logbitp bit (aref octets i))
                       collect (+ (* 8 i) bit))))

(defun make-one-bit (size place)
  (let ((made (make-filled size 0)))
    (multiple-value-bind (byte bit) (floor place 8)
      (setf (aref made byte) (ash 1 bit)))

    made))

(defun list-piece-cuts (wanted half piece)
  "The cuts of a unit that is written some bytes at a time."
  (let ((size (length wanted))
        (none (make-filled (length wanted) 0)))
    (loop for place from 0 below (if (plusp piece) size 0) by (if (plusp piece) piece 1)
          for done = (make-leading size place)
          for torn-piece = (and-octets (clear-octets (make-leading size (+ place piece)) done)
                                       half)
          collect (list (format nil "~D bytes" place) (and-octets wanted done) none)
          collect (list (format nil "~D bytes and part" place)
                        (and-octets wanted (or-octets done torn-piece))
                        none))))

(defun draw-three (chance size)
  "Half of the bits, and a few of that half."
  (let* ((half (draw-bytes chance size))
         (second-draw (draw-bytes chance size))
         (third-draw (draw-bytes chance size)))
    (values half (and-octets half (and-octets second-draw third-draw)))))

(defun list-program-cuts (wanted chance piece)
  "For each cut its name, the bits it clears and those it leaves in doubt."
  (let ((size (length wanted))
        (none (make-filled (length wanted) 0)))
    (multiple-value-bind (half few) (draw-three chance size)
      (let* ((one (make-one-bit size (choose chance (list-set-bits wanted))))
             (first-bytes (make-leading size (draw-below chance (1+ size))))
             (but-one (clear-octets wanted one)))
        (append (list (list "nothing" none none)
                      (list "all" wanted none)
                      (list "half" (and-octets wanted half) none)
                      (list "few" (and-octets wanted few) none)
                      (list "most" (clear-octets wanted few) none)
                      (list "all but one" but-one none)
                      (list "only one" one none)
                      (list "all doubtful" none wanted)
                      (list "one doubtful" none one)
                      (list "all but one doubtful" but-one one)
                      (list "half and doubtful"
                            (and-octets wanted half)
                            (clear-octets wanted half))
                      (list "few doubtful" (clear-octets wanted few) (and-octets wanted few))
                      (list "first bytes" (and-octets wanted first-bytes) none)
                      (list "last bytes" (clear-octets wanted first-bytes) none))
                (list-piece-cuts wanted half piece))))))

(defun list-torn-programs (old doubt new chance piece)
  "Every kind of unit that a cut may leave: its name, the bits as they read and the doubtful ones."
  (let ((wanted (or-octets (clear-octets old new) (clear-octets doubt new))))
    (if (is-all wanted 0)
        (list (list "same" old doubt))
        (loop for (name cleared unsure) in (list-program-cuts wanted chance piece)
              collect (list name
                            (clear-octets old cleared)
                            (or-octets (clear-octets doubt cleared) unsure))))))

(defun draw-whole-words (chance size)
  "Words of which each has all bits set, or none."
  (let ((made (make-filled size 0)))
    (loop for place from 0 below size by 4
          when (= (draw-bits chance 1) 1)
            do (fill made #xFF :start place :end (+ place 4)))

    made))

(defun draw-front (chance size most)
  "All bits set in some of the first words, at most in so many."
  (make-leading size (* 4 (draw-below chance (1+ most)))))

(defun list-torn-erases (old doubt chance)
  "Every kind of sector that a cut of an erase may leave. Some chips write zeros first."
  (let* ((size (length old))
         (full (make-filled size #xFF))
         (none (make-filled size 0))
         (held (or-octets (clear-octets full old) doubt)))
    (multiple-value-bind (half few) (draw-three chance size)
      (let* ((words (draw-whole-words chance size))
             (front (draw-front chance size (floor size 4)))
             (small-front (draw-front chance size (min 12 (floor size 4)))))
        (flet ((left (kept)
                 (clear-octets full (and-octets held kept))))
          (list (list "nothing" old doubt)
                (list "all" full none)
                (list "all doubtful" full held)
                (list "few doubtful" full (and-octets held few))
                (list "half" (left half) none)
                (list "few left" (left few) none)
                (list "half and doubtful" (left half) (clear-octets held half))
                (list "zeros" none none)
                (list "zeros in doubt" none full)
                (list "any bits" half none)
                (list "any bits in doubt" half few)
                (list "few zeros anywhere" (clear-octets full few) none)
                (list "words" (left words) none)
                (list "words in doubt" (left words) (clear-octets held words))
                (list "front left" (left front) none)
                (list "back left" (left (clear-octets full front)) none)
                (list "small front left" (left small-front) none)
                (list "small front gone" (or-octets old small-front) none)
                (list "zeros written halfway" (and-octets old half) none)
                (list "front of zeros" (clear-octets old front) none)))))))

(defun find-raised-head (shape seen at chance)
  "The flash with a head of a later generation, or NIL without a head. An erase raises single bits,
and this is the worst that it can leave of a head."
  (let ((first-word (read-word seen at))
        (generation (read-word seen (+ at 4))))
    (when (= (logand first-word #xFFFF) +head-mark+)
      (let ((head (spell-head (make-layout (shape-unit shape))
                              (logior generation (ash 1 (draw-below chance 12)))
                              (ash first-word -16)))
            (raised (copy-seq seen)))
        (write-words raised at head)

        raised))))

(defun stream-raised-head (shape event seen doubt chance)
  (let ((raised (and (= (event-kind event) +erase+)
                     (find-raised-head shape seen (event-at event) chance))))
    (if raised
        (stream-one (cons "raised head" (make-state raised (copy-seq doubt))))
        #'empty-stream)))

(defun list-cuts (shape event seen doubt chance)
  "The cuts of the unit or the sector that an event writes."
  (let* ((at (event-at event))
         (is-write (= (event-kind event) +program+))
         (end (+ at (if is-write (shape-unit shape) (shape-sector shape))))
         (old (subseq seen at end))
         (unsure (subseq doubt at end)))
    (if is-write
        (list-torn-programs old unsure (event-data event) chance (shape-piece shape))
        (list-torn-erases old unsure chance))))

(defun stream-torn-states (shape event seen doubt chance)
  "A stream of (name . state): the flash after a cut in the middle of an event, in every kind."
  (lambda ()
    (let ((at (event-at event)))
      (flet ((make-torn (cut)
               (destructuring-bind (name bits in-doubt) cut
                 (cons name (make-state (write-over seen at bits)
                                        (write-over doubt at in-doubt))))))
        (funcall (append-stream
                  (map-lazily #'make-torn (list-cuts shape event seen doubt chance))
                  (lambda () (stream-raised-head shape event seen doubt chance))))))))

(defun list-all-torn (shape event state chance)
  "All torn states of an event at once."
  (loop for pair = (funcall (stream-torn-states shape event (state-seen state) (state-doubt state)
                                                chance))
          then (funcall (cdr pair))
        while pair
        collect (car pair)))
