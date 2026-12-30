;;;; The bytes of a journal in flash, written apart from core/journal/format.ves to compare.

(in-package :journal-power)

(defconstant +blank+ #xFFFFFFFF)
(defconstant +last-generation+ #x00FFFFFF)
(defconstant +is-ending+ #x7C)
(defconstant +head-mark+ #x25A)

(defun add-to-check (total word)
  (dotimes (i 4 total)
    (setf total (logxor total (ldb (byte 8 (* 8 i)) word)))

    (dotimes (j 8)
      (setf total (logxor (ash total -1)
                          (if (oddp total) #x82F63B78 0))))))

(defun check-words (words)
  (logxor (reduce #'add-to-check words :initial-value +blank+) +blank+))

(defstruct (layout (:constructor make-raw-layout))
  unit
  unit-words
  head-words
  first-place)

(defun make-layout (unit)
  (let* ((unit-words (floor unit 4))
         (head-words (* (floor (+ 15 unit) unit) unit-words)))
    (make-raw-layout :unit unit
                     :unit-words unit-words
                     :head-words head-words
                     :first-place (* 4 (+ head-words (* 2 unit-words))))))

(defun pad-word (layout word)
  "The word at the start of a unit of its own."
  (cons word (make-list (1- (layout-unit-words layout)) :initial-element 0)))

(defun spell-head (layout generation place-size)
  (let ((words (append (list (logior #x5A (ash 2 8) (ash place-size 16))
                             generation
                             (logior (layout-unit layout) (ash (layout-first-place layout) 16)))
                       (make-list (- (layout-head-words layout) 4) :initial-element 0))))
    (append words
            (list (check-words words))
            (pad-word layout (logior #xA5 (ash (logand generation #xFFFFFF) 8))))))

(defun spell-record (layout generation place body)
  "body: the words after the first unit, without the check."
  (let* ((words (append (pad-word layout (logior #xC3 (ash (logand generation #xFFFFFF) 8)))
                        body))
         (sum-of-all (check-words (list* generation place words))))
    (append words
            (list sum-of-all)
            (pad-word layout (logior #xA5 (ash (logand sum-of-all #xFFFFFF) 8))))))

(defun find-body (layout words)
  "The words of a record between its first unit and its check."
  (subseq words
          (layout-unit-words layout)
          (- (length words) (layout-unit-words layout) 1)))

(defun read-record (data start layout place-size place)
  (let ((at (+ start (layout-first-place layout) (* place place-size))))
    (read-words data at (floor place-size 4))))

(defun move-record (layout data start place-size place generation distance)
  (let ((old (read-record data start layout place-size place)))
    (unless (= (first old) +blank+)
      (let ((body (find-body layout old)))
        (unless (equal (spell-record layout (- generation distance) place body) old)
          (fail-wrong "a record is not as the layout says"))

        (write-words data
                     (+ start (layout-first-place layout) (* place place-size))
                     (spell-record layout generation place body))))))

(defun move-sector (layout made start sector-size distance)
  "Moves one sector up and gives its generation, or NIL for a sector without a head."
  (let ((first-word (read-word made start)))
    (when (= (logand first-word #xFFFF) +head-mark+)
      (let* ((place-size (ash first-word -16))
             (former (read-word made (+ start 4)))
             (generation (+ former distance))
             (head (spell-head layout generation place-size)))
        (unless (equal (spell-head layout former place-size)
                       (read-words made start (length head)))
          (fail-wrong "the head of a sector is not as the layout says"))

        (write-words made start head)

        (dotimes (place (floor (- sector-size (layout-first-place layout)) place-size))
          (move-record layout made start place-size place generation distance))

        generation))))

(defun move-generations (layout data sector-size distance)
  "The same flash with every generation moved up, and the highest generation."
  (let ((made (copy-seq data))
        (highest 0))
    (loop for start from 0 below (length data) by sector-size
          for generation = (move-sector layout made start sector-size distance)
          when generation
            do (setf highest (max highest generation)))

    (values made highest)))

(defun is-used-place (state at size)
  (or (notevery (lambda (byte) (= byte #xFF)) (subseq (state-seen state) at (+ at size)))
      (notevery #'zerop (subseq (state-doubt state) at (+ at size)))))

(defun is-sealed-end (layout words generation place)
  (let ((body (find-body layout words)))
    (and (= (logand (ash (second body) -16) #xFF) +is-ending+)
         (equal (spell-record layout generation place body) words))))

(defun judge-sector (state shape layout start)
  "The generation and the free places of a sector that may be the current one, or NIL."
  (let* ((first-word (read-word (state-seen state) start))
         (generation (read-word (state-seen state) (+ start 4)))
         (size (ash first-word -16)))
    (when (and (= (logand first-word #xFFFF) +head-mark+)
               (>= size (+ (* 8 (layout-unit-words layout)) 16))
               (zerop (mod size (shape-unit shape))))
      (let ((count (floor (- (shape-sector shape) (layout-first-place layout)) size))
            (used 0)
            (has-end nil))
        (dotimes (place count)
          (when (is-used-place state (+ start (layout-first-place layout) (* place size)) size)
            (setf used (1+ place)))

          (when (is-sealed-end layout
                               (read-record (state-seen state) start layout size place)
                               generation
                               place)
            (setf has-end t)))

        (when has-end
          (list generation (- count used)))))))

(defun is-later (one two)
  (or (> (first one) (first two))
      (and (= (first one) (first two)) (> (second one) (second two)))))

(defun count-free-places (state shape)
  "The blank places behind the last record of the current sector, which is the latest one with a
sealed end of its copies."
  (let ((layout (make-layout (shape-unit shape)))
        (current (list 0 (shape-sector shape))))
    (loop for start from 0 below (shape-size shape) by (shape-sector shape)
          for found = (judge-sector state shape layout start)
          when (and found (is-later found current))
            do (setf current found))

    (second current)))
