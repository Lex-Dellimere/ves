;;;; The flash of a chip, what its cells hold, and the faults that a run can find.

(in-package :journal-power)

(defconstant +program+ 1)
(defconstant +erase+ 2)
(defconstant +tell+ 3)

(defconstant +zeros+ 0)
(defconstant +ones+ 1)
(defconstant +each+ 7)
(defconstant +forever+ #xFFFFFFFF)

(defstruct (shape (:constructor make-raw-shape))
  "Sectors, the write unit, and whether a unit may be written twice."
  unit
  sector
  count
  repeats
  piece
  size)

(defun make-shape (unit sector count &key (repeats t) (piece 0))
  (make-raw-shape :unit unit
                  :sector sector
                  :count count
                  :repeats repeats
                  :piece piece
                  :size (* sector count)))

(defun describe-shape (shape)
  (format nil "unit ~D, ~D sectors of ~D~A~A"
          (shape-unit shape)
          (shape-count shape)
          (shape-sector shape)
          (if (shape-repeats shape) "" ", no second write")
          (if (plusp (shape-piece shape))
              (format nil ", written ~D bytes at a time" (shape-piece shape))
              "")))

(defstruct (state (:constructor make-state (seen doubt)))
  "The bits as they read, and which of them read one way or the other."
  seen
  doubt)

(defun blank-state (shape)
  (make-state (make-filled (shape-size shape) #xFF) (make-filled (shape-size shape) 0)))

(defun is-same-state (one two)
  (and (equalp (state-seen one) (state-seen two))
       (equalp (state-doubt one) (state-doubt two))))

(define-condition wrong (error)
  ((reason :initarg :reason :reader wrong-reason))
  (:report (lambda (fault stream)
             (write-string (wrong-reason fault) stream))))

(defun fail-wrong (control &rest arguments)
  (error 'wrong :reason (apply #'format nil control arguments)))

;; It ends the whole run, and no test takes it for a result.
(define-condition run-stopped (error)
  ((reason :initarg :reason :reader stopped-reason))
  (:report (lambda (fault stream)
             (write-string (stopped-reason fault) stream))))

(defun stop-run (control &rest arguments)
  (error 'run-stopped :reason (apply #'format nil control arguments)))

(defun print-now (control &rest arguments)
  (apply #'print-line control arguments)
  (finish-output))

;; An event is (+program+ at data), (+erase+ at) or (+tell+ what value).
(defun event-kind (event)
  (first event))

(defun event-at (event)
  (second event))

(defun event-data (event)
  (third event))

(defun is-tell (event)
  (= (event-kind event) +tell+))

(defun list-results (events &optional most)
  "The values that the program told, at most so many."
  (let ((results (mapcar #'third (remove-if-not #'is-tell events))))
    (subseq results 0 (min (length results) (or most (length results))))))
