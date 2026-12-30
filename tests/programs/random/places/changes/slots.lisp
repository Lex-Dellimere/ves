;;;; Statements that set, turn, match and guard the choices held in slots.

(defpackage :changes-slots
  (:use :cl :ves-base/seeded-random :routines :changes-model :changes-operations
        :changes-statements :changes-places)
  (:export #:write-slot-set #:write-turn #:write-match #:write-guarded))

(in-package :changes-slots)

(defun write-slot-hold (writer slot)
  (let ((source (write-window writer)))
    (make-simple-statement
     (lambda (state)
       (store-slot slot state (make-holding (clone-window (work-out source state)))))
     "~a = Hold(~a)" (expression-text slot) (expression-text source))))

(defun write-slot-idle (slot)
  (make-simple-statement
   (lambda (state) (store-slot slot state (make-idle)))
   "~a = Idle" (expression-text slot)))

(defun write-slot-wait (writer slot)
  (let ((by (write-number writer)))
    (make-simple-statement
     (lambda (state)
       (store-slot slot state (make-waiting (mod (work-out by state) *word*))))
     "~a = Wait(wrap(~a, u32))" (expression-text slot) (expression-text by))))

(defun write-slot-run (writer slot)
  (let ((by (write-number writer)))
    (make-simple-statement
     (lambda (state)
       (store-slot slot state (make-running (job-of (work-out by state)))))
     "~a = Run(job_of(~a))" (expression-text slot) (expression-text by))))

(defun write-slot-copy (writer slot)
  (let ((source (write-slot writer)))
    (make-simple-statement
     (lambda (state) (store-slot slot state (read-slot source state)))
     "~a = ~a" (expression-text slot) (expression-text source))))

(defun write-slot-set (writer depth)
  (declare (ignore depth))
  (let ((slot (write-slot writer))
        (roll (draw-below (writer-source writer) 5)))
    (case roll
      (4 (write-slot-hold writer slot))
      (0 (write-slot-idle slot))
      (1 (write-slot-wait writer slot))
      (2 (write-slot-run writer slot))
      (t (write-slot-copy writer slot)))))

(defun write-turn (writer depth)
  (declare (ignore depth))
  (let ((slot (write-slot writer))
        (name (make-name writer "got")))
    (make-simple-statement
     (lambda (state)
       (multiple-value-bind (slots index) (work-out slot state)
         (add-to-total state (turn-variant slots index))))
     "~a = turn(~a)~%world.total = world.total +% ~a" name (expression-text slot) name)))

(defstruct match
  "A row on the choice of a slot: the lists inside its rows and the names that they give."
  slot
  running
  waiting
  job
  left
  window
  by)

(defun follow-match (match state)
  "The slot changes in the row, and what the row named is read after the statements of the row."
  (multiple-value-bind (slots index) (work-out (match-slot match) state)
    (let* ((variant (svref slots index))
           (payload (variant-payload variant)))
      (case (variant-tag variant)
        (:run
         (setf (svref slots index) (make-waiting (match-by match)))
         (run-shelf (match-running match) state)
         (add-to-total state (+ (job-count payload) (svref (job-tags payload) 1))))
        (:hold
         (setf (svref slots index) (make-waiting (window-low payload)))
         (run-shelf (match-waiting match) state)
         (add-to-total state (window-high payload)))
        (:wait
         (setf (svref slots index) (make-running (job-of payload)))
         (run-shelf (match-waiting match) state)
         (add-to-total state payload))))))

(defun print-run-head (match)
  (let ((shown (expression-text (match-slot match))))
    (format nil "when ~a {~%    Idle -> none~%    Run(~a) -> {~%        ~a = Wait(~d)"
            shown (match-job match) shown (match-by match))))

(defun print-wait-head (match)
  (let ((job (match-job match))
        (left (match-left match)))
    (format nil "        world.total = world.total +% ~a.count as u64 +% ~a.tags[1] as u64~%    ~
                 }~%    Wait(~a) -> {~%        ~a = Run(job_of(~a as u64))"
            job job left (expression-text (match-slot match)) left)))

(defun print-hold-head (match)
  (let ((window (match-window match)))
    (format nil "        world.total = world.total +% ~a as u64~%    }~%    Hold(~a) -> {~%        ~
                 ~a = Wait(~a.low)"
            (match-left match) window (expression-text (match-slot match)) window)))

(defun print-match-tail (match)
  (format nil "        world.total = world.total +% ~a.high as u64~%    }~%}"
          (match-window match)))

(defun list-match-parts (match)
  "The list of the row that waited stands in the row that held a window too."
  (list (print-run-head match)
        (make-nested :depth 2 :shelf (match-running match))
        (print-wait-head match)
        (make-nested :depth 2 :shelf (match-waiting match))
        (print-hold-head match)
        (make-nested :depth 2 :shelf (match-waiting match))
        (print-match-tail match)))

(defun draw-match (writer)
  (let* ((source (writer-source writer))
         (slot (write-slot writer))
         (running (write-shelf writer (draw-inclusive source 0 2) 0))
         (waiting (write-shelf writer (draw-inclusive source 0 1) 0))
         (job (make-name writer "job"))
         (left (make-name writer "left"))
         (window (make-name writer "window"))
         (by (draw-below source 100)))
    (make-match :slot slot
                :running running
                :waiting waiting
                :job job
                :left left
                :window window
                :by by)))

(defun write-match (writer depth)
  (declare (ignore depth))
  (let ((match (draw-match writer)))
    (make-statement :parts (list-match-parts match)
                    :work (lambda (state) (follow-match match state)))))

(defun follow-guard (state start least)
  "A guard reads what the row then changes, and the row reads what it named after that."
  (let* ((world (state-world state))
         (job (job-of start)))
    (setf (svref (world-spare world) 0) (make-running job))

    (when (>= (mod (world-pick world) 3) least)
      (bump-world world)
      (add-to-total state (+ (* (job-count job) 3) (svref (job-tags job) 2))))))

(defun write-guarded (writer depth)
  (declare (ignore depth))
  (let* ((job (make-name writer "job"))
         (got (make-name writer "got"))
         (least (draw-below (writer-source writer) 3))
         (start (draw-below (writer-source writer) 1000)))
    (make-simple-statement
     (lambda (state) (follow-guard state start least))
     "var ~a: u64 = 0~%world.spare = Run(job_of(~d))~%~
      when world.spare {~%    Run(~a) if world.pick % 3 >= ~d -> {~%~
      ~8@t_ = bump(world)~%~
      ~8@t~a = ~a.count as u64 *% 3 +% ~a.tags[2] as u64~%~
      ~4@t}~%    _ -> none~%}~%world.total = world.total +% ~a"
     got start job least got job job got)))
