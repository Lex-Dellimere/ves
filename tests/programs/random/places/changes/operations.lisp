;;;; The functions of a program that changes its World, as work on the values of the model.

(defpackage :changes-operations
  (:use :cl :changes-model)
  (:export #:grow-window #:sink-window #:close-window #:rebuild-window #:creep-window
           #:widen-window #:sweep-group #:widest-group #:renew-group #:push-value #:span-buffer
           #:fill-buffer #:turn-variant #:bump-world #:weigh-window #:weigh-variant
           #:weigh-group))

(in-package :changes-operations)

(defun grow-window (window by)
  (setf (window-high window) (add-capped (window-high window) (mod by 100))))

(defun sink-window (window by)
  (setf (window-low window) (max (- (window-low window) (mod by 100)) 0)))

(defun close-window (window by)
  (setf (window-low window)
        (min (add-capped (window-low window) (mod by 100)) (window-high window)))
  (setf (svref (window-marks window) (mod by 4)) (mod by 256)))

(defun rebuild-window (window by)
  (let ((low (mod by 1000000)))
    (setf (window-high window) (add-capped low (mod (window-high window) 1000)))
    (setf (window-low window) low)))

(defun creep-window (window by)
  (loop repeat 4
        do (if (< (window-low window) (window-high window))
               (incf (window-low window))
               (setf (window-high window) (add-capped (window-high window) (mod by 3))))))

(defun widen-window (window)
  "A new window of half the low and one more than the high."
  (window-of (floor (window-low window) 2)
             (add-capped (window-high window) 1)
             (window-marks window)))

(defun raise-windows (group)
  (dotimes (at 3)
    (let ((held (group-open group))
          (window (svref (group-windows group) at)))
      (if (< (window-low held) (window-high held))
          (incf (window-low held))
          (setf (window-high held) (add-capped (window-high held) 2)))

      (setf (window-high window) (add-capped (window-high window) (mod (window-low held) 50))))))

(defun sweep-group (group by)
  (raise-windows group)

  (loop repeat 2
        do (dotimes (at 3)
             (creep-window (svref (group-windows group) at) by))))

(defun wider-window (one two)
  (if (< (- (window-high one) (window-low one)) (- (window-high two) (window-low two)))
      two
      one))

(defun widest-group (group)
  (let ((best (group-open group)))
    (loop for window across (group-windows group)
          do (setf best (wider-window best window)))

    (setf (group-open group) (clone-window best))

    (let ((old (map 'vector #'clone-window (group-windows group))))
      (setf (group-windows group)
            (coerce (loop for at below 3
                          collect (widen-window (svref old (- 2 at))))
                    'vector)))))

(defun keep-wider-windows (group)
  "Puts in the place of each window the wider one of it and the open one."
  (let ((open (group-open group)))
    (setf (group-windows group)
          (map 'vector
               (lambda (window) (clone-window (wider-window window open)))
               (group-windows group)))))

(defun renew-group (group)
  (keep-wider-windows group)

  (let ((low (window-low (group-open group))))
    (dotimes (at 3)
      (let* ((held (svref (group-windows group) at))
             (following (add-capped (floor (window-low held) 2) (mod low 7))))
        (setf (group-open group)
              (window-of following (add-capped following 9) (window-marks held)))
        (setf (svref (group-windows group) at) (clone-window (group-open group)))
        (setf low following)))))

(defun push-value (buffer value)
  "A full buffer starts over and drops the value."
  (if (< (buffer-used buffer) 8)
      (progn
        (setf (svref (buffer-bytes buffer) (buffer-used buffer)) (mod value 256))
        (incf (buffer-used buffer)))
      (setf (buffer-used buffer) 0)))

(defun span-buffer (buffer value)
  (setf (buffer-last buffer) (max (buffer-first buffer) (mod value 5000)))
  (setf (buffer-first buffer) (floor (buffer-first buffer) 2)))

(defun fill-buffer (buffer by)
  (dotimes (at (1+ (mod by 6)))
    (push-value buffer (mod (+ at by) *wide*))

    (if (< (buffer-first buffer) (buffer-last buffer))
        (incf (buffer-first buffer))
        (setf (buffer-last buffer) (add-capped (buffer-first buffer) 3)))))

(defun weigh-window (window)
  (mod (+ (* (window-low window) 3) (window-high window) (svref (window-marks window) 1))
       *wide*))

(defun weigh-variant (variant)
  (let ((payload (variant-payload variant)))
    (ecase (variant-tag variant)
      (:idle 1)
      (:run (mod (+ (job-count payload) (* (svref (job-tags payload) 0) 5)) *wide*))
      (:hold (mod (* (weigh-window payload) 19) *wide*))
      (:wait (mod (* payload 11) *wide*)))))

(defun add-weights (total factor weights)
  (dolist (weight weights total)
    (setf total (mod (+ (* total factor) weight) *wide*))))

(defun weigh-group (group)
  (let* ((open (weigh-window (group-open group)))
         (windows (add-weights open 7 (map 'list #'weigh-window (group-windows group))))
         (slots (add-weights windows 13 (map 'list #'weigh-variant (group-slots group)))))
    (add-weights slots 17 (mapcar #'job-count (group-queue group)))))

(defun turn-running (slots index job)
  (setf (svref slots index) (make-waiting (job-count job)))

  (mod (+ (job-count job) (svref (job-tags job) 3)) *wide*))

(defun turn-holding (slots index window)
  (let ((held (clone-window window)))
    (creep-window held (window-high window))

    (setf (svref slots index)
          (if (< (window-low held) (window-high held))
              (make-holding held)
              (make-waiting (window-low held))))

    (weigh-window window)))

(defun follow-waiting (left)
  "What a slot holds after it waited for this long."
  (case (mod left 3)
    (0 (make-idle))
    (1 (make-running (job-of (+ left 3))))
    (t (make-holding (window-of (mod left 100) (add-capped 100 left) (vector 1 1 2 2))))))

(defun turn-waiting (slots index left)
  (setf (svref slots index) (follow-waiting left))

  left)

(defun turn-variant (slots index)
  "Changes the slot at this place and gives the number that turn returns."
  (let* ((variant (svref slots index))
         (payload (variant-payload variant)))
    (ecase (variant-tag variant)
      (:idle
       (setf (svref slots index) (make-waiting 7))
       1)
      (:run (turn-running slots index payload))
      (:hold (turn-holding slots index payload))
      (:wait (turn-waiting slots index payload)))))

(defun bump-world (world)
  (setf (world-pick world) (mod (1+ (world-pick world)) *word*))
  (setf (svref (world-spare world) 0) (make-running (job-of (world-pick world))))
  (setf (window-high (world-main world)) (add-capped (window-high (world-main world)) 1))

  (mod (world-pick world) 3))
