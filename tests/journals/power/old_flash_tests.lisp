;;;; Flash that is near its last erase, and flash that holds something of another firmware.

(in-package :journal-power)

(defstruct worn
  "A exploration, and a region with few erases left before the last one that a head can count."
  exploration
  state
  known
  title)

(defun wear-region (bench name shape below)
  (let ((layout (make-layout (shape-unit shape)))
        (exploration (make-exploration (find-one-journal bench shape) :fails t))
        (commands (append (list-looks 1)
                          (list-stores (* 2 (count-places-of-sector shape))))))
    (multiple-value-bind (events state known)
        (run-script exploration (blank-state shape) commands (list-nothing 1))
      (declare (ignore events))

      (let ((highest (nth-value 1 (move-generations layout (state-seen state)
                                                    (shape-sector shape) 0))))
        (multiple-value-bind (seen moved)
            (move-generations layout (state-seen state) (shape-sector shape)
                              (- +last-generation+ below highest))
          (make-worn :exploration exploration
                     :state (make-state seen (state-doubt state))
                     :known known
                     :title (format nil "generation ~(0x~X~) ~A" moved name)))))))

(defun test-later-generations (bench)
  "A region whose count of erases is near the last one that a head can hold."
  (loop for (name . shape) in (list-chips bench "F405" "G4" "many")
        sum (loop for below below 4
                  sum (let ((worn (wear-region bench name shape below))
                            (commands (append (list-looks 1)
                                              (list-stores (* 3 (count-places-of-sector shape))
                                                           :first 5000))))
                        (cut-run bench (worn-title worn) (worn-exploration worn) (worn-state worn)
                                 commands (worn-known worn))))))

(defun storm-worn-region (bench name shape below)
  (let* ((options (bench-options bench))
         (worn (wear-region bench name shape below))
         (exploration (worn-exploration worn)))
    (setf (exploration-settles exploration) (options-steady options))
    (run-storms exploration
                (worn-state worn)
                (worn-known worn)
                (1+ (floor 1000 (options-every options)))
                (format nil "~D ~D" (options-seed options) (options-part options))
                :first 5000)
    (print-now "storm, ~A: ~D histories, ~D starts, wrong ~D"
               (worn-title worn) (exploration-cases exploration)
               (flash-program-starts (exploration-later exploration))
               (exploration-wrong exploration))

    (exploration-wrong exploration)))

(defun test-worn-storm (bench)
  "Up to 150 starts in a row, most of them cut, while the region comes to its last erase. Once the
cuts have used up its places, a start can't write down which value it gave, and the next one may
give another. Each has to be the last one kept or one that was begun after it."
  (loop for (name . shape) in (list-chips bench "F405" "G4" "Pico2" "many")
        sum (loop for below in '(0 1 3)
                  sum (storm-worn-region bench name shape below))))

(defun read-code (program size)
  "So much of the bytes of a built program, past its head."
  (let* ((data (read-bytes (flash-program-path program)))
         (tail (subseq data (min #x100 (length data))))
         (code (make-filled (min size (* 8 (length tail))) 0)))
    (dotimes (i (length code) code)
      (setf (aref code i) (aref tail (mod i (length tail)))))))

(defun read-written (program shape commands)
  "The flash after a start of another program on blank flash."
  (state-seen (started-after (run-one-start program (blank-state shape) commands))))

(defun scatter-spots (chance size)
  (let ((spots (make-filled size #xFF)))
    (loop repeat 5
          do (setf (aref spots (draw-below chance size)) 0))

    spots))

(defun list-remains (bench name shape program)
  "What another firmware may have left, each as (what . bytes)."
  (let* ((chance (make-chance name))
         (code (read-code program (shape-size shape)))
         (half (shape-sector shape))
         (clean (make-filled half #xFF))
         (spots (scatter-spots chance (shape-size shape)))
         (others (read-written (find-program bench "other" shape (list (long-journal 9 "Other")))
                               shape
                               (append (list-looks 1) (list-stores 5))))
         (namesakes (read-written (find-program bench "namesake" shape (list (long-journal 9)))
                                  shape
                                  (append (list-looks 1)
                                          (list-stores
                                           (+ (count-places-of-sector shape 13) 3))))))
    (list (cons "random bits" (draw-bytes chance (shape-size shape)))
          (cons "zeros" (make-filled (shape-size shape) 0))
          (cons "code" code)
          (cons "code behind a blank sector" (concatenate 'octets clean (subseq code half)))
          (cons "code before a blank sector"
                (concatenate 'octets
                             (subseq code 0 half)
                             (make-filled (- (shape-size shape) half) #xFF)))
          (cons "a few written words" spots)
          (cons "another journal" others)
          (cons "a journal of the same name with other fields" namesakes))))

(defun cut-remains (bench name shape)
  (let ((program (find-one-journal bench shape)))
    (loop for (what . seen) in (list-remains bench name shape program)
          sum (cut-run bench
                       (format nil "remains, ~A, ~A" what name)
                       (make-exploration program)
                       (make-state seen (make-filled (shape-size shape) 0))
                       (append (list-looks 1) (list-stores 4))
                       (list-nothing 1)))))

(defun test-remains (bench)
  "Flash that holds something of another firmware."
  (loop for (name . shape) in (list-chips bench "F405" "G4" "Pico2" "pages")
        sum (cut-remains bench name shape)))
