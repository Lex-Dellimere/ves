;;;; Works out expected.txt with queues as lists of Common Lisp.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-parts "../shared/expected")

(defpackage :queues
  (:use :cl :ves-base :ves-expected))

(in-package :queues)

(defstruct queue
  size
  (items nil))

(defun is-full (queue)
  (= (length (queue-items queue)) (queue-size queue)))

(defun add-item (queue item)
  (setf (queue-items queue) (append (queue-items queue) (list item))))

(defun run-step (queue kind item)
  "Does what the kind asks and gives the number that says what came of it."
  (cond ((<= kind 6)
         (cond ((< (length (queue-items queue)) (queue-size queue))
                (add-item queue item)
                1)
               (t 2)))
        ((<= kind 12)
         (cond ((null (queue-items queue)) 5)
               ((= (pop (queue-items queue)) item) 3)
               (t 4)))
        ((<= kind 14)
         (when (is-full queue)
           (pop (queue-items queue)))

         (add-item queue item)

         (length (queue-items queue)))
        ((null (queue-items queue)) 6)
        ((is-full queue) 7)
        (t 8)))

(defun run-steps (noise queue items)
  (let ((total 0))
    (dotimes (i 500 total)
      (let* ((choice (draw-noise noise))
             (item (aref items (ash choice -8))))
        (setf total (mix-by-31 total (run-step queue (mod choice 16) item)))))))

(defun write-queue (noise name size items)
  "The lines for 20 runs of steps on one queue."
  (let ((queue (make-queue :size size)))
    (loop repeat 20
          collect (let ((total (run-steps noise queue items)))
                    (format nil "~A ~D ~D ~D " name total
                            (apply #'mix-by-31 0 (queue-items queue))
                            (length (queue-items queue)))))))

(defun main ()
  (let* ((noise (make-noise :state 1))
         (indexes (coerce (loop for index below 256 collect index) 'vector))
         (numbers (map 'vector (lambda (index) (mask-word (* index 2654435761))) indexes))
         (shorts (map 'vector (lambda (number) (logand number #xFFFF)) numbers))
         (lines (loop for (name size items) in (list (list "one" 1 indexes)
                                                     (list "two" 2 shorts)
                                                     (list "seven" 7 numbers)
                                                     (list "many" 64 indexes))
                      append (write-queue noise name size items))))
    (write-expected (this-folder) (append lines (list "65 ")))

    0))

(run-driver #'main :about "Writes expected.txt of this program.")
