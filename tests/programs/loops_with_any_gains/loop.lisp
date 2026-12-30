;;;; The control loop in exact numbers, with its gains and period drawn from noise.

(defpackage :gain-loop
  (:use :cl :ves-expected)
  (:export #:one-step #:start-loop #:restart-loop #:step-loop #:read-sum))

(in-package :gain-loop)

(defconstant one-step 65536)
(defconstant fine-step (ash 1 28))
(defconstant widest (* 100000 one-step))

(defparameter *periods*
  '(1000 125000 1000000 10000000 33000000 1000000000 60000000000 3600000000000))

(defun draw-gain (noise)
  (let ((size (ash noise -3))
        (kind (logand noise 7)))
    (if (< kind 2)
        (nth kind '(0 50000))
        (destructuring-bind (count factor)
            (case kind
              (2 '(1000 0.0000001d0))
              (3 '(5000000 0.01d0))
              (otherwise '(100000 0.001d0)))
          (limit-value (make-single (* (mod size count) (make-single factor))) 0 50000)))))

(defun draw-gains (noise)
  (let ((second-noise (shift-noise noise)))
    (list (draw-gain noise)
          (draw-gain second-noise)
          (draw-gain (shift-noise second-noise)))))

(defun weigh-gain (value)
  (limit-value (round (* value fine-step)) 0 (* 50000 fine-step)))

(defun scale-part (factor difference)
  (ash (1+ (ash (* factor difference) -15)) -1))

(defstruct gain-loop
  proportional
  integral
  derivative
  low
  high
  fit
  (sum 0)
  (before nil))

(defun start-loop (noise low high fit)
  (let ((period (nth (ash noise -29) *periods*)))
    (destructuring-bind (proportional integral derivative) (draw-gains noise)
      (let ((seconds (make-single (/ (make-single period) 1000000000))))
        (make-gain-loop :proportional (weigh-gain proportional)
                        :integral (weigh-gain (make-single (* integral seconds)))
                        :derivative (weigh-gain (make-single (/ derivative seconds)))
                        :low low
                        :high high
                        :fit fit)))))

(defun restart-loop (state)
  (setf (gain-loop-sum state) 0)
  (setf (gain-loop-before state) nil))

(defun read-sum (state)
  (gain-loop-sum state))

(defun limit-output (state steps)
  (limit-value (funcall (gain-loop-fit state) (/ steps one-step))
               (gain-loop-low state)
               (gain-loop-high state)))

(defun is-pushing-further (state given error-steps)
  (or (and (= given (gain-loop-high state)) (plusp error-steps))
      (and (= given (gain-loop-low state)) (minusp error-steps))))

(defun step-loop (state wanted measured)
  (let* ((goal (round (* wanted one-step)))
         (place (round (* measured one-step)))
         (error-steps (limit-value (- goal place) (- widest) widest))
         (moved (if (gain-loop-before state)
                    (limit-value (- place (gain-loop-before state)) (- widest) widest)
                    0))
         (most (* 100000 50000 fine-step))
         (total (limit-value (+ (gain-loop-sum state)
                                (scale-part (gain-loop-integral state) error-steps))
                             (- most)
                             most))
         (whole (- (+ (scale-part (gain-loop-proportional state) error-steps) total)
                   (scale-part (gain-loop-derivative state) moved)))
         (steps (limit-value (ash (1+ (ash whole -11)) -1) (- (ash 1 48)) (ash 1 48)))
         (given (limit-output state steps)))
    (setf (gain-loop-before state) place)

    (unless (is-pushing-further state given error-steps)
      (setf (gain-loop-sum state) total))

    given))
