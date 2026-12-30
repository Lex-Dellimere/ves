;;;; Runs the code of DoubleUnit in the simulator of the Pico 2 on random and hard floats, and
;;;; interrupts it in the middle. run_steps.lisp IMAGE COUNT

(load (merge-pathnames "../boards/simulator/load_simulator.lisp" *load-truename*))
(load (merge-pathnames "floats.lisp" *load-truename*))
(load (merge-pathnames "hard_floats.lisp" *load-truename*))

(defpackage :double-unit-steps
  (:use :cl :words :core-state :core-run :plain-machine :elf-image :exact-floats
        :hard-floats)
  (:import-from :double-unit #:make-double-unit))

(in-package :double-unit-steps)

(defparameter *chance* (make-random-state t))

(defconstant +return-place+ #x2001F000)
(defconstant +first-stack+ #x2001E000)
(defconstant +second-stack+ #x20018000)
(defconstant +most-steps+ 5000)

(defstruct operation
  kind
  start
  end)

(defstruct call
  operation
  left
  right)

(defstruct result
  value
  steps
  took-software)

(defun asks-the-unit (core function)
  "Whether one of the first instructions reads the state of the coprocessor."
  (loop with start = (placed-function-start function)
        for place from start below (+ start 12) by 2
          thereis (= (read-memory core place 2) #xFE10)))

(defun find-function (core functions name)
  "Names stand in the image without their module, so the code has to tell the functions apart."
  (or (find-if (lambda (function)
                 (and (string= (placed-function-name function) name)
                      (asks-the-unit core function)))
               functions)
      (error "the image has no function ~A that uses the coprocessor" name)))

(defun find-operations (core image)
  (loop for (kind name) in '((:add "add")
                             (:multiply "multiply")
                             (:divide "divide")
                             (:square-root "square_root"))
        for function = (find-function core (image-functions image) name)
        for start = (placed-function-start function)
        collect (make-operation :kind kind
                                :start start
                                :end (+ start (placed-function-size function)))))

(defun put-pair (core first value)
  (setf (register core first) (ldb (byte 32 0) value))
  (setf (register core (1+ first)) (ldb (byte 32 32) value)))

(defun take-pair (core first)
  (logior (register core first) (ash (register core (1+ first)) 32)))

(defun put-call (core call stack)
  (put-pair core 0 (call-left call))
  (put-pair core 2 (call-right call))
  (setf (register core 13) stack)
  (setf (register core 14) (logior +return-place+ 1))
  (setf (register core 15) (operation-start (call-operation call))))

(defun is-inside (core operation)
  (<= (operation-start operation) (register core 15) (1- (operation-end operation))))

(defun run-call (core call stack &key interrupt at)
  "Runs to the end of the call. interrupt is called before the step with the number at."
  (put-call core call stack)

  (loop with operation = (call-operation call)
        with took-software = nil
        for steps from 0 below +most-steps+
        until (= (register core 15) +return-place+)
        do (when (eql steps at)
             (funcall interrupt))

           (unless (is-inside core operation)
             (setf took-software t))

           (step-core core)
        finally (return (make-result :value (take-pair core 0)
                                     :steps steps
                                     :took-software took-software))))

(defun leave-block (core)
  "An exception puts the state of an IT block aside."
  (setf (flags-block-state (core-flags core)) 0)
  (setf (flags-is-in-block (core-flags core)) nil))

(defun run-interrupted (core call inner at)
  "The results of a call and of one that interrupts it. The registers stay, as after an exception."
  (let ((found nil))
    (flet ((interrupt ()
             (let ((registers (copy-seq (core-registers core)))
                   (flags (copy-structure (core-flags core))))
               (leave-block core)
               (setf found (run-call core inner +second-stack+))
               (replace (core-registers core) registers)
               (setf (core-flags core) flags))))
      (values (run-call core call +first-stack+ :interrupt #'interrupt :at at) found))))

(defun draw-call (operation)
  "Half of the calls are hard to round."
  (destructuring-bind (left right)
      (if (zerop (random 2 *chance*))
          (list (draw-float) (draw-float))
          (draw-hard-pair (operation-kind operation)))
    (make-call :operation operation :left left :right right)))

(defun draw-any-call (operations)
  (draw-call (nth (random (length operations) *chance*) operations)))

(defun is-right (call result)
  (= (result-value result)
     (find-exact (operation-kind (call-operation call)) (call-left call) (call-right call))))

(defun report-wrong (call result place)
  (format t "~(~A~) of ~16,'0X and ~16,'0X gives ~16,'0X ~A~%"
          (operation-kind (call-operation call))
          (call-left call)
          (call-right call)
          (result-value result)
          place))

(defun check-alone (core operation count)
  "How many calls were wrong. Prints the steps of the longest call that stayed with the unit."
  (let ((wrong 0) (software 0) (longest 0))
    (loop repeat count
          do (let* ((call (draw-call operation))
                    (result (run-call core call +first-stack+)))
               (if (result-took-software result)
                   (incf software)
                   (setf longest (max longest (result-steps result))))

               (unless (is-right call result)
                 (incf wrong)
                 (report-wrong call result "alone"))))

    (format t "~(~A~): ~D calls, ~D wrong, ~D in software, else ~D instructions at most~%"
            (operation-kind operation) count wrong software longest)
    wrong))

(defun check-interrupted (core operations count)
  (let ((wrong 0) (busy 0))
    (loop repeat count
          do (let* ((call (draw-any-call operations))
                    (inner (draw-any-call operations))
                    (at (random 45 *chance*)))
               (multiple-value-bind (result found) (run-interrupted core call inner at)
                 (unless (is-right call result)
                   (incf wrong)
                   (report-wrong call result (format nil "interrupted at step ~D" at)))

                 (when found
                   (when (result-took-software found)
                     (incf busy))

                   (unless (is-right inner found)
                     (incf wrong)
                     (report-wrong inner found (format nil "inside step ~D" at)))))))

    (format t "interrupted: ~D calls, ~D wrong, ~D times in software inside~%" count wrong busy)
    wrong))

(defun main (path count)
  (let* ((machine (make-bare-machine path t))
         (core (machine-core machine))
         (operations (find-operations core (machine-image machine))))
    (setf (core-double-unit core) (make-double-unit))
    (setf (float-unit-access (core-float-unit core)) #x00F00300)

    (+ (loop for operation in operations
             sum (check-alone core operation count))
       (check-interrupted core operations count))))

(destructuring-bind (path count) (rest sb-ext:*posix-argv*)
  (sb-ext:exit :code (if (zerop (main path (parse-integer count))) 0 1)))
