;;;; The maker of pure functions on numbers of every kind: its draws, names and parts.

;; The files of the maker share one package, since they call each other in both directions.
(defpackage :numbers-made
  (:use :cl :ves-base/seeded-random :more-random :numbers-model :numbers-text)
  (:export #:part #:part-text #:part-work #:part-low #:part-high #:part-kind #:part-scale
           #:make-part #:run-part #:look-up #:missing-name
           #:maker #:make-program-maker #:maker-names #:maker-lists #:maker-override
           #:maker-head-text #:maker-ruled-kinds #:is-likely #:pick #:new-name #:sample-value
           #:find-named #:make-sum #:make-product #:make-divide
           #:declare-rules #:declare-records #:declare-choices #:declare-changers
           #:write-function #:made-function #:made-function-name #:made-function-takes
           #:made-function-gives #:made-function-text #:made-function-work))

(in-package :numbers-made)

;; Defined in files that load later.
(declaim (ftype function make-called make-chosen make-converted make-bitwise make-shift
                make-end make-mixed-end make-negative make-wide make-from-float make-same
                make-sum make-product make-divide make-keep convert-part make-typed make-truth
                settle-part write-float write-item-of-list write-rows write-loop write-changed
                write-changed-by-call write-choice-step write-maybe write-list-step
                write-record-step write-reduced edge-float))

;; A number as an expression: its text, what it gives for the names it reads and its range.
(defstruct (part (:constructor build-part))
  text
  work
  low
  high
  kind
  scale
  is-bare
  float-bits)

(defun make-part (text work low high &key kind (scale 0) is-bare)
  (build-part :text text
              :work work
              :low low
              :high high
              :kind kind
              :scale (if kind (number-kind-scale kind) scale)
              :is-bare is-bare))

(defun run-part (part names)
  (funcall (part-work part) names))

(define-condition missing-name (error)
  ((name :initarg :name))
  (:report (lambda (fault stream)
             (format stream "there is no name ~a" (slot-value fault 'name)))))

(defun look-up (name names)
  (let ((entry (assoc name names :test #'string=)))
    (unless entry
      (error 'missing-name :name name))

    (cdr entry)))

;; A function that stands earlier in the program, with what it gives for the values it takes.
(defstruct made-function
  name
  takes
  gives
  text
  work)

(defstruct declared
  "What the functions may use: the types, the changers and the functions made before."
  (ruled '())
  (floats (list *f32* *f64*))
  (head '())
  (records '())
  (fields '())
  (choices '())
  (changers '())
  (made '()))

(defun make-growing ()
  (make-array 8 :adjustable t :fill-pointer 0))

(defstruct maker
  source
  (count 0)
  ;; The parts that stand for the names in sight.
  (names (make-growing))
  ;; Each list is a name, the kind of its items and their count.
  (lists '())
  (recent (make-growing))
  (past (make-growing))
  (first-parts (make-hash-table :test #'equal))
  (declared (make-declared))
  ;; A driver may pick the operands of sum, product and divide with a function of its own.
  override)

(defun make-program-maker (source)
  (make-maker :source source))

(defun maker-head-text (maker)
  "The declarations of the program."
  (format nil "~{~a~}" (reverse (declared-head (maker-declared maker)))))

(defun maker-ruled-kinds (maker)
  (declared-ruled (maker-declared maker)))

(defun add-head (maker text)
  (push text (declared-head (maker-declared maker))))

(defun is-likely (maker share)
  (is-chosen (maker-source maker) share))

(defun pick (maker items)
  (choose (maker-source maker) items))

(defun draw-roll (maker)
  (draw-fraction (maker-source maker)))

(defun draw-from (maker low high)
  (draw-inclusive (maker-source maker) low high))

(defun new-name (maker letter)
  (format nil "~a~d" letter (incf (maker-count maker))))

(defun add-name (maker part)
  (vector-push-extend part (maker-names maker)))

(defun mark-names (maker)
  (length (maker-names maker)))

(defun forget-names (maker mark)
  (setf (fill-pointer (maker-names maker)) mark))

(defun name-part (maker name kind &optional low high)
  "Puts a name of the kind in sight. Without ends it may hold all of the kind."
  (let ((held (make-part name
                         (lambda (names)
                           (look-up name names))
                         (or low (number-kind-low kind))
                         (or high (number-kind-high kind))
                         :kind kind)))
    (setf (part-float-bits held) (number-kind-bits kind))
    (add-name maker held)
    (setf (gethash name (maker-first-parts maker)) held)))

(defun list-ruled-and-plain (maker)
  (append *whole-kinds* *scaled-kinds* (maker-ruled-kinds maker)))

(defun any-kind (maker)
  (let ((roll (draw-roll maker))
        (ruled (maker-ruled-kinds maker)))
    (cond
      ((and ruled (< roll 0.2d0)) (pick maker ruled))
      ((< roll 0.32d0) (pick maker *scaled-kinds*))
      ((< roll 0.45d0) (pick maker (declared-floats (maker-declared maker))))
      (t (pick maker *whole-kinds*)))))

(defparameter *edge-numbers*
  (list 0 1 -1 2 3 5 7 8 10 15 16 100 127 128 255 256 1000 32767 32768 65535 65536
        (1- *signed-word-end*) *signed-word-end* (- *signed-word-end*) #x7FFFFFFF #x80000000
        #xFFFFFFFF (ash 1 32) (- (ash 1 31)) -128 -129 -32768 *word-most*))

(defun list-recent (maker low high)
  (let ((recent (maker-recent maker)))
    (remove-if-not (lambda (number)
                     (<= low number high))
                   (subseq recent (max 0 (- (length recent) 8))))))

(defun draw-edge (maker low high)
  (let ((ends (remove-if-not (lambda (number)
                               (<= low number high))
                             (append (list low high (1+ low) (1- high)) *edge-numbers*)))
        (roll (draw-roll maker)))
    (if (and ends (< roll 0.6d0))
        (pick maker ends)
        (or (when (< roll 0.8d0)
              (let ((near (draw-from maker -20 20)))
                (when (<= low near high)
                  near)))
            (draw-from maker low high)))))

(defun edge (maker low high)
  "A number from low to high, often at an end or near one that came before."
  (let ((near (list-recent maker low high)))
    (if (and (plusp (length near)) (is-likely maker 0.3d0))
        (let ((found (pick maker near)))
          (limit-number (+ found (pick maker '(-1 0 0 1))) low high))
        (draw-edge maker low high))))

(defun sample-value (maker kind)
  (if (not (is-float-kind kind))
      (edge maker (number-kind-low kind) (number-kind-high kind))
      (or (loop repeat 20
                for value = (edge-float maker (find-base-kind kind))
                when (<= (number-kind-low kind) value (number-kind-high kind))
                  return value)
          (number-kind-high kind))))

(defun find-named (maker good)
  "A name in sight that passes good, or NIL."
  (let ((usable (remove-if-not good (maker-names maker))))
    (when (plusp (length usable))
      (pick maker (if (is-likely maker 0.5d0)
                      (subseq usable (max 0 (- (length usable) 5)))
                      usable)))))
