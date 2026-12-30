;;;; Puts mistakes into the compiler, one at a time, and checks that the loops find them.

(defpackage :lanes-planted
  (:use :cl :ves-base :lanes-writer :lanes-judging)
  (:export #:check-mistakes))

(in-package :lanes-planted)

(defstruct mistake
  name
  place
  old
  new)

(defparameter *seeds-of-a-mistake* 200)

(defparameter *seconds-of-a-compiler* 900)

(defparameter *totals-file* "ves/x86/lanes/lane_totals.ves")

(defparameter *x86-mistakes*
  (list
   (make-mistake
    :name "totals are written at the size of the items"
    :place *totals-file*
    :old "sum(work, width, VectorState::size_of(work, step.width), total, source, adds)"
    :new "sum(work, width, VectorState::size_of(work, step.from), total, source, adds)")
   (make-mistake
    :name "items that no round asked for are added"
    :place *totals-file*
    :old "is_part = step.from < step.width and VectorState::bytes_of(work, step.from) < 16"
    :new "is_part = step.from < step.width and VectorState::bytes_of(work, step.from) < 8")
   (make-mistake
    :name "a max keeps the range that was declared for it"
    :place "ves/machine/vectors/lane_patterns.ves"
    :old "node = VectorNodes::within(declared, least, most)"
    :new (concatenate 'string
                      "node = VectorNodes::within(declared, Wide::smaller(least, low), "
                      "Wide::larger(most, high))"))
   (make-mistake
    :name "a signed shift stays signed for a value that can't be negative"
    :place "ves/machine/vectors/lane_reading.ves"
    :old (format nil "            true -> ShiftRightLanes~%            false -> kind~%")
    :new (format nil "            true -> kind~%            false -> kind~%"))))

(defparameter *arm64-mistakes*
  (list
   (make-mistake
    :name "items that no round asked for are added"
    :place "ves/arm64/lanes/lane_sums.ves"
    :old "bytes < max([total.bytes, step.width]) and not is_whole"
    :new "bytes < min([total.bytes, step.width]) and not is_whole")
   (make-mistake
    :name "two places of one list are read as one"
    :place "ves/arm64/lanes/lane_memory.ves"
    :old "distance = stream.distance +% (step.distance -% stream.anchor),"
    :new "distance = stream.distance,")
   (make-mistake
    :name "a value that is read again takes a product"
    :place "ves/arm64/lanes/lane_waits.ves"
    :old (format nil "true -> VectorState::gone~%            ~
                      false -> VectorState::take_over(work, other, part)")
    :new (format nil "true -> VectorState::gone~%            ~
                      false -> VectorNumbers::part(work, other, part)"))
   (make-mistake
    :name "a register that was borrowed is not given back"
    :place "ves/arm64/lanes/vector_places.ves"
    :old "Encoder::registers(code, kept.general, kept.register, 0)"
    :new "Encoder::registers(code, kept.general, 0, 0)")
   (make-mistake
    :name "a value is held at the ends of a signed type on its way to an unsigned one"
    :place "ves/arm64/lanes/lane_conversions.ves"
    :old "when step.is_signed or span.width > step.width {"
    :new "when step.is_signed or span.width >= step.width {")
   (make-mistake
    :name "a counter starts again in each vector"
    :place "ves/arm64/lanes/lane_counts.ves"
    :old "before = VectorState::home_register(work, number, part -% 2)"
    :new "before = VectorState::home_register(work, number, 0)")))

(defparameter *parts* '("ves" "tools" "core" "stdlib" "targets" "chips" "boards"))

(defun copy-compiler-source (tree)
  (dolist (part *parts*)
    (copy-folder (project-path part) (join-path tree part)))

  (copy-file (project-path "build.ves") (join-path tree "build.ves"))
  (make-folder (join-path tree "build")))

(defun build-compiler (compiler tree)
  "Builds the source of the tree and gives the new compiler."
  (run-program (list compiler tree) :stack :unlimited :seconds *seconds-of-a-compiler*)

  (let ((built (join-path tree "build" "program"))
        (new-compiler (join-path tree "build" "ves")))
    (copy-file built new-compiler)
    (delete-path built)

    new-compiler))

(defun try-seeds (bench folder jobs)
  "Tries seeds until one differs, and gives how many were tried and how many sizes differ."
  (let ((sizes (list-lane-sizes (bench-target bench)))
        (seeds (loop for seed from 1 to *seeds-of-a-mistake*
                     collect seed))
        (tried 0)
        (wrong 0)
        (lock (sb-thread:make-mutex)))
    (run-jobs (lambda (seed)
                (when (zerop wrong)
                  (let ((found (try-program bench
                                            (draw-lane-program seed)
                                            (join-path folder (format nil "seed_~d" seed))
                                            sizes)))
                    (sb-thread:with-mutex (lock)
                      (incf tried)
                      (incf wrong (length found))
                      (dolist (one found)
                        (print-line "different ~d~a" seed (describe-found one)))))))
              seeds
              :jobs jobs)

    (values tried wrong)))

(defun check-mistake (compiler target mistake jobs)
  "Whether the loops find the mistake in a compiler that has it."
  (with-work-folder (tree)
    (copy-compiler-source tree)

    (let ((path (join-path tree (mistake-place mistake)))
          (old (mistake-old mistake)))
      (if (/= (count-places old (read-text path)) 1)
          (progn (print-line "no place for the mistake: ~a" (mistake-name mistake))
                 nil)
          (progn
            (write-text path (replace-once (read-text path) old (mistake-new mistake)))

            (let ((bench (make-bench :compiler (build-compiler compiler tree) :target target)))
              (multiple-value-bind (tried wrong) (try-seeds bench tree jobs)
                (print-line "~d programs, ~d wrong" tried wrong)
                (print-line "~:[MISSED~;found~]: ~a" (plusp wrong) (mistake-name mistake))

                (plusp wrong))))))))

(defun check-mistakes (compiler target jobs)
  "Gives the count of the mistakes that are missed. The compiler has to build its own source."
  (loop for mistake in (if (string= target "LinuxArm64") *arm64-mistakes* *x86-mistakes*)
        count (not (check-mistake compiler target mistake jobs))))
