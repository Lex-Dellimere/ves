;;;; Random loops over the bits of a check, against a model.

(defpackage :checks
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :loop-steps)
  (:export #:*targets* #:write-program))

(in-package :checks)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxRISCV32" "LinuxArm64" "LinuxRISCV64"))

(defparameter *check-count* 5)

(defparameter *calls-of-each* 5)

(defparameter *byte-count* 6)

(defparameter *twists* '("adds" "two_bits" "far" "each_round" "before" "counter"))

(defparameter *forms* '("row" "equal" "apart" "mask" "times"))

;; A round with one of these twists can be written as a mix without a choice.
(defparameter *plain-twists* '("" "each_round" "counter" "far"))

(defstruct rule
  "What one round does to the value."
  type
  rises
  polynomial
  twist
  extra)

(defstruct beside
  "The work of a round that is no part of the check."
  steps
  stores
  comes-late)

(defstruct bit-check
  name
  rule
  form
  rounds
  first-total
  byte-shift
  beside)

(defstruct beside-state
  (side 0)
  (items (make-array 8 :initial-element 0)))

(defun choose-twist (source)
  (if (is-chosen source 0.35d0)
      (choose source *twists*)
      ""))

(defun choose-first-total (source type)
  (choose-one-of source 0 (find-most type) (draw-below source (1+ (find-most type)))))

(defun choose-byte-shift (source type)
  "How far each byte is shifted up, so that it stays inside the type."
  (if (> (find-width type) 8)
      (draw-below source (- (find-width type) 7))
      0))

(defun choose-side-steps (source)
  "Pairs of a sign and a number."
  (loop repeat (choose-one-of source 0 0 0 1 5 18 30 50)
        collect (cons (choose-one-of source "+%" "^" "*%")
                      (logior (draw-range source 3 (ash 1 16)) 1))))

(defun choose-beside (source)
  (let* ((steps (choose-side-steps source))
         (stores (and steps (is-chosen source 0.6d0)))
         (comes-late (is-chosen source 0.6d0)))
    (make-beside :steps steps :stores stores :comes-late comes-late)))

(defun choose-bit-check (source name)
  (let* ((type (choose-one-of source "u8" "u16" "u16" "u32" "u32"))
         (rises (is-chosen source 0.5d0))
         (rounds (choose-one-of source 8 8 8 8 16 24 32 4 7 9))
         (polynomial (choose-nonzero source type))
         (form (choose source (if rises (subseq *forms* 0 3) *forms*)))
         (twist (choose-twist source))
         (extra (choose-nonzero source type))
         (first-total (choose-first-total source type))
         (byte-shift (choose-byte-shift source type))
         (beside (choose-beside source)))
    (make-bit-check :name name
                    :rule (make-rule :type type
                                     :rises rises
                                     :polynomial polynomial
                                     :twist twist
                                     :extra extra)
                    :form form
                    :rounds rounds
                    :first-total first-total
                    :byte-shift byte-shift
                    :beside beside)))

(defun has-twist (rule twist)
  (string= (rule-twist rule) twist))

(defun find-distance (rule)
  (if (has-twist rule "far") 2 1))

(defun find-mask (rule)
  "The bits that a round tests."
  (let ((leaving (if (rule-rises rule) (ash 1 (1- (find-width (rule-type rule)))) 1)))
    (if (has-twist rule "two_bits")
        (logior leaving 4)
        leaving)))

(defun move-value (rule value number)
  (let* ((distance (find-distance rule))
         (moved (cut-number (ash value (if (rule-rises rule) distance (- distance)))
                            (rule-type rule))))
    (cond ((has-twist rule "each_round") (logxor moved (rule-extra rule)))
          ((has-twist rule "counter") (logxor moved number))
          (t moved))))

(defun mix-polynomial (rule moved)
  (cut-number (if (has-twist rule "adds")
                  (+ moved (rule-polynomial rule))
                  (logxor moved (rule-polynomial rule)))
              (rule-type rule)))

(defun work-out-round (rule value number)
  (let ((moved (move-value rule value number)))
    (if (logtest value (find-mask rule))
        (mix-polynomial rule moved)
        moved)))

(defun work-beside (steps side value)
  (reduce (lambda (worked side-step)
            (cut-number (apply-operator (car side-step) worked (cdr side-step)) "u32"))
          steps
          :initial-value (logxor side value)))

(defun note-beside (beside state value number)
  (when (beside-steps beside)
    (setf (beside-state-side state)
          (work-beside (beside-steps beside) (beside-state-side state) value)))

  (when (beside-stores beside)
    (setf (aref (beside-state-items state) (logand number 7)) (beside-state-side state))))

(defun run-rounds (check state start)
  "What the rounds give for one byte."
  (let ((value start)
        (before 0))
    (loop for number from 1 to (bit-check-rounds check)
          do (note-beside (bit-check-beside check) state value number)
             (psetf value (work-out-round (bit-check-rule check) value number)
                    before value))

    (if (has-twist (bit-check-rule check) "before")
        (logxor value before)
        value)))

(defun list-beside-results (beside state)
  (cond ((beside-stores beside) (coerce (beside-state-items state) 'list))
        ((beside-steps beside) (list (beside-state-side state)))
        (t '())))

(defun work-out-check (check data)
  (let* ((state (make-beside-state))
         (beside (bit-check-beside check))
         (type (rule-type (bit-check-rule check)))
         (total (bit-check-first-total check)))
    (dolist (byte data)
      (when (beside-stores beside)
        (setf (beside-state-side state) 0))

      (setf total (run-rounds check state (logxor total (ash byte (bit-check-byte-shift check))))))

    (reduce (lambda (mixed item) (logxor mixed (cut-number item type)))
            (list-beside-results beside state)
            :initial-value total)))

(defun print-moved (rule)
  (let ((shifted (format nil "(rest ~a ~d)"
                         (if (rule-rises rule) "<<" ">>")
                         (find-distance rule))))
    (cond ((has-twist rule "each_round") (format nil "(~a ^ ~d)" shifted (rule-extra rule)))
          ((has-twist rule "counter") (format nil "(~a ^ number)" shifted))
          (t shifted))))

(defun print-when (tested first-row second-row)
  (list (format nil "when ~a {" tested)
        (format nil "    ~a" first-row)
        (format nil "    ~a" second-row)
        "}"))

(defun print-choice (rule form moved)
  (let ((mixed (format nil "~a ~a ~d"
                       moved
                       (if (has-twist rule "adds") "+%" "^")
                       (rule-polynomial rule)))
        (mask (find-mask rule)))
    (cond ((and (string= form "equal") (not (has-twist rule "two_bits")))
           (print-when (format nil "(rest & ~d) == ~d" mask mask)
                       (format nil "true -> ~a" mixed)
                       (format nil "false -> ~a" moved)))
          ((string= form "apart")
           (print-when (format nil "(rest & ~d) != 0" mask)
                       (format nil "true -> ~a" mixed)
                       (format nil "false -> ~a" moved)))
          (t
           (print-when (format nil "rest & ~d" mask)
                       (format nil "0 -> ~a" moved)
                       (format nil "_ -> ~a" mixed))))))

(defun print-round (rule form)
  "The lines of one round, as a choice or as a mix that needs none."
  (let ((moved (print-moved rule))
        (is-plain (member (rule-twist rule) *plain-twists* :test #'string=)))
    (cond ((and is-plain (string= form "mask"))
           (list (format nil "~a ^ (~d & (0 -% (rest & 1)))" moved (rule-polynomial rule))))
          ((and is-plain (string= form "times"))
           (list (format nil "~a ^ (~d *% (rest & 1))" moved (rule-polynomial rule))))
          (t
           (print-choice rule form moved)))))

(defun print-side-steps (steps)
  (when steps
    (append (list "side = side ^ wrap(rest, u32)")
            (loop for (sign . number) in steps
                  collect (format nil "side = side ~a ~d" sign number))
            (list ""))))

(defun print-work (check)
  "The lines of a round that are no part of the check."
  (let ((beside (bit-check-beside check)))
    (append (when (has-twist (bit-check-rule check) "before")
              (list "before = rest" ""))
            (print-side-steps (beside-steps beside))
            (when (beside-stores beside)
              (list "items[number & 7] = side" "")))))

(defun print-loop-body (check)
  (let* ((rule (bit-check-rule check))
         (round-lines (print-round rule (bit-check-form check)))
         (work-lines (print-work check)))
    (if (and work-lines (beside-comes-late (bit-check-beside check)))
        (append (list (format nil "turned: ~a = ~a" (rule-type rule) (first round-lines)))
                (rest round-lines)
                (list "")
                work-lines
                (list "turned"))
        (append work-lines round-lines))))

(defun indent-filled (lines)
  "Moves lines in by four blanks and leaves empty lines empty."
  (loop for line in lines
        collect (if (string= line "") "" (format nil "    ~a" line))))

(defun enclose-lines (opening lines)
  (append (list opening) (indent-filled lines) (list "}")))

(defun print-round-loop (check)
  (let* ((rule (bit-check-rule check))
         (type (rule-type rule))
         (is-numbered (or (has-twist rule "counter") (beside-stores (bit-check-beside check))))
         (opening (format nil "for ~a in 1..~d, reduce rest: ~a = total ^ (wrap(byte, ~a) << ~d) {"
                          (if is-numbered "number" "_")
                          (bit-check-rounds check)
                          type
                          type
                          (bit-check-byte-shift check)))
         (lines (enclose-lines opening (print-loop-body check))))
    (if (has-twist rule "before")
        (append (list (format nil "var before: ~a = 0" type)
                      ""
                      (format nil "after = ~a" (first lines)))
                (rest lines)
                (list "" "after ^ before"))
        lines)))

(defun print-byte-loop (check)
  (let ((type (rule-type (bit-check-rule check)))
        (lines (print-round-loop check)))
    (when (beside-stores (bit-check-beside check))
      (setf lines (append (list "var side: u32 = 0" "") lines)))

    (enclose-lines (format nil "for byte in data, reduce total: ~a = ~d {"
                           type
                           (bit-check-first-total check))
                   lines)))

(defun print-last-mix (check)
  "The lines behind the loop over the bytes that let the work beside count."
  (let ((type (rule-type (bit-check-rule check))))
    (if (beside-stores (bit-check-beside check))
        (list "written = for item in items, reduce mixed: u32 = 0 {"
              "    mixed ^ item"
              "}"
              ""
              (format nil "whole ^ wrap(written, ~a)" type))
        (list (format nil "whole ^ wrap(side, ~a)" type)))))

(defun print-walk (check)
  (let ((lines (print-byte-loop check)))
    (if (beside-steps (bit-check-beside check))
        (append (list "" (format nil "whole = ~a" (first lines)))
                (rest lines)
                (list "")
                (print-last-mix check))
        lines)))

(defun print-head (check)
  (let ((beside (bit-check-beside check)))
    (cons (format nil "~a(data: [u8; ~d]) = ~a {"
                  (bit-check-name check)
                  *byte-count*
                  (rule-type (bit-check-rule check)))
          (cond ((beside-stores beside)
                 (list "    var items: [u32; 8] = map(0..7, (_) -> 0 as u32)"))
                ((beside-steps beside)
                 (list "    var side: u32 = 0"))))))

(defun print-bit-check (check)
  (format nil "~a~%}~%~%"
          (join-lines (append (print-head check) (indent-filled (print-walk check))))))

(defun choose-data (source)
  (loop repeat *byte-count*
        collect (choose-one-of source 0 1 128 255 (draw-below source 256))))

(defun choose-calls (source checks)
  "Pairs of a check and the bytes that it gets."
  (loop for check in checks
        append (loop repeat *calls-of-each*
                     collect (cons check (choose-data source)))))

(defun print-calls (calls)
  (cons "z: u8 = wrap(Atomic::read(zero), u8)"
        (loop for (check . data) in calls
              for index from 0
              append (print-logged-call index
                                        (bit-check-name check)
                                        (format nil "[~{z +% ~d~^, ~}]" data)))))

(defun list-wanted (calls)
  (loop for (check . data) in calls
        for index from 0
        collect (format nil "~d ~d" index (work-out-check check data))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "checks ~d" seed)))
         (proof (choose-proof source))
         (checks (loop for index below *check-count*
                       collect (choose-bit-check source (format nil "check_~d" index))))
         (calls (choose-calls source checks)))
    (make-program :text (print-whole-program (mapcar #'print-bit-check checks) (print-calls calls))
                  :wanted (list-wanted calls)
                  :proof proof)))
