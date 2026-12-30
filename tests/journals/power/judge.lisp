;;;; What each journal may hold after a start, and how the doubtful bits of one read.

(in-package :journal-power)

(defconstant +recover+ 1)
(defconstant +commit+ 2)
(defconstant +prepare+ 3)
(defconstant +condition+ 4)
(defconstant +store+ 5)

(defconstant +kept+ 0)
(defconstant +failed+ 2)

(defconstant +never+ 0)
(defconstant +current+ 1)
(defconstant +older+ 4)
(defconstant +lost+ 5)

;; Lost beside defaults and Older beside a value are alarms with no cause, which this counts.
(defvar *alarms* '())

(defstruct judging
  "What may be held, as a sorted list of values for each journal, and how strict to be."
  holds
  strict
  fails
  settles)

(defun make-set (values)
  (sort (remove-duplicates values) #'<))

(defun add-to-set (value set)
  (make-set (cons value set)))

(defun list-looks (journals)
  "The commands that only look: recover and condition for each journal."
  (append (loop for owner below journals
                collect (list (logior +recover+ (ash owner 4)) 0))
          (loop for owner below journals
                collect (list (logior +condition+ (ash owner 4)) 0))))

(defun count-alarm (result)
  (let ((counted (assoc result *alarms*)))
    (if counted
        (incf (rest counted))
        (setf *alarms* (append *alarms* (list (cons result 1)))))))

(defun judge-recover (judging owner result)
  (let ((known (aref (judging-holds judging) owner)))
    (unless (member result known)
      (fail-wrong "recover of journal ~D gives ~D, wanted [~{~D~^, ~}]" owner result known))

    (when (judging-settles judging)
      (setf (aref (judging-holds judging) owner) (list result)))))

(defun judge-commit (judging kind owner value result)
  (let ((holds (judging-holds judging)))
    (cond ((= result +kept+)
           (setf (aref holds owner) (list value)))
          ((or (= result +failed+) (= kind +store+))
           (when (= result +failed+)
             (setf (aref holds owner) (add-to-set value (aref holds owner))))

           (unless (judging-fails judging)
             (fail-wrong "commit of ~D to journal ~D gives ~D" value owner result))))))

(defun find-wanted-condition (judging owner)
  (let ((strict (judging-strict judging))
        (known (aref (judging-holds judging) owner)))
    (cond ((functionp strict) (funcall strict owner (first known)))
          ((equal known '(0)) +never+)
          (t +current+))))

(defun judge-condition (judging owner result)
  (let ((known (aref (judging-holds judging) owner)))
    (when (and (judging-strict judging) (= (length known) 1))
      (let ((wanted (find-wanted-condition judging owner)))
        (cond ((and (member result (list +older+ +lost+))
                    (eq (= result +lost+) (equal known '(0))))
               (count-alarm result))
              ((/= result wanted)
               (fail-wrong "condition of journal ~D is ~(0x~X~), wanted ~(0x~X~)"
                           owner result wanted)))))))

(defun judge-result (judging what value result)
  (let ((kind (logand what 15))
        (owner (ash what -4)))
    (cond ((= kind +recover+)
           (judge-recover judging owner result))
          ((member kind (list +commit+ +store+))
           (judge-commit judging kind owner value result))
          ((and (= kind +prepare+) (plusp result) (not (judging-fails judging)))
           (fail-wrong "prepare finds the flash worn"))
          ((= kind +condition+)
           (judge-condition judging owner result)))))

(defun note-unanswered (judging what value cut)
  (unless cut
    (fail-wrong "a command gave no answer"))

  (when (member (logand what 15) (list +commit+ +store+))
    (let ((owner (ash what -4)))
      (setf (aref (judging-holds judging) owner)
            (add-to-set value (aref (judging-holds judging) owner))))))

(defun judge (commands events known cut &key told (strict t) fails (settles t))
  "What each journal may hold after a start, or a wrong when a result can't be right."
  (let ((results (coerce (list-results events told) 'vector))
        (judging (make-judging :holds (coerce known 'vector)
                               :strict strict
                               :fails fails
                               :settles settles)))
    (loop for (what value) in commands
          for index from 0
          do (cond ((< index (length results))
                    (judge-result judging what value (aref results index)))
                   (t
                    (note-unanswered judging what value cut)
                    (loop-finish))))

    (coerce (judging-holds judging) 'list)))

(defun draw-turns (chance)
  "The kinds of reading that a start may meet."
  (let* ((forward (list +zeros+ +ones+ (draw-range chance 1 200)))
         (backward (list +ones+ +zeros+ (draw-range chance 1 200)))
         (first-pattern (draw-range chance 2 7))
         (later-pattern (draw-range chance 2 7))
         (patterns (list first-pattern later-pattern (draw-range chance 1 300)))
         (high-pattern (draw-range chance 4 7))
         (to-zeros (list high-pattern +zeros+ (draw-range chance 1 300))))
    (list *calm*
          forward
          backward
          (list +zeros+ +zeros+ +forever+)
          (list +ones+ +ones+ +forever+)
          patterns
          to-zeros)))

(defun draw-noises (chance state count)
  "How the doubtful bits of a start read."
  (if (is-all (state-doubt state) 0)
      (list *calm*)
      (let ((kinds (draw-turns chance)))
        (choose-some chance kinds (min count (length kinds))))))

(defun draw-noise (chance state)
  (first (draw-noises chance state 1)))

(defun hash-fraction (number)
  "The hash that Python gives a fraction, which seeds its random numbers."
  (multiple-value-bind (mantissa exponent) (integer-decode-float number)
    (mod (ash mantissa (mod exponent 61)) (1- (expt 2 61)))))

(defun draw-child (chance)
  "A source of its own, seeded with a number drawn from this one."
  (make-chance (hash-fraction (draw-fraction chance))))
