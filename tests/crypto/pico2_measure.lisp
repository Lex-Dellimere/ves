;;;; Runs examples/crypto/pico2_measure on the simulated Pico 2 in small, and tries its judge.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :board-runs (merge-pathnames "measuring/board_runs.lisp" *load-truename*))
(require :made-logs (merge-pathnames "measuring/made_logs.lisp" *load-truename*))

(let ((judge "../../examples/crypto/pico2_measure/judge/"))
  (require :board-log (merge-pathnames (format nil "~Aboard_log.lisp" judge) *load-truename*))
  (require :verdict (merge-pathnames (format nil "~Averdict.lisp" judge) *load-truename*)))

(defpackage :pico2-measure
  (:use :cl :board-runs :made-logs :board-log :verdict)
  (:import-from :ves-base #:run-driver #:run-jobs #:print-line #:replace-text))

(in-package :pico2-measure)

(defconstant +noise-words+ 1188
  "Six streams of 30 groups with 6 words, and 36 words after each of 3 starts.")

(defconstant +group-bits+ 192)
(defconstant +reading-cycles+ 2000 "How much longer than the unit a group may take.")

(defun judge-quietly (log)
  "The verdicts, and what the judge has printed."
  (let* ((verdicts '())
         (printed (with-output-to-string (*standard-output*)
                    (setf verdicts (judge-log log)))))
    (values verdicts printed)))

;;; The board

(defun list-time-answers (log)
  "Pairs of a claim about the times and whether it holds."
  (let ((timings (board-log-timings log)))
    (flet ((holds-for-all (test)
             (every (lambda (timing)
                      (funcall test (timing-same timing) (timing-fresh timing)))
                    timings)))
      (list (cons "the clock is 150 MHz"
                  (eql (find-number "clock" (board-log-facts log)) 150000000))
            (cons "the hash unit gives the digest of the software"
                  (board-log-has-agreed log))
            (cons "six functions, 2 runs with each kind of key"
                  (and (= (length timings) 6)
                       (holds-for-all (lambda (same fresh)
                                        (= (find-number "runs" same)
                                           (find-number "runs" fresh)
                                           2)))))
            (cons "the same key takes the same cycles"
                  (holds-for-all (lambda (same fresh)
                                   (declare (ignore fresh))

                                   (= (find-number "smallest" same)
                                      (find-number "largest" same)))))
            (cons "a fresh key takes as many"
                  (holds-for-all (lambda (same fresh)
                                   (= (find-number "smallest" same)
                                      (find-number "largest" fresh)))))))))

(defun is-whole (sample)
  (eql (find-number "whole" (sample-facts sample)) 1))

(defun takes-its-time (sample)
  "Whether a group takes as long as the unit needs for it."
  (let ((least (find-number "least" (sample-facts sample)))
        (needed (* +group-bits+ (find-number "distance" (sample-facts sample)))))
    (<= needed least (+ needed +reading-cycles+ -1))))

(defun has-kind (kind)
  (lambda (sample)
    (string= (sample-kind sample) kind)))

(defun is-kept-in-place (samples given)
  "Whether the board has sent the words of the unit in their order."
  (let ((kept (loop for sample in samples
                    append (coerce (sample-words sample) 'list))))
    (and (= (length kept) +noise-words+)
         (equal kept (subseq given 0 (min (length kept) (length given)))))))

(defun list-noise-answers (log given)
  (let* ((samples (board-log-samples log))
         (streams (remove-if-not (has-kind "stream") samples))
         (checked (find-if (has-kind "checked") samples)))
    (list (cons "the program comes to its end" (board-log-has-ended log))
          (cons "six streams, whole" (and (= (length streams) 6) (every #'is-whole streams)))
          (cons "every bit arrives in its place"
                (is-kept-in-place (remove-if (has-kind "checked") samples) given))
          (cons "a group takes as long as the unit needs" (every #'takes-its-time streams))
          (cons "8 reads with the checks on"
                (and checked
                     (= (length (sample-words checked)) 8)
                     (eql (find-number "late" (sample-facts checked)) 0))))))

(defun print-answer (resets answer)
  "Gives whether the claim holds."
  (destructuring-bind (claim . holds) answer
    (print-line "board: ~58A ~:[NO~;yes~]"
                (format nil "~A, reset ~(~A~)" claim (substitute #\Space #\- (string resets)))
                holds)

    holds))

(defun print-judgement (log)
  (let ((printed (nth-value 1 (judge-quietly log))))
    (print-line "    ~A" (replace-text printed (string #\Newline) (format nil "~%    ")))))

(defun check-board (resets)
  "All functions run with one kind of reset only, since they take most of the time."
  (let* ((has-all-works (eq resets :keeps))
         (run (run-example resets has-all-works))
         (log (read-board-log (board-run-lines run)))
         (answers (append (when has-all-works
                            (list-time-answers log))
                          (list-noise-answers log (board-run-given run)))))
    (when has-all-works
      (print-judgement log))

    (every #'identity (loop for answer in answers
                            collect (print-answer resets answer)))))

;;; The judge

(defun check-made-log (made)
  (multiple-value-bind (verdicts printed) (judge-quietly (read-board-log (made-log-lines made)))
    (let ((is-good (equal verdicts (made-log-wanted made))))
      (print-line "judge: ~34A ~:[WRONG~%~A~;as wanted~]" (made-log-title made) is-good printed)

      is-good)))

(defun main ()
  (let ((boards (run-jobs #'check-board '(:keeps :clears :clears-late)))
        (judged (run-jobs #'check-made-log (list-made-logs))))
    (if (every #'identity (append boards judged))
        0
        1)))

(run-driver #'main
            :about "Runs the measuring program on a simulated Pico 2 and tries its judge.")
