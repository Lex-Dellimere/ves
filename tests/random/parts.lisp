;;;; The parts of the tests of Random. Each compares a program with a judge, and fails or returns.

(defpackage :random-parts
  (:use :cl :ves-base :random-bench)
  (:export #:part #:part-name #:part-judge #:part-tests #:part-runs-everywhere #:list-parts))

(in-package :random-parts)

(defparameter *stream-bytes* (expt 2 28))

(defparameter *bytes-of-a-round* 65536)

(defparameter *faulty-generators* '("lcg" "randu" "xorshift" "weak_philox"))

(defun print-number (number)
  (format nil "~d" number))

(defun print-seed (bench)
  (print-number (bench-seed bench)))

(defun check-values (bench name target)
  "The generators print the values of their authors for the seed 0."
  (let ((seed (if (member name '("second_forms" "words_asked") :test #'string=)
                  (print-seed bench)
                  "0")))
    (run-checked (append (find-program bench name target) (list seed)))))

(defun check-stream (bench name target)
  "A second author's program has to give the same bytes."
  (let* ((rounds 4)
         (stream-words (append (list (print-seed bench)
                                     (print-number (mod (bench-seed bench) 32000)))
                               (when (string= name "philox") (list "0"))
                               (list (print-number rounds))))
         (given (run-checked (append (find-program bench (format nil "~a_stream" name) target)
                                     stream-words)))
         (wanted (run-checked (list* (find-judge bench "reference") name stream-words))))
    (unless (and (equalp given wanted)
                 (= (length wanted) (* rounds *bytes-of-a-round*)))
      (fail "~d bytes differ from the second author's ~d" (length given) (length wanted)))))

(defun check-exact (bench name target)
  (let* ((oracle (find-judge bench (format nil "~a_oracle" name)))
         (case-words (list (print-seed bench) (print-number (bench-count bench))))
         (cases (run-checked (list* oracle "cases" case-words)))
         (answers (run-checked (find-program bench (format nil "~a_exact" name) target)
                               :input cases)))
    (run-checked (list* oracle "judge" case-words) :input answers)))

(defun check-counts (bench name target)
  (destructuring-bind (program-name judge-name . words)
      (if (string= name "range")
          (list "range" "range_even" (print-seed bench))
          (list "shapes_stream" "shapes_judge" (print-seed bench) "60"))
    (run-checked (list (find-judge bench judge-name))
                 :input (run-checked (append (find-program bench program-name target) words)))))

(defun ends-in-many (name)
  (ends-with "_many" name))

(defun find-stream (bench name target)
  "The words of the program that gives the bytes for the statistics."
  (let ((rounds (print-number (floor *stream-bytes* *bytes-of-a-round*)))
        (seed (print-seed bench)))
    (cond
      ((member name *faulty-generators* :test #'string=)
       (list (find-judge bench "bad_generators") name))
      ((ends-in-many name) (list (find-judge bench "reference") name seed rounds))
      (t (append (find-program bench (format nil "~a_stream" name) target)
                 (if (string= name "philox") (list seed "0" "0") (list seed "0"))
                 (list rounds))))))

(defun send-stream (stream-words judge)
  "Sends what a program gives to the judge as it comes. Some of the programs never end, so this
leaves them when the judge has all bytes that it reads."
  (let ((left-bytes *stream-bytes*))
    (block sending
      (run-program stream-words
                   :take-piece (lambda (piece)
                                 (send-input judge piece)
                                 (decf left-bytes (length piece))

                                 (unless (plusp left-bytes)
                                   (return-from sending)))))))

(defun judge-stream (bench stream-words)
  (with-program (judge (list (find-judge bench "statistics") (print-number *stream-bytes*)))
    (send-stream stream-words judge)
    (finish-program judge)))

(defun check-statistics (bench name target)
  "One stream and many side by side have to pass, a generator with a known fault has to fail."
  (let ((outcome (judge-stream bench (find-stream bench name target)))
        (wanted-code (if (member name *faulty-generators* :test #'string=) 1 0)))
    (unless (eql (outcome-code outcome) wanted-code)
      (fail "statistics ends with ~a: ~a"
            (outcome-code outcome)
            (cut-text (outcome-output outcome) 300)))))

(defun check-short-read (bench program mode call is-whole)
  "The kernel gives fewer bytes, is interrupted, or fails at one call. About 156 of 40,000 random
bytes are 0, and 1 of the last 256. A byte that is left out stays 0."
  (let ((said (decode-text (run-checked (append (list (find-judge bench "short_reads")
                                                      (print-number mode)
                                                      (print-number call))
                                                program)
                                        :wanted-code nil))))
    (destructuring-bind (&optional (first-word "") (zeros "0") (last-zeros "0") &rest others)
        (split-words said)
      (let ((is-filled (and (< 56 (parse-integer zeros) 256)
                            (< (parse-integer last-zeros) 14))))
        (unless (and (string= first-word (if is-whole "true" "false"))
                     (equal others '("true" "true" "true"))
                     (eq is-whole is-filled))
          (fail "mode ~d at ~d gives ~s" mode call (cut-text said 60)))))))

(defun check-source (bench name target)
  (declare (ignore name))

  (let ((program (find-program bench "source_whole" target)))
    (loop for (mode call is-whole) in '((1 0 t) (2 0 t) (3 1 nil) (3 100 nil))
          do (check-short-read bench program mode call is-whole))))

(defun check-noise (program)
  "Two runs of a program that takes its key from the noise of the kernel."
  (let ((first-run (split-words (decode-text (run-checked program))))
        (second-run (split-words (decode-text (run-checked program)))))
    (unless (and (= (length first-run) (length second-run) 80)
                 (not (equal first-run second-run)))
      (fail "two runs give ~{~a~^ ~} and ~{~a~^ ~}"
            (subseq first-run 0 (min 4 (length first-run)))
            (subseq second-run 0 (min 4 (length second-run)))))))

(defun check-keys (bench name target)
  (let ((program (find-program bench name target)))
    (if (string= name "keys_from_noise")
        (check-noise program)
        ;; A reactor owns its generator until the process ends, so the newest key stays till then.
        (run-checked (append (list (find-judge bench "keys_oracle"))
                             program
                             (when (string= name "keys_reactor") (list "kept")))))))

(defun check-fact (bench name target)
  "A judge that checks by itself. The table of logarithms has to stand in the library as it is."
  (declare (ignore target))

  (let ((said (decode-text (run-checked (list (find-judge bench name)))))
        (library (project-path "stdlib" "random" "kernel" "logarithm.ves")))
    (when (and (string= name "tables") (not (contains said (read-text library))))
      (fail "the table in kernel/logarithm.ves differs from the one of MPFR"))))

(defun check-refused (bench name target)
  "The name starts with the code that has to come."
  (multiple-value-bind (program messages)
      (build-source bench (format nil "refused/~a.ves" name) target "Errors")
    (let ((first-error (find "error" (read-messages messages) :key #'message-kind :test #'string=)))
      (unless (and (null program)
                   first-error
                   (string= (message-code first-error) (cut-text name 5)))
        (fail "gives ~a" (if first-error (message-code first-error) "no error"))))))

(defun list-refused-names ()
  (mapcar (lambda (name) (base-name name ".ves"))
          (list-files (join-path (this-folder) "refused") :pattern "*.ves")))

(defstruct part
  "A part with the names of its tests. Without runs-everywhere it stays on the host."
  name
  judge
  tests
  runs-everywhere)

(defun list-parts ()
  (list (make-part :name "values" :judge #'check-values :runs-everywhere t
                   :tests '("philox" "carry" "xoshiro" "fills" "second_forms" "words_asked"))
        (make-part :name "streams" :judge #'check-stream :runs-everywhere t
                   :tests '("philox" "carry" "xoshiro"))
        (make-part :name "exact" :judge #'check-exact :runs-everywhere t
                   :tests '("range" "real" "exponential" "normal" "supply"))
        (make-part :name "counts" :judge #'check-counts :tests '("range" "shapes"))
        (make-part :name "statistics" :judge #'check-statistics
                   :tests (append '("philox" "carry" "xoshiro" "philox_many" "carry_many"
                                    "xoshiro_many")
                                  *faulty-generators*))
        (make-part :name "source" :judge #'check-source :tests '("source"))
        (make-part :name "keys" :judge #'check-keys
                   :tests '("keys_chain" "keys_moved" "keys_moved_twice" "keys_reactor"
                            "keys_closed" "keys_from_noise"))
        (make-part :name "facts" :judge #'check-fact
                   :tests '("carry_period" "xoshiro_facts" "tables"))
        (make-part :name "refused" :judge #'check-refused :tests (list-refused-names))))
