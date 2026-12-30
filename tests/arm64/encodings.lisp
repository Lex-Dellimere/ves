;;;; Compares every encoder of ves/arm64 with what aarch64-linux-gnu-as writes.

;; encodings.lisp SOURCE_FOLDER SCRATCH_FOLDER, with the compiler in the variable VES.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")

(defpackage :arm64-encodings
  (:use :cl :ves-base :ves-base/patterns))

(in-package :arm64-encodings)

(ves-loader:load-parts "case_list" "integer_cases" "memory_cases" "other_cases" "lane_tables"
                       "lane_cases" "encoder_project")

(defun list-all-cases ()
  (let ((chance (make-chance 7))
        (*cases* nil))
    (add-integer-cases chance)
    (add-field-cases)
    (add-memory-cases)
    (add-jump-cases)
    (add-atomic-cases)
    (add-lane-cases)

    (reverse *cases*)))

;; Names that only the sources call, so no case names them.
(defparameter *private-names*
  '("access_code" "width_of" "size_field" "whole_lanes" "lane_field" "fixed_lanes"))

(defun find-names (pattern source name)
  (mapcar #'second (find-matches pattern (read-text (join-path source name)))))

(defun list-used-names (source)
  "The encoders and codes of the sources."
  (let ((functions "(?m)^    ([a-z_0-9]+)\\(")
        (choices "(?m)^        ([A-Z][A-Za-z]+) = 0x"))
    (remove-duplicates
     (append (find-names functions source "encoder.ves")
             (find-names choices source "encoder.ves")
             (find-names "(?m)^    ([a-z_0-9]+)[(:]" source "lane_codes.ves")
             (find-names choices source "lane_codes.ves"))
     :test #'string=)))

(defun list-missing-names (source cases)
  (let* ((together (format nil "~{~A~%~}" (mapcar #'encoding-value cases)))
         (missing (remove-if (lambda (name)
                               (or (member name *private-names* :test #'string=)
                                   (find-match (format nil "\\b~A\\b" name) together)))
                             (list-used-names source))))
    (sort missing #'string<)))

(defun print-wrong (wrong)
  (loop for (one got wanted) in wrong
        repeat 20
        do (format t "~A: ~(~8,'0X~), wanted ~(~8,'0X~)  ~A~%"
                   (encoding-text one) got wanted (encoding-value one))))

(defun list-wrong (cases printed wanted)
  (loop for one in cases
        for got in printed
        for want in wanted
        unless (= (parse-integer got) want)
          collect (list one (parse-integer got) want)))

(defun compare-cases (source scratch cases)
  "Returns the exit code."
  (let* ((printed (run-encoders source scratch cases))
         (wanted (and (listp printed) (assemble-texts scratch cases))))
    (unless wanted
      (return-from compare-cases 1))

    (let ((wrong (list-wrong cases printed wanted))
          (count (length cases)))
      (print-wrong wrong)

      (cond ((or (/= (length printed) count) (/= (length wanted) count))
             (format *error-output* "~D cases, ~D printed, ~D assembled~%"
                     count (length printed) (length wanted))
             1)
            (t
             (format t "~D of ~D instructions are right. Not used by a case: ~
                        ~:[none~;~:*~{~A~^, ~}~]~%"
                     (- count (length wrong)) count (list-missing-names source cases))
             (if (and (plusp count) (null wrong)) 0 1))))))

(defun make-absolute (path)
  (if (starts-with "/" path)
      path
      (join-path (sb-posix:getcwd) path)))

(defun main (&key words)
  (destructuring-bind (source scratch) words
    (compare-cases (make-absolute source) (make-absolute scratch) (list-all-cases))))

(run-driver #'main
            :about "Compares every encoder of ves/arm64 with GNU as."
            :words "SOURCE_FOLDER SCRATCH_FOLDER")
