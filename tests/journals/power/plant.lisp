;;;; Plants one mistake at a time in the library of journals or a driver, for run.lisp to find.

;; plant.lisp [part of a name]
;; VES_FOLDER names the folder of Ves, and JOBS says how many run at a time.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(defpackage :journal-plants
  (:use :cl :ves-base))

(in-package :journal-plants)

(defparameter *home* (this-folder))

(ves-loader:load-parts "plant/mistakes")

(defparameter *library-checks*
  '("one" "several" "versions" "later_generations" "rollback" "guests" "exchange" "storm"
    "worn_storm" "turning_bits" "weak_supply" "failures"))

(defun find-ves-folder ()
  (environment-text "VES_FOLDER" (folder-of (folder-of (folder-of *home*)))))

(defun copy-tree-of-ves (root folder)
  (dolist (part '("core" "stdlib" "targets" "chips"))
    (copy-folder (join-path root part) (join-path folder part)))

  (sb-posix:symlink (join-path root "boards") (join-path folder "boards"))
  (copy-file (join-path root "build/ves") (join-path folder "build/ves")))

(defun list-run-words (mistake)
  "The words for run.lisp that ask for the checks which have to see the mistake."
  (append (list "sbcl" "--script" (join-path *home* "run.lisp") "--quick" "--first")
          (if (string= (mistake-file mistake) *driver*)
              '("driver" "--every" "41")
              (append *library-checks* '("--every" "3")))))

(defun run-flash-model (mistake folder)
  "Both outputs of the run, as one text."
  (let ((made (run-program (list-run-words mistake)
                           :environment (list (cons "VES_FOLDER" folder)))))
    (format nil "~A~A" (outcome-output made) (outcome-errors made))))

(defun keep-end (text most)
  (subseq text (max 0 (- (length text) most))))

(defun judge-run (name printed)
  (let ((found (find-if (lambda (line) (starts-with "WRONG" line))
                        (split-lines printed))))
    (cond ((contains "does not build" printed)
           (format nil "FAIL ~A: does not build: ~A" name (keep-end printed 300)))
          ((null found)
           (format nil "FAIL ~A: nothing is wrong ~A" name (keep-end printed 200)))
          (t
           (format nil "found ~A: ~A" name (cut-text found 150))))))

(defun try-in-folder (mistake folder)
  (let* ((path (join-path folder (mistake-file mistake)))
         (text (read-text path))
         (count (count-places (mistake-old mistake) text)))
    (if (/= count 1)
        (format nil "FAIL ~A: its text stands ~D times in ~A"
                (mistake-name mistake) count (mistake-file mistake))
        (progn
          (write-text path (replace-once text (mistake-old mistake) (mistake-new mistake)))
          (judge-run (mistake-name mistake) (run-flash-model mistake folder))))))

(defun try-mistake (mistake)
  "The line that says whether the mistake is found."
  (let ((root (find-ves-folder)))
    (with-work-folder (folder :parent (join-path root "build/test_runs"))
      (copy-tree-of-ves root folder)
      (try-in-folder mistake folder))))

(defun print-verdict (lock line)
  (sb-thread:with-mutex (lock)
    (print-line "~A" line)
    (finish-output))

  line)

(defun main (&key words)
  (let* ((filter (if words
                     (first words)
                     ""))
         (wanted (remove-if-not (lambda (mistake) (contains filter (mistake-name mistake)))
                                (list-mistakes)))
         (lock (sb-thread:make-mutex))
         (lines (run-jobs (lambda (mistake) (print-verdict lock (try-mistake mistake)))
                          wanted))
         (found (count-if (lambda (line) (starts-with "found" line)) lines)))
    (print-line "~D of ~D planted mistakes are found" found (length lines))

    (if (and lines (= found (length lines))) 0 1)))

(run-driver #'main
            :about "Plants mistakes in the journals, and asks the flash model to find each."
            :words "[part of a name]")
