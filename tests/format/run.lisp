;;;; Runs every test of ves fmt: run.lisp [--compiler PATH] [--source FOLDER] [--seed N]

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :run-format
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :run-format)

(defparameter *here* (this-folder))

(ves-loader:load-parts "documents" "source" "tokens" "rewrite" "scramble" "driver" "checks"
                       "builds")

(defstruct settings
  "What the run works on."
  compiler
  source
  work
  seed
  rounds)

(defun list-sources (source)
  (loop for top in *tops*
        for folder = (join-path source top)
        when (is-folder folder)
          append (loop for path in (list-files folder :pattern "*.ves" :is-deep t)
                       collect (cons (format nil "~A/~A" top path)
                                     (read-text (join-path folder path))))))

(defun list-documented ()
  (loop for example in (list-examples)
        for name = (replace-text (example-name example) ":" "_")
        append (loop for (path . text) in (example-files example)
                     collect (cons (format nil "blocks/~A/~A" name path)
                                   (format nil "~A~%" text)))))

(defun list-written-cases ()
  (let ((folder (join-path *here* "cases")))
    (loop for path in (list-files folder)
          collect (cons (format nil "cases/~A" path) (read-text (join-path folder path))))))

(defun gather-texts (source)
  "Every text to format, each under its name. A later text takes the place of an earlier one."
  (let ((all (append (list-sources source) (list-documented) (list-written-cases)))
        (table (make-hash-table :test 'equal))
        (names nil))
    (loop for (name . text) in all
          do (unless (nth-value 1 (gethash name table))
               (push name names))

             (setf (gethash name table) text))

    (loop for name in (reverse names)
          collect (cons name (gethash name table)))))

(defun list-formatted (texts table)
  "The texts that the table holds something for, with what it holds."
  (loop for (name) in texts
        for formatted = (gethash name table)
        when (and formatted (string/= formatted ""))
          collect (cons name formatted)))

(defun check-written (settings runner texts formatted)
  "The checks that hold for pages of 100 columns only."
  (let ((compiler (settings-compiler settings))
        (source (settings-source settings))
        (work (settings-work settings)))
    (every #'identity
           (list (compare-texts work "the written cases" (list-expected formatted)
                                (make-text-table formatted))
                 (check-narrowing runner work texts)
                 (check-lines formatted)
                 (measure-speed runner texts)
                 (check-running compiler runner work)
                 (check-compiler compiler source work formatted)
                 (check-blocks compiler work texts (make-text-table formatted))))))

(defun check-again (runner work formatted trees)
  "Formatting the formatted texts changes neither them nor their trees."
  (multiple-value-bind (twice trees-after) (run-formatter runner "t" formatted "twice")
    (every #'identity
           (list (compare-texts work "formatting twice gives the text of once" formatted twice)
                 (compare-texts work
                                "the same tree"
                                (loop for (name) in formatted
                                      collect (cons name (gethash name trees)))
                                trees-after)))))

(defun check-thrown-away (settings runner texts formatted seed)
  (let ((mixed (loop for (name) in formatted
                     for text = (cdr (assoc name texts :test #'string=))
                     collect (cons name (scramble-text text seed)))))
    (compare-texts (settings-work settings)
                   (format nil "the layout thrown away, seed ~D" seed)
                   formatted
                   (run-formatter runner "f" mixed "mixed"))))

(defun run-width (settings width)
  (print-line "pages of ~D columns" width)

  (let* ((work (settings-work settings))
         (program (build-driver (settings-compiler settings)
                                (settings-source settings)
                                (join-path work "driver")
                                width))
         (runner (make-runner :program program :folder work))
         (texts (gather-texts (settings-source settings))))
    (multiple-value-bind (once trees) (run-formatter runner "t" texts "once")
      (let ((formatted (list-formatted texts once))
            (outcomes nil))
        (print-line "~D files, ~D of them do not parse and stay as they are"
                    (length texts) (- (length texts) (length formatted)))

        (when (= width 100)
          (push (check-written settings runner texts formatted) outcomes))

        (push (check-again runner work formatted trees) outcomes)
        (push (compare-words texts formatted) outcomes)

        (dotimes (number (settings-rounds settings))
          (push (check-thrown-away settings runner texts formatted
                                   (+ (settings-seed settings) number))
                outcomes))

        (every #'identity outcomes)))))

(defun main (&key compiler source work seed rounds)
  (let* ((settings (make-settings
                    :compiler (real-path (or compiler (project-path "seed/ves")))
                    :source (or source (project-path ""))
                    :work (or work (project-path "build/format_tests"))
                    :seed seed
                    :rounds rounds))
         (outcomes (mapcar (lambda (width) (run-width settings width))
                           '(100 60 40)))
         (is-good (every #'identity outcomes)))
    (print-line (if is-good "all good" "NOT GOOD"))

    (if is-good 0 1)))

(run-driver #'main
            :about "Runs every test of ves fmt."
            :options '(("--compiler PATH" :text nil "the compiler, else seed/ves")
                       ("--source FOLDER" :text nil "the sources, else the repository")
                       ("--work FOLDER" :text nil "the work folder, else build/format_tests")
                       ("--seed N" :whole 1 "the first seed of the layouts")
                       ("--rounds N" :whole 3 "how many layouts")))
