;;;; What a module of a chip lists beside its docs: its devices by type, and its plain layouts.

(in-package :library-reference)

(defstruct run-of-names
  stem
  first-number
  last-number)

(defun add-name (runs name)
  "The runs, the newest first, with the name in one of them."
  (destructuring-bind (whole stem digits) (match-whole "(.*?)(\\d*)" name)
    (declare (ignore whole))

    (let ((number (and (string/= digits "") (parse-integer digits)))
          (last-run (first runs)))
      (cond ((and last-run
                  number
                  (string= (run-of-names-stem last-run) stem)
                  (eql (run-of-names-last-number last-run) (1- number)))
             (setf (run-of-names-last-number last-run) number)
             runs)
            (t
             (cons (make-run-of-names :stem stem :first-number number :last-number number)
                   runs))))))

(defun show-run (run)
  (let ((stem (run-of-names-stem run))
        (first-number (run-of-names-first-number run))
        (last-number (run-of-names-last-number run)))
    (cond ((not first-number) (format nil "`~A`" stem))
          ((= first-number last-number) (format nil "`~A~D`" stem first-number))
          (t (format nil "`~A~D` to `~A~D`" stem first-number stem last-number)))))

(defun join-runs (names)
  "Names with numbers that follow each other are shown as one run."
  (let ((runs nil))
    (dolist (name names)
      (setf runs (add-name runs name)))

    (format nil "~{~A~^, ~}" (mapcar #'show-run (reverse runs)))))

(defun list-device-lines (text)
  "A line for each type of the devices, pins, clocks and channels of a chip."
  (let ((pattern (concatenate
                  'string
                  "(?m)^    ([a-z]\\w*): ([A-Z]\\w*) (?:at|=) .*\\$ \\{\\n"
                  "(?:        .*\\n)*?        public$"))
        (kinds nil))
    (loop for (nil name kind) in (find-matches pattern text)
          do (let ((known (assoc kind kinds :test #'string=)))
               (if known
                   (setf (rest known) (append (rest known) (list name)))
                   (setf kinds (append kinds (list (list kind name)))))))

    (loop for (kind . names) in kinds
          collect (format nil "- `~A` names: ~A" kind (join-runs names)))))

(defun split-before-layouts (text)
  "The text cut in front of each line that declares a layout."
  (let ((parts nil)
        (now nil))
    (dolist (line (split-text text (string #\Newline)))
      (when (and now (find-match "\\A    type \\w+: layout" line))
        (push (format nil "~{~A~%~}" (reverse now)) parts)
        (setf now nil))

      (push line now))

    (push (format nil "~{~A~^~%~}" (reverse now)) parts)

    (nreverse parts)))

(defun list-layout-lines (text)
  "The layouts that a register of a device consists of, which have no doc of their own."
  (loop for (before code) on (split-before-layouts text)
        when (and code
                  (not (ends-with "\"\"\""
                                  (string-right-trim '(#\Space #\Tab #\Newline) before)))
                  (is-public code))
          collect (format nil "- `type ~A: layout~A`"
                          (second (find-match "\\A\\s*type (\\w+)" code))
                          (find-parts code))))
