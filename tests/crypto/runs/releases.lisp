;;;; Reads in a module whether each release function overwrites every secret of its type.

(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :releases
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:list-owned-types #:list-complaints))

(in-package :releases)

(defparameter *type*
  (concatenate 'string
               "\\n    type (\\w+)(?:<[^\\n]*?>)?: record \\{\\n((?:        [^\\n]*\\n)+)"
               "    \\} \\$ \\{\\n((?:        [^\\n]*\\n)+)")
  "The name, the fields and the claims of a record.")

(defparameter *zeros*
  (let ((many "map\\(0\\.\\.[^,]*, \\(_\\) -> "))
    (format nil "(?:0|~A(?:0|~A0\\))\\))" many many))
  "A zero, a list of zeros or a list of such lists.")

(defstruct owned
  "A type with a release function, and the source that holds both."
  module name source fields release)

(defun list-owned-types (source)
  (let ((module (second (find-match "(?m)^module (?:\\w+::)*(\\w+)" source))))
    (loop for (nil name fields claims) in (find-matches *type* source)
          for release = (second (find-match "release (\\w+)" claims))
          when release
            collect (make-owned :module module :name name :source source :fields fields
                                :release release))))

(defun find-body (source name)
  "The lines of a function joined into one, or nil if it does nothing or is missing."
  (let* ((start (format nil "\\n    ~A\\([^\\n]*\\) = \\w[^\\n]*\\{\\n" name))
         (found (find-match (format nil "(?s)~A(.*?)\\n    \\}" start) source)))
    (when (and found (string/= (second found) ""))
      (replace-text (second found) (string #\Newline) " "))))

(defun find-owner (module kind owned-types)
  "The type with a release function that a field has, or nil."
  (let* ((parts (split-text (string-trim " " (replace-matches "<.*" kind "")) "::"))
         (owner (if (rest parts)
                    parts
                    (cons module parts))))
    (find-if (lambda (owned)
               (equal owner (list (owned-module owned) (owned-name owned))))
             owned-types)))

(defun is-handed-on (label body)
  (find-match (format nil "\\w+\\((?:\\w+\\.)?~A\\)" label) body))

(defun is-overwritten (label body)
  (or (find-match (format nil "\\.~A(?:\\[index\\])? = ~A" label *zeros*) body)
      (find-match "\\bclear\\(" body)))

(defun check-field (module line body owned-types)
  "A complaint about the field in a line, or nil."
  (destructuring-bind (&optional whole label kind) (match-whole "\\s*(\\w+): (.+)" line)
    (cond ((null whole) nil)
          ((find-owner module kind owned-types)
           (unless (is-handed-on label body)
             (format nil "~A is not handed to its release function" label)))
          ((starts-with "secret " kind)
           (unless (is-overwritten label body)
             (format nil "~A is not overwritten" label))))))

(defun check-owned (owned owned-types)
  (let ((body (find-body (owned-source owned) (owned-release owned))))
    (if body
        (loop for line in (split-lines (owned-fields owned))
              for complaint = (check-field (owned-module owned) line body owned-types)
              when complaint
                collect complaint)
        (list (format nil "no body of ~A was found" (owned-release owned))))))

(defun list-complaints (types owned-types)
  "A line for each secret that a release function of the types leaves. A field may have any of the
owned types."
  (loop for owned in types
        append (loop for complaint in (check-owned owned owned-types)
                     collect (format nil "~A::~A: ~A" (owned-module owned) (owned-name owned)
                                     complaint))))

(provide :releases)
