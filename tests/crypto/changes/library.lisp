;;;; The modules of the library, the changes of each, and the groups whose programs reach it.

(require :sb-md5)
(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :builds (merge-pathnames "../runs/builds.lisp" *load-truename*))
(require :modules (merge-pathnames "modules.lisp" *load-truename*))
(require :finder (merge-pathnames "finder.lisp" *load-truename*))
(require :walk (merge-pathnames "walk.lisp" *load-truename*))

(defpackage :library
  (:use :cl :ves-base :modules :finder :walk)
  (:import-from :ves-base/patterns #:find-match #:find-matches)
  (:import-from :builds #:test-path)
  (:export #:source #:source-name #:source-path #:source-text #:planted #:planted-key
           #:planted-source #:planted-change #:library #:library-sources #:read-library
           #:find-source #:list-groups-of #:list-planted #:make-digest))

(in-package :library)

(defstruct (source (:constructor make-source (name path text)))
  "name is that of the file, and path leads to it from the folder of the library."
  name path text)

(defstruct (planted (:constructor make-planted (key source change)))
  "key stays the same while the function around the change does."
  key source change)

(defstruct library
  "distances pairs each group with a table of how many uses lie between its program and a module."
  sources signatures distances)

(defun make-digest (&rest texts)
  "One name for all the texts together."
  (let ((joined (join-texts texts (string (code-char 0)))))
    (format nil "~(~{~2,'0X~}~)" (coerce (sb-md5:md5sum-sequence (encode-text joined)) 'list))))

(defun list-sources (folder)
  (loop for path in (append (list-files folder :pattern "*.ves")
                            (loop for name in (list-files (join-path folder "parts")
                                                          :pattern "*.ves")
                                  collect (join-path "parts" name)))
        collect (make-source (base-name path ".ves") path (read-text (join-path folder path)))))

(defun gather-signatures (sources)
  (loop with signatures = (make-hash-table :test #'equal)
        for source in sources
        do (loop for (name . types) in (list-signatures (source-text source))
                 do (setf (gethash name signatures) types))
        finally (return signatures)))

;;; Groups

(defun list-uses (text)
  "The names of the modules of the library that a source uses."
  (loop for (nil name) in (find-matches "(?m)^\\s*use Crypto::(?:Parts::)?(\\w+)" text)
        collect name))

(defun list-program-uses (group)
  (loop with folder = (test-path "programs" group "src")
        for path in (list-files folder :pattern "*.ves")
        append (list-uses (read-text (join-path folder path)))))

(defun name-sources (sources)
  "A table from the name of a module in the language to its source."
  (loop with named = (make-hash-table :test #'equal)
        for source in sources
        for found = (find-match "(?m)^module Crypto::(?:Parts::)?(\\w+)" (source-text source))
        do (setf (gethash (second found) named) source)
        finally (return named)))

(defun find-distances (group named)
  (loop with distances = (make-hash-table :test #'equal)
        for step from 0
        for uses = (list-program-uses group) then (mapcan #'list-uses (mapcar #'source-text new))
        for new = (loop for use in (remove-duplicates uses :test #'string=)
                        for source = (gethash use named)
                        when (and source (not (gethash (source-name source) distances)))
                          collect source)
        while new
        do (dolist (source new)
             (setf (gethash (source-name source) distances) step))
        finally (return distances)))

(defun read-library (folder groups)
  (let* ((sources (list-sources folder))
         (named (name-sources sources)))
    (make-library :sources sources
                  :signatures (gather-signatures sources)
                  :distances (loop for group in groups
                                   collect (cons group (find-distances group named))))))

(defun find-source (library name)
  (or (find name (library-sources library) :key #'source-name :test #'string=)
      (error "the library has no module ~A" name)))

(defun list-groups-of (library source)
  "The groups whose programs reach a module, the nearest first."
  (let ((near (loop for (group . distances) in (library-distances library)
                    for distance = (gethash (source-name source) distances)
                    when distance
                      collect (cons group distance))))
    (mapcar #'car (stable-sort near #'< :key #'cdr))))

;;; Changes

(defun list-spans-of-items (text)
  "Where each item of a module starts and ends in the text."
  (loop with module = (read-module text)
        for item in (list-items module)
        collect (list (find-start module (item-first item))
                      (find-end module (item-last item)))))

(defun list-planted (library source)
  "The changes of a module, in the order of its lines."
  (loop with text = (source-text source)
        with spans = (list-spans-of-items text)
        for change in (list-changes text (library-signatures library))
        for (start end) = (find-if (lambda (span)
                                     (<= (first span) (change-start change) (1- (second span))))
                                   spans)
        for place = (format nil "~D ~D" (- (change-start change) start)
                            (- (change-end change) start))
        collect (make-planted (make-digest (source-name source) (subseq text start end) place
                                           (change-new change))
                              source change)))

(provide :library)
