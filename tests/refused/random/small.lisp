;;;; Cuts a broken project down to a small one that gets the same odd answer.

(defpackage :small-projects
  (:use :cl :ves-base :byte-texts :tokens :broken-answers)
  (:shadowing-import-from :tokens #:split-lines)
  (:export #:make-small))

(in-package :small-projects)

(defparameter *build-file* "build.ves")

(defun read-project (folder)
  (loop for name in (list-files folder :pattern "*.ves" :is-deep t)
        unless (starts-with "build/" name)
          collect (cons name (read-byte-text (join-path folder name)))))

(defun put-content (files name content)
  (loop for file in files
        collect (if (string= (car file) name) (cons name content) file)))

(defun leave-out-parts (parts start count)
  (concatenate 'vector
               (subseq parts 0 start)
               (subseq parts (min (length parts) (+ start count)))))

(defun cut-by-size (parts size is-same)
  "Leaves out each piece of so many parts without which the answer stays the same."
  (loop with start = 0
        while (< start (length parts))
        do (let ((shorter (leave-out-parts parts start size)))
             (if (funcall is-same shorter)
                 (setf parts shorter)
                 (incf start size)))
        finally (return parts)))

(defun cut-parts (parts is-same)
  (loop for size = (max 1 (floor (length parts) 2)) then (floor size 2)
        while (plusp size)
        do (setf parts (cut-by-size parts size is-same))
        finally (return parts)))

(defun cut-file (files name has-same-answer)
  "The files with the named one cut by lines and then by tokens."
  (dolist (split (list #'split-lines #'split-tokens) files)
    (let ((parts (cut-parts (funcall split (cdr (assoc name files :test #'string=)))
                            (lambda (parts)
                              (funcall has-same-answer
                                       (put-content files name (join-parts parts)))))))
      (setf files (put-content files name (join-parts parts))))))

(defun cut-files (files has-same-answer)
  "Drops whole files first where that changes nothing. The build file comes last and stays."
  (dolist (name (append (remove *build-file* (mapcar #'car files) :test #'string=)
                        (list *build-file*))
                files)
    (let ((fewer (remove name files :key #'car :test #'string=)))
      (setf files (if (and (string/= name *build-file*) (funcall has-same-answer fewer))
                      fewer
                      (cut-file files name has-same-answer))))))

(defun make-small (compiler folder)
  "Writes the small project beside the folder and gives the exit code."
  (with-work-folder (work-folder)
    (flet ((find-answer (files)
             (write-project work-folder files)
             (values (find-odd-answer compiler work-folder))))
      (let* ((files (read-project folder))
             (wanted (find-answer files))
             (small-folder (format nil "~a_small" (string-right-trim "/" folder))))
        (print-line "fails with: ~a" wanted)

        (when wanted
          (let ((small-files (cut-files files
                                        (lambda (some-files)
                                          (equal (find-answer some-files) wanted)))))
            (write-project small-folder small-files)

            (loop for (name . content) in small-files
                  do (print-line "--- ~a~%~a" name content))

            (print-line "kept in ~a" small-folder)))

        (if wanted 0 1)))))
