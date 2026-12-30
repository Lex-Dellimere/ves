;;;; The ways to break a program. Its texts hold one character for each byte.

(defpackage :breaking
  (:use :cl :ves-base/seeded-random :more-random :tokens :broken-words)
  (:import-from :ves-base/texts #:replace-text)
  (:export #:break-files #:read-content))

(in-package :breaking)

(defparameter *main-file* "src/main.ves")

(defparameter *build-file* "build.ves")

(defun read-content (files name)
  "The text of a file, or nothing in it when the project has no such file."
  (or (cdr (assoc name files :test #'string=)) ""))

(defun write-content (files name content)
  "The files with a new text for one of them, which comes last when it was not there."
  (if (assoc name files :test #'string=)
      (loop for file in files
            collect (if (string= (car file) name) (cons name content) file))
      (append files (list (cons name content)))))

(defun list-places (parts test)
  (loop for part across parts
        for place from 0
        when (funcall test part)
          collect place))

(defun choose-place (source parts test)
  "The place of a part that passes the test, or nothing."
  (let ((places (list-places parts test)))
    (when places
      (choose source places))))

(defun is-solid (part)
  (not (is-blank part)))

(defun choose-solid-place (source parts)
  (choose source (or (list-places parts #'is-solid) '(0))))

(defun insert-parts (parts place new-parts)
  (concatenate 'vector (subseq parts 0 place) new-parts (subseq parts place)))

(defun remove-parts (parts start count)
  (concatenate 'vector
               (subseq parts 0 start)
               (subseq parts (min (length parts) (+ start count)))))

(defun take-parts (parts start count)
  (subseq parts start (min (length parts) (+ start count))))

(defun repeat-text (text count)
  (let ((repeated (make-string (* count (length text)))))
    (loop for i below count
          do (replace repeated text :start1 (* i (length text))))

    repeated))

(defun cut-end (source content)
  (subseq content 0 (draw-below source (1+ (length content)))))

(defun cut-start (source content)
  (subseq content (draw-below source (1+ (length content)))))

(defun flip-byte (source content)
  (if (string= content "")
      content
      (let ((changed (replace (make-string (length content)) content))
            (place (draw-below source (length content))))
        (setf (char changed place) (code-char (draw-below source 256)))

        changed)))

(defun add-bytes (source content)
  (let* ((place (draw-below source (1+ (length content))))
         (more (loop repeat (choose-one-of source 1 3 40)
                     collect (code-char (draw-below source 256)))))
    (concatenate 'string (subseq content 0 place) more (subseq content place))))

(defun drop-token (source parts)
  (remove-parts parts (choose-solid-place source parts) 1))

(defun double-token (source parts)
  (let ((place (choose-solid-place source parts)))
    (insert-parts parts place (list (aref parts place)))))

(defun swap-parts (parts one two)
  (rotatef (aref parts one) (aref parts two))

  parts)

(defun swap-tokens (source parts)
  (let* ((one (choose-solid-place source parts))
         (two (choose-solid-place source parts)))
    (swap-parts parts one two)))

(defun put-part (parts place part)
  (setf (aref parts place) part)

  parts)

(defun copy-other-token (source parts)
  (let* ((place (choose-solid-place source parts))
         (other (choose-solid-place source parts)))
    (put-part parts place (aref parts other))))

(defun put-new-word (source parts)
  "The word is drawn before its place."
  (let* ((word (choose source *words-and-marks*))
         (place (choose-solid-place source parts)))
    (put-part parts place (format nil " ~a " word))))

(defun is-type-name (part)
  (and (is-word part)
       (or (member part *types* :test #'string=)
           (char<= #\A (char part 0) #\Z))))

(defun is-mark (part)
  (member part *marks* :test #'string=))

(defun replace-one (source parts test choices)
  "Puts one of the choices in the place of a part that passes the test."
  (let ((places (list-places parts test)))
    (if places
        (let ((choice (choose source choices)))
          (put-part parts (choose source places) choice))
        parts)))

(defun put-new-type (source parts)
  (replace-one source parts #'is-type-name *types*))

(defun put-new-number (source parts)
  (replace-one source parts #'is-number *numbers*))

(defun put-new-mark (source parts)
  (replace-one source parts #'is-mark *marks*))

(defun put-new-name (source parts)
  (let ((places (list-places parts #'is-name)))
    (if places
        (let ((name (aref parts (choose source places))))
          (put-part parts (choose source places) name))
        parts)))

(defun replace-all (parts old-part new-part)
  (map 'vector (lambda (part) (if (string= part old-part) new-part part)) parts))

(defun rename-all (source parts)
  (let ((places (list-places parts #'is-name)))
    (if places
        (let* ((old-name (aref parts (choose source places)))
               (new-name (aref parts (choose source places))))
          (replace-all parts old-name new-name))
        parts)))

(defun lengthen-name (source parts)
  (let ((place (choose-place source parts #'is-name)))
    (if place
        (let ((name (aref parts place)))
          (replace-all parts name (repeat-text name (choose-one-of source 30 1000 20000))))
        parts)))

(defun drop-lines (source parts)
  (let ((place (draw-below source (length parts))))
    (remove-parts parts place (choose-one-of source 1 1 2 5))))

(defun double-lines (source parts)
  (let ((place (draw-below source (length parts))))
    (insert-parts parts place (take-parts parts place (choose-one-of source 1 1 3 10)))))

(defun swap-lines (source parts)
  (let* ((one (draw-below source (length parts)))
         (two (draw-below source (length parts))))
    (swap-parts parts one two)))

(defun lengthen-line (source parts)
  (let* ((place (draw-below source (length parts)))
         (line (string-right-trim '(#\Newline) (aref parts place)))
         (blanks (make-string (choose-one-of source 200 70000) :initial-element #\Space)))
    (put-part parts place (format nil "~a~a~%" line blanks))))

(defun repeat-line (source parts)
  (let ((place (draw-below source (length parts))))
    (put-part parts
              place
              (repeat-text (aref parts place) (choose-one-of source 50 5000)))))

(defun join-two-lines (source content)
  (let ((places (list-places content (lambda (letter) (char= letter #\Newline)))))
    (if places
        (let ((place (choose source places)))
          (concatenate 'string (subseq content 0 place) (subseq content (1+ place))))
        content)))

(defun choose-other-program (source all-files)
  (read-content (choose source all-files) *main-file*))

(defun add-other-lines (source content all-files)
  (let* ((more (split-lines (choose-other-program source all-files)))
         (parts (split-lines content))
         (start (draw-below source (1+ (length more))))
         (place (draw-below source (1+ (length parts)))))
    (join-parts (insert-parts parts
                              place
                              (take-parts more start (choose-one-of source 1 2 8 30))))))

(defun add-other-program (source content all-files)
  (format nil "~a~%~a" content (choose-other-program source all-files)))

(defun add-many-items (source content)
  (let* ((count (choose-one-of source 300 5000))
         (line (choose source *item-lines*)))
    (with-output-to-string (stream)
      (format stream "~a~%" content)

      (loop for number below count
            do (format stream line number (1+ number))))))

(defun end-oddly (source content)
  (concatenate 'string
               (string-right-trim '(#\Space #\Tab #\Newline #\Return #\Page #.(code-char 11))
                                  content)
               (choose source *odd-ends*)))

(defun use-returns (source content)
  (let ((new-end (if (is-chosen source 0.7d0) '(#\Return #\Newline) '(#\Return))))
    (replace-text content (string #\Newline) (coerce new-end 'string))))

(defun empty-content (source content)
  (declare (ignore content))

  (choose source *odd-contents*))

(defun nest-word (opening closing)
  "A way that puts a word into many pairs of the opening and the closing."
  (lambda (source parts)
    (let ((place (choose-place source parts #'is-word)))
      (if place
          (let ((count (choose-one-of source 2 20 300 5000)))
            (put-part parts
                      place
                      (concatenate 'string
                                   (repeat-text opening count)
                                   (aref parts place)
                                   (repeat-text closing count))))
          parts))))

(defun on-parts (split way)
  "A way for the whole text out of one for its parts. A text without parts stays as it is."
  (lambda (source content all-files)
    (declare (ignore all-files))

    (let ((parts (funcall split content)))
      (if (zerop (length parts))
          content
          (join-parts (funcall way source parts))))))

(defun on-tokens (way)
  (on-parts #'split-tokens way))

(defun on-lines (way)
  (on-parts #'split-lines way))

(defun on-text (way)
  (lambda (source content all-files)
    (declare (ignore all-files))

    (funcall way source content)))

(defparameter *content-ways*
  (list (list "cut" 6 (on-text #'cut-end))
        (list "cut_start" 2 (on-text #'cut-start))
        (list "flip_byte" 6 (on-text #'flip-byte))
        (list "add_bytes" 3 (on-text #'add-bytes))
        (list "drop_token" 16 (on-tokens #'drop-token))
        (list "double_token" 8 (on-tokens #'double-token))
        (list "swap_tokens" 8 (on-tokens #'swap-tokens))
        (list "other_token" 12 (on-tokens #'copy-other-token))
        (list "new_word" 12 (on-tokens #'put-new-word))
        (list "new_type" 14 (on-tokens #'put-new-type))
        (list "new_number" 14 (on-tokens #'put-new-number))
        (list "new_name" 16 (on-tokens #'put-new-name))
        (list "new_mark" 10 (on-tokens #'put-new-mark))
        (list "rename_all" 6 (on-tokens #'rename-all))
        (list "drop_line" 12 (on-lines #'drop-lines))
        (list "double_line" 6 (on-lines #'double-lines))
        (list "swap_lines" 8 (on-lines #'swap-lines))
        (list "join_lines" 2 (on-text #'join-two-lines))
        (list "add_other_lines" 10 #'add-other-lines)
        (list "add_other_program" 4 #'add-other-program)
        (list "nest_round" 1 (on-tokens (nest-word "(" ")")))
        (list "nest_square" 1 (on-tokens (nest-word "[" "]")))
        (list "nest_index" 1 (on-tokens (nest-word "" "[0]")))
        (list "nest_field" 1 (on-tokens (nest-word "" ".low")))
        (list "nest_minus" 1 (on-tokens (nest-word "-" "")))
        (list "nest_not" 1 (on-tokens (nest-word "not " "")))
        (list "nest_call" 1 (on-tokens (nest-word "wrap(" ", u8)")))
        (list "nest_when" 1 (on-tokens (nest-word (format nil "when 1 {~% _ -> {~%")
                                                  (format nil "~%}~%}~%"))))
        (list "nest_plus" 1 (on-tokens (nest-word "1 + " "")))
        (list "nest_type" 1 (on-tokens (nest-word "Maybe<" ">")))
        (list "nest_path" 1 (on-tokens (nest-word "Show::" "")))
        (list "long_name" 1 (on-tokens #'lengthen-name))
        (list "long_line" 1 (on-lines #'lengthen-line))
        (list "many_lines" 1 (on-lines #'repeat-line))
        (list "many_items" 1 (on-text #'add-many-items))
        (list "no_line_end" 1 (on-text #'end-oddly))
        (list "carriage" 1 (on-text #'use-returns))
        (list "empty" 1 (on-text #'empty-content))))

(defun choose-file-name (source files)
  (car (choose source files)))

(defun drop-file (source files all-files)
  (declare (ignore all-files))

  (remove (choose-file-name source files) files :key #'car :test #'string=))

(defun take-other-build-file (source files all-files)
  (write-content files *build-file* (read-content (choose source all-files) *build-file*)))

(defun swap-files (source files all-files)
  (declare (ignore all-files))

  (let* ((one (choose-file-name source files))
         (two (choose-file-name source files))
         (one-content (read-content files one))
         (two-content (read-content files two)))
    (write-content (write-content files one two-content) two one-content)))

(defun add-circle (source files all-files)
  "Two modules that need each other."
  (declare (ignore source all-files))

  (let ((main (read-content files *main-file*)))
    (setf files (write-content files "src/one.ves" *circle-one*))
    (setf files (write-content files "src/two.ves" *circle-two*))

    (write-content files *main-file* (format nil "use One~%~a" main))))

(defun add-other-file (source files all-files)
  (write-content files "src/extra.ves" (choose-other-program source all-files)))

(defparameter *file-ways*
  (list (list "drop_file" #'drop-file)
        (list "other_build_file" #'take-other-build-file)
        (list "swap_files" #'swap-files)
        (list "circle" #'add-circle)
        (list "add_other_file" #'add-other-file)))

(defun choose-other-target (source files)
  (let ((target (choose-one-of source
                               "LinuxThumb" "LinuxRISCV64" "LinuxRISCV32" "LinuxArm64" "CortexM4"))
        (build (read-content files *build-file*)))
    (write-content files
                   *build-file*
                   (replace-text (replace-text build "LinuxX86_64" target)
                                 "board = FeatherF405"
                                 (format nil "target = ~a" target)))))

(defun choose-changed-file (source files)
  "Most often the main file, and never the one that only shows values."
  (if (and (is-chosen source 0.85d0) (assoc *main-file* files :test #'string=))
      *main-file*
      (choose-file-name source (remove "src/show.ves" files :key #'car :test #'string=))))

(defun choose-content-way (source only)
  (or (assoc only *content-ways* :test #'equal)
      (first (choose-many source *content-ways* 1 (mapcar #'second *content-ways*)))))

(defun change-contents (source files all-files only)
  "Breaks some files and gives them with the names of the ways."
  (loop with used-ways = '()
        repeat (if only 1 (choose-one-of source 1 1 1 2 3 6))
        do (destructuring-bind (way-name weight way) (choose-content-way source only)
             (declare (ignore weight))

             (let* ((name (choose-changed-file source files))
                    (content (funcall way source (read-content files name) all-files)))
               (setf files (write-content files name content))
               (push (format nil "~a in ~a" way-name name) used-ways)))
        finally (return (values files (reverse used-ways)))))

(defun break-by-file-way (source files all-files only)
  (destructuring-bind (way-name way) (or (assoc only *file-ways* :test #'equal)
                                         (choose source *file-ways*))
    (values (funcall way source files all-files)
            (list way-name))))

(defun break-files (source files all-files &optional only)
  "The files, broken in one or more ways, and the names of the ways. Only names a single way."
  (cond
    ((or (assoc only *file-ways* :test #'equal)
         (and (null only) (is-chosen source 0.05d0)))
     (break-by-file-way source files all-files only))
    ((and (null only) (is-chosen source 0.2d0))
     (multiple-value-bind (broken-files ways)
         (change-contents source (choose-other-target source files) all-files nil)
       (values broken-files (cons "other_target" ways))))
    (t (change-contents source files all-files only))))
