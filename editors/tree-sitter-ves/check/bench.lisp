;;;; What all checks share: the sources they read, the programs that read them, and their results.

(defpackage :ves-editors/bench
  (:use :cl :ves-base :ves-base/patterns
        :ves-editors/listings :ves-editors/parser-program :ves-editors/reader-program
        :ves-editors/code-views :ves-editors/trees)
  (:export #:source #:source-path #:source-name #:source-text #:source-mistake
           #:prepare-bench #:bench-folder #:bench-seed #:bench-takes-all #:bench-sources
           #:bench-parser-program #:bench-compiler
           #:finding #:make-finding #:finding-is-failing #:print-finding
           #:list-good-sources #:list-laid-out-sources #:list-formatted-sources #:list-small-texts #:list-sample
           #:map-source-views #:list-verdicts #:open-query #:list-lines))

(in-package :ves-editors/bench)

(defparameter *source-folders*
  '("ves" "tools" "core" "stdlib" "boards" "chips" "targets" "templates" "examples" "tests"))

(defparameter *documents* '("docs/learn-ves.md" "docs/reference.md" "tests/conformance.md"))

(defparameter *most-examples* 12 "How many lines a finding prints.")

(defstruct source
  "A file or a block of a document. name: how messages call it. mistake: the compiler's, or NIL."
  path name text mistake)

(defstruct bench
  "laid-out: the sources that ves fmt would leave alone, or :unknown before a check asks."
  folder compiler seed takes-all sources parser-program reader-program (laid-out :unknown))

(defstruct finding
  "What a check found. facts: a line of numbers. examples: a line for each thing that is wrong."
  name is-failing facts examples)

(defun print-finding (finding)
  (print-line "~:[ok    ~;FAILS ~] ~24A ~A~{~%         ~A~}"
              (finding-is-failing finding)
              (finding-name finding)
              (finding-facts finding)
              (let ((examples (finding-examples finding)))
                (subseq examples 0 (min *most-examples* (length examples))))))

(defun is-built (path)
  "Whether a build wrote the file, which nobody lays out."
  (search "/build/" path))

(defun list-project-files ()
  (loop for folder in *source-folders*
        append (loop for path in (list-files (project-path folder) :pattern "*.ves" :is-deep t)
                     for name = (join-path folder path)
                     unless (is-built name)
                       collect name)))

(defun read-project-files ()
  (loop for name in (list-project-files)
        collect (make-source :name name :text (read-bytes (project-path name)))))

(defun read-blocks (document)
  "The code blocks of a document. Each is named after the number of its first line."
  (let ((text (read-text (project-path document)))
        (blocks '()))
    (cl-ppcre:do-scans (start end group-starts group-ends "(?sm)^```\\w*\\n(.*?)^```$" text)
      (let* ((block-start (svref group-starts 0))
             (line (1+ (count #\Newline text :end block-start))))
        (push (make-source :name (format nil "~A.~D.ves" (base-name document) line)
                           :text (encode-text (subseq text block-start (svref group-ends 0))))
              blocks)))

    (reverse blocks)))

(defun read-sources ()
  "The Ves files of the project and the blocks of its documents."
  (append (read-project-files) (mapcan #'read-blocks *documents*)))

(defun is-chosen (source texts)
  (or (null texts)
      (some (lambda (text) (contains text (source-name source))) texts)))

(defun take-share (sources number count)
  "Every source whose turn it is when they are dealt out to so many shares."
  (loop for source in sources
        for place from 0
        when (= (mod place count) (1- number))
          collect source))

(defun write-sources (sources folder)
  "Writes each source below the folder, so that a change to the project disturbs no check."
  (when (is-folder folder)
    (delete-folder folder))

  (dolist (source sources)
    (setf (source-path source) (join-path folder (source-name source)))
    (write-bytes (source-path source) (source-text source))))

(defun note-mistakes (sources reader-program folder)
  (loop for source in sources
        for mistake in (list-errors reader-program
                                    (mapcar #'source-path sources)
                                    (mapcar #'source-text sources)
                                    folder)
        do (setf (source-mistake source) mistake)))

(defun prepare-bench (folder &key compiler seed takes-all files (share '(1 1)))
  "Builds the programs and reads the sources. files: texts of which a name has to hold one."
  (let* ((parser-program (build-parser-program folder))
         (reader-program (build-reader-program (join-path folder "reader") compiler))
         (named (remove-if-not (lambda (source) (is-chosen source files)) (read-sources)))
         (chosen (take-share named (first share) (second share))))
    (write-sources chosen (join-path folder "copy"))
    (note-mistakes chosen reader-program folder)

    (make-bench :folder folder
                :compiler compiler
                :seed seed
                :takes-all takes-all
                :sources chosen
                :parser-program parser-program
                :reader-program reader-program)))

(defun list-good (sources)
  (remove-if #'source-mistake sources))

(defun list-good-sources (bench)
  "The sources that the compiler reads whole."
  (list-good (bench-sources bench)))

(defun find-laid-out (folder compiler sources)
  "The sources that ves fmt would leave alone. No other is a model for an editor."
  (let ((laid (join-path folder "laid")))
    (when (is-folder laid)
      (delete-folder laid))

    (copy-folder (join-path folder "copy") laid)
    (run-program (list compiler "fmt" laid) :stack :unlimited)

    (remove-if-not (lambda (source)
                     (equalp (source-text source)
                             (read-bytes (join-path laid (source-name source)))))
                   (list-good sources))))

(defun list-laid-out-sources (bench)
  (when (eq (bench-laid-out bench) :unknown)
    (setf (bench-laid-out bench)
          (find-laid-out (bench-folder bench) (bench-compiler bench) (bench-sources bench))))

  (bench-laid-out bench))

(defun is-block (source)
  "Whether it comes from a document, where a block may start inside a declaration."
  (contains ".md." (source-name source)))

(defun list-formatted-sources (bench)
  "The whole files among them, in plain letters."
  (remove-if (lambda (source)
               (or (is-block source) (not (is-ascii (source-text source)))))
             (list-laid-out-sources bench)))

(defun list-small-texts (bench parser)
  "The texts of files that are short enough to change and read thousands of times."
  (loop for source in (list-good-sources bench)
        for bytes = (source-text source)
        when (and (< 60 (length bytes) 9000)
                  (is-ascii bytes)
                  (find (char-code #\() bytes)
                  (null (find-first-error parser bytes)))
          collect (decode-text bytes)))

(defun list-sample (bench)
  "Sixty files for the slow editors, or all of them."
  (let ((plain (loop for source in (list-good-sources bench)
                     when (is-ascii (source-text source))
                       collect source)))
    (if (bench-takes-all bench)
        plain
        (choose-some (make-chance (bench-seed bench)) plain (min 60 (length plain))))))

(defun map-source-views (function bench sources)
  "Calls the function with each source and what the compiler makes of it."
  (map-views function
             (bench-reader-program bench)
             sources
             (bench-folder bench)
             :find-path #'source-path
             :find-text #'source-text))

(defun list-verdicts (bench texts)
  "The first mistake that the compiler finds in each text, or NIL."
  (with-work-folder (work :parent (bench-folder bench))
    (let ((paths (loop for text in texts
                       for number from 0
                       for path = (join-path work (format nil "~D.ves" number))
                       do (write-text path text)
                       collect path)))
      (list-errors (bench-reader-program bench) paths texts work))))

(defun open-query (parser name)
  "Has the parser read a query, and gives its text."
  (let ((bytes (read-bytes (find-grammar-file "queries" name))))
    (ask-parser parser "query" bytes)
    (decode-text bytes)))

(defun list-lines (source)
  "The lines of a source as a vector. The last one is empty when the source ends its last line."
  (coerce (split-text (decode-text (source-text source)) (string #\Newline)) 'vector))
