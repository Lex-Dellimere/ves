;;;; Whether the formatted texts build to what the texts as written build to.

(in-package :run-format)

(defun run-and-print (program)
  (run-program (list program)))

(defun judge-running (compiler runner work build name text)
  "Builds the program as written and as formatted, runs both and compares what they print."
  (let ((formatted (gethash "main.ves"
                            (run-formatter runner "f" (list (cons "main.ves" text)) "running")))
        (folder (join-path work "block"))
        (printed nil))
    (dolist (version (list text formatted))
      (write-project folder (list (cons "build.ves" build) (cons "src/main.ves" version)))

      (let ((made (compile-folder compiler folder)))
        (unless (eql (build-code made) 0)
          (print-line "  ~A does not build: ~{~A~^ ~}" name (build-codes made))
          (return-from judge-running nil)))

      (push (run-and-print (join-path folder "build/program")) printed))

    (destructuring-bind (after before) printed
      (let ((is-same (and (has-succeeded before)
                          (has-succeeded after)
                          (string= (outcome-output before) (outcome-output after))
                          (string/= (outcome-output before) ""))))
        (print-line "~52A ~A, ~D lines printed"
                    (format nil "~A runs the same (~A)"
                            name (if (string/= text formatted) "changed" "NOT changed"))
                    (if is-same "yes" "NO")
                    (count #\Newline (outcome-output before)))

        is-same))))

(defun check-running (compiler runner work)
  (let* ((programs (join-path *here* "programs"))
         (build (read-text (join-path programs "build.ves")))
         (names (remove "build.ves" (list-files programs) :test #'string=)))
    (and names
         (every #'identity
                (loop for name in names
                      collect (judge-running compiler runner work build name
                                             (read-text (join-path programs name))))))))

(defun write-formatted (folder formatted)
  "Puts each formatted source of the compiler in place of the one it was made from."
  (loop for (name . text) in formatted
        when (member (first (split-text name "/")) *tops* :test #'string=)
          do (write-text (join-path folder name) text)))

(defun build-compiler (compiler source folder formatted)
  "The bytes of the compiler built from the sources, those of formatted in place, or NIL."
  (empty-folder folder)
  (copy-source source folder)
  (write-formatted folder formatted)

  (let ((made (compile-folder compiler folder)))
    (if (eql (build-code made) 0)
        (build-program made)
        (progn
          (print-line "the compiler does not build ~{~A~^ ~}"
                      (subseq (build-codes made) 0 (min 5 (length (build-codes made)))))
          nil))))

(defun build-with (folder program)
  "What the compiler of these bytes makes of the sources."
  (let ((path (join-path folder "build/ves")))
    (write-bytes path program)
    (sb-posix:chmod path #o755)

    (compile-folder path folder)))

(defun check-compiler (compiler source work formatted)
  "Builds the compiler from formatted source, and compares what the two compilers make."
  (let* ((folder (join-path work "compiler"))
         (plain (build-compiler compiler source folder nil))
         (pretty (and plain (build-compiler compiler source folder formatted))))
    (when pretty
      (empty-folder folder)
      (copy-source source folder)

      (let* ((one (build-with folder plain))
             (other (build-with folder pretty))
             (is-same (and (has-same-messages one other)
                           (has-same-program one other))))
        (print-line "~52A ~A" "the compiler from formatted source makes same bytes"
                    (if is-same "yes" "NO"))

        is-same))))

(defun group-blocks (texts)
  "The documented programs, each as its name and the paths of its files."
  (let ((programs nil))
    (loop for (name) in texts
          when (starts-with "blocks/" name)
            do (let* ((parts (split-text name "/"))
                      (block-name (second parts))
                      (path (join-texts (cddr parts) "/"))
                      (known (assoc block-name programs :test #'string=)))
                 (if known
                     (setf (cdr known) (append (cdr known) (list path)))
                     (setf programs (append programs (list (list block-name path)))))))

    programs))

(defun list-block-files (block-name paths texts)
  "The files of a program, or NIL if one of them has no text."
  (let ((files (loop for path in paths
                     for name = (format nil "blocks/~A/~A" block-name path)
                     collect (cons path (gethash name texts)))))
    (unless (some (lambda (file) (member (cdr file) '(nil "") :test #'equal)) files)
      files)))

(defun check-blocks (compiler work before after)
  "Compiles each documented program as written and as formatted, in the same folder."
  (let ((folder (join-path work "block"))
        (written (make-text-table before))
        (outcomes 0)
        (made 0)
        (same 0)
        (same-bytes 0))
    (loop for (block-name . paths) in (group-blocks before)
          for formatted = (list-block-files block-name paths after)
          when formatted
            do (let (one other)
                 (write-project folder
                                (loop for path in paths
                                      for name = (format nil "blocks/~A/~A" block-name path)
                                      collect (cons path (gethash name written))))
                 (setf one (compile-folder compiler folder))
                 (write-project folder formatted)
                 (setf other (compile-folder compiler folder))

                 (incf outcomes)

                 (when (has-same-messages one other)
                   (incf same))

                 (when (build-program one)
                   (incf made))

                 (when (has-same-program one other)
                   (incf same-bytes))

                 (unless (and (has-same-messages one other)
                              (equalp (build-program one) (build-program other)))
                   (print-line "  ~A: ~D ~A and ~D ~A" block-name
                               (build-code one) (build-codes one)
                               (build-code other) (build-codes other)))))

    (print-count "documented programs, same messages" same outcomes)
    (print-count "documented programs, same bytes" same-bytes made)

    (and (plusp outcomes) (= same outcomes) (= same-bytes made))))
