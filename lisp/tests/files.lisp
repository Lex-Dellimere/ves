;;;; Checks of files, folders and work folders.

(in-package :ves-base-tests)

(defparameter *odd-names* '("a b" "[x]*?" "back\\slash" ".hidden" "ü.txt" "two..dots." "~a"))

(define-check "bytes and texts come back from a file"
  (with-work-folder (work)
    (let ((path (join-path work "inner/deep/file"))
          (bytes #(0 255 10 13 128)))
      (write-bytes path bytes)
      (demand-equal bytes (read-bytes path))
      (write-text path "ü and €")
      (demand-equal "ü and €" (read-text path))
      (append-text path "!")
      (demand-equal "ü and €!" (read-text path))
      (write-text path "")
      (demand-equal "" (read-text path)))))

(define-check "a file that is no UTF-8 or not there is a fault with its path"
  (with-work-folder (work)
    (let ((path (join-path work "file")))
      (demand-fault (format nil "cannot read ~A: No such file" path) (lambda () (read-text path)))
      (write-bytes path #(65 255))
      (demand-fault (format nil "~A is no UTF-8" path) (lambda () (read-text path))))

    (demand-fault "cannot list" (lambda () (list-files (join-path work "none"))))))

(define-check "names with odd characters"
  (with-work-folder (work)
    (dolist (name *odd-names*)
      (write-text (join-path work "from" name) name))

    (copy-folder (join-path work "from") (join-path work "to [*]"))
    (demand-equal (sort (copy-list *odd-names*) #'string<) (list-files (join-path work "to [*]")))

    (dolist (name *odd-names*)
      (demand-equal name (read-text (join-path work "to [*]" name))))))

(define-check "files are found by a pattern, sorted, here or below"
  (with-work-folder (work)
    (dolist (name '("b.ves" "a.ves" "a.txt" "inner/c.ves" "inner/x/V1_d.ves"))
      (write-text (join-path work name) ""))

    (demand-equal '("a.ves" "b.ves") (list-files work :pattern "*.ves"))
    (demand-equal '("a.txt" "a.ves" "b.ves" "inner/c.ves" "inner/x/V1_d.ves")
                  (list-files work :is-deep t))
    (demand-equal '("inner/x/V1_d.ves") (list-files work :pattern "V?_*.ves" :is-deep t))
    (demand-equal '("inner") (list-folders work))
    (demand-equal '("inner" "inner/x") (list-folders work :is-deep t))))

(define-check "a copied tree is the same, without what is left out"
  (with-work-folder (work)
    (let ((from (join-path work "from"))
          (to (join-path work "to")))
      (write-text (join-path from "run") (format nil "#!/bin/sh~%echo ran~%"))
      (sb-posix:chmod (join-path from "run") #o755)
      (write-text (join-path from "inner/build/old") "")
      (write-text (join-path from "inner/kept") "kept")
      (make-folder (join-path from "empty"))
      (write-text (join-path to "before") "")
      (copy-folder from to :except '("build" "*.tmp"))
      (demand-equal '("before" "inner/kept" "run") (list-files to :is-deep t))
      (demand-equal '("empty" "inner") (list-folders to :is-deep t))
      (demand-equal (format nil "ran~%") (outcome-output (run-program (list (join-path to "run")))))
      (demand (has-same-bytes (join-path from "run") (join-path to "run")) "the copy is the same")
      (append-text (join-path to "run") "x")
      (demand (not (has-same-bytes (join-path from "run") (join-path to "run")))
              "a longer file is another"))))

(define-check "files of one size that differ in a byte are not the same"
  (with-work-folder (work)
    (write-text (join-path work "one") "abcd")
    (write-text (join-path work "two") "abce")
    (demand (not (has-same-bytes (join-path work "one") (join-path work "two"))) "d is not e")))

(define-check "a deleted folder leaves what its links point at"
  (with-work-folder (work)
    (write-text (join-path work "kept/file") "kept")
    (write-text (join-path work "gone/file") "")
    (sb-posix:symlink (join-path work "kept") (join-path work "gone/link"))
    (sb-posix:symlink "nowhere" (join-path work "gone/broken"))
    (delete-folder (join-path work "gone"))
    (demand (not (is-folder (join-path work "gone"))) "the folder is gone")
    (demand-equal "kept" (read-text (join-path work "kept/file")))))

(define-check "parts of a path"
  (demand-equal "a/b/c" (join-path "a" "b/" "c"))
  (demand-equal "/c" (join-path "a" "/c"))
  (demand-equal "c.ves" (base-name "/a b/c.ves"))
  (demand-equal "c" (base-name "/a b/c.ves" ".ves"))
  (demand-equal "/a b" (folder-of "/a b/c.ves"))
  (demand-equal "." (folder-of "c"))
  (demand-equal "/" (folder-of "/c"))
  (demand-equal (project-path "lisp/tests") (this-folder)))

(define-check "a work folder goes away at the end and after a fault"
  (let ((paths nil))
    (with-work-folder (work)
      (push work paths)
      (write-text (join-path work "a b/file") "")
      (demand (starts-with (project-path "build/test_runs/") work) "it stands in build/test_runs"))

    (demand-fault "a fault inside" (lambda ()
                                     (with-work-folder (work)
                                       (push work paths)
                                       (write-text (join-path work "file") "")
                                       (error "a fault inside"))))

    (dolist (path paths)
      (demand (not (is-folder path)) "the work folder is gone"))))

(defun stop-driver-with (signal)
  "The outcome of a driver that got the signal, the path of its work folder and the child it had."
  (with-work-folder (work)
    (let ((driver (write-driver work "
(defun main ()
  (with-work-folder (work)
    (write-text (join-path work \"a file\") \"\")
    (run-jobs (lambda (number)
                (run-program (list \"sh\" \"-c\" \"echo $$; exec sleep 60\")
                             :take-line (lambda (line)
                                          (print-line \"~A ~A ~A\" number work line))))
              '(1 2)))
  0)

(run-driver #'main)")))
      (with-program (program (list-driver-words driver))
        (let ((lines (list (read-output-line program :seconds 60)
                           (read-output-line program :seconds 60))))
          (sb-posix:kill (program-id program) signal)

          (list* (finish-program program)
                 (second (split-words (first lines)))
                 (loop for line in lines
                       collect (parse-integer (third (split-words line))))))))))

(define-check "Ctrl C and the end signal take the work folder and the programs along"
  (dolist (signal '(2 15))
    (destructuring-bind (outcome folder . children) (stop-driver-with signal)
      (demand-equal (+ 128 signal) (outcome-code outcome))
      (demand-equal "" (outcome-errors outcome))
      (demand (not (is-folder folder)) "the work folder is gone")

      (dolist (child children)
        (demand (not (does-run child)) "the program has ended")))))
