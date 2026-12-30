;;;; The judges in C++ and the programs in Ves that they speak to, built in the work folder.

(in-package :run-text)

(defun build-judge (work judge)
  "Whether g++ made the judge."
  (let ((built (run-program (list "g++" "-O2" "-std=c++20"
                                  "-o" (join-path work (format nil "judge_~A" judge))
                                  (join-path *sources* "judge" (format nil "~A.cpp" judge))
                                  "-lmpfr" "-lgmpxx" "-lgmp" "-lpthread")
                            :environment (list (cons "TMPDIR" work))
                            :stack :unlimited)))
    (unless (has-succeeded built)
      (write-string (outcome-errors built)))

    (has-succeeded built)))

(defun copy-compiler (compiler work)
  "The programs move whole blocks, which only the library may do, so the compiler gets a copy."
  (let ((copy (join-path work "compiler")))
    (copy-file compiler (join-path copy "build/ves"))

    (dolist (part '("core" "stdlib" "targets" "chips" "boards"))
      (let ((target (join-path copy part)))
        (when (is-folder target)
          (delete-folder target))

        (copy-folder (project-path part) target)))

    (copy-file (project-path "tests/math/harness/testing.ves")
               (join-path copy "core/testing.ves"))))

(defun find-test-program (work target name)
  (join-path work target name "build/program"))

(defun describe-errors (messages)
  "Each line of an error and the six after it."
  (let ((lines (split-lines messages)))
    (loop with left = 0
          for line in lines
          when (starts-with "error" line)
            do (setf left 7)
          when (plusp left)
            collect line
            and do (decf left))))

(defun build-test-program (work target name)
  "Whether the compiler made the program."
  (let* ((folder (join-path work target name))
         (build (join-path folder "build.ves")))
    (copy-file (join-path *sources* "programs" (format nil "~A.ves" name))
               (join-path folder "src/main.ves"))
    (copy-file (project-path "tests/programs/shared/show.ves") (join-path folder "src/show.ves"))
    (copy-file (project-path "tests/programs/shared/build.ves") build)
    (replace-in-file build "LinuxX86_64" target)
    (make-folder (join-path folder "build"))

    (let ((built (run-program (list (join-path work "compiler/build/ves") folder)
                              :join-errors t
                              :stack :unlimited)))
      (write-text (join-path folder "messages.txt") (outcome-output built))

      (unless (has-succeeded built)
        (mapc #'print-line (describe-errors (outcome-output built))))

      (has-succeeded built))))
