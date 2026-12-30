;;;; Lets the compiler built for other processors build the compiler again, and compares the bytes.

;; The words are target:emulator. VES is the compiler.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-hosts
  (:use :cl :ves-base :ves-tests))

(in-package :run-hosts)

(defparameter *hosts* '("LinuxArm64:qemu-aarch64" "LinuxRISCV64:qemu-riscv64"))

(defun prepare-compiler (folder target)
  "A project that builds the compiler for the target."
  (dolist (name '("ves" "tools"))
    (copy-folder (project-path name) (join-path folder name)))

  (copy-file (project-path "build.ves") (join-path folder "build.ves"))
  (replace-in-file (join-path folder "build.ves") "LinuxX86_64" target))

(defun prepare-kit (kit program)
  "A compiler finds its library beside the folder that it stands in."
  (dolist (part '("core" "stdlib" "targets" "chips" "boards"))
    (copy-folder (project-path part) (join-path kit part)))

  (copy-file program (join-path kit "build/ves")))

(defun have-same-programs (one two)
  (and (is-file one)
       (is-file two)
       (has-same-bytes one two)))

(defun build-on-host (compiler host work)
  "What went wrong on the way, or NIL."
  (destructuring-bind (target emulator) (split-text host ":")
    (let ((built-for (join-path work target))
          (kit (join-path work (format nil "kit_~A" target)))
          (built-by (join-path work (format nil "from_~A" target))))
      (prepare-compiler built-for target)

      (unless (has-succeeded (build-project compiler built-for))
        (return-from build-on-host "the build for it fails"))

      (prepare-kit kit (join-path built-for "build/program"))
      (prepare-compiler built-by "LinuxX86_64")

      (let ((again (run-program (list emulator (join-path kit "build/ves") built-by)
                                :seconds 300)))
        (unless (and (has-succeeded again)
                     (have-same-programs (join-path work "here/build/program")
                                         (join-path built-by "build/program")))
          (format nil "it ends with ~A" (find-shell-code again)))))))

(defun judge-host (compiler host work)
  "The line on the host, and whether it is good."
  (let ((target (first (split-text host ":")))
        (fault (build-on-host compiler host work)))
    (if fault
        (list nil (format nil "FAIL the compiler on ~A makes other bytes, or none: ~A"
                          target fault))
        (list t (format nil "the compiler on ~A makes equal bytes" target)))))

(defun judge-hosts (compiler hosts work)
  (let ((results (run-jobs (lambda (host) (judge-host compiler host work))
                           hosts
                           :jobs (length hosts))))
    (dolist (result results)
      (print-line (second result)))

    (if (every #'first results) 0 1)))

(defun main (&key words)
  (with-work-folder (work)
    (let ((compiler (find-compiler))
          (here (join-path work "here")))
      (prepare-compiler here "LinuxX86_64")

      (cond ((has-succeeded (build-project compiler here))
             (judge-hosts compiler (or words *hosts*) work))
            (t
             (print-line "FAIL the compiler does not build for this computer")
             1)))))

(run-driver #'main
            :about "Compares what the compiler makes on other processors."
            :words "[target:emulator ...]")
